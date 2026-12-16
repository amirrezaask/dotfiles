import { randomUUID } from 'node:crypto'
import type { TuiOptions } from './args.ts'
import type { TuiStore } from './store.ts'
import { mergeCommands, TUI_COMMANDS, type CommandItem } from './commands.ts'
import { exportSessionTranscript } from './export.ts'
import { loadModelCatalog, type ModelChoice, type ModelCatalog } from './models.ts'
import { previewOutput, summarizeTool, textOfContent } from './tool-format.ts'

interface DshContext {
  get(name: string): any
  on(event: string, handler: (...args: any[]) => any): (() => void) | void
}

export interface ModelSelection {
  provider: string
  model: string
  reasoningEffort?: string
}

interface DshHandle {
  agent: DshAgent
  dispose(): Promise<void>
}

interface DshAgent {
  session: any
  status: 'idle' | 'running'
  ctx: DshContext
  model?: {
    select(selection: ModelSelection): void
    current(): ModelSelection | undefined
  }
  followup(message: unknown): void
  cancel(cause: { kind: string }): void
  whenIdle(): Promise<void>
}

export interface SessionChoice {
  id: string
  title?: string
  cwd?: string
  createdAt: number
  live: boolean
  persisted: boolean
}

export interface PermissionOption {
  name: string
  description?: string
}

export interface PermissionChoices {
  current: string
  options: PermissionOption[]
}

export interface CommandResultView {
  kind: 'success' | 'error'
  text: string
}

const MAX_REPLAY_BLOCKS = 160
const DISPOSE_TIMEOUT_MS = 2500

function messageText(message: { content?: unknown } | undefined): string {
  return message === undefined ? '' : textOfContent(message.content)
}

function selectionOf(value: any): ModelSelection | undefined {
  if (value === null || typeof value !== 'object') return undefined
  if (typeof value.provider !== 'string' || typeof value.model !== 'string') return undefined
  return {
    provider: value.provider,
    model: value.model,
    ...typeof value.reasoningEffort !== 'string' ? {} : { reasoningEffort: value.reasoningEffort },
  }
}

function timeout(ms: number): Promise<void> {
  return new Promise<void>(resolve => {
    const timer = setTimeout(resolve, ms)
    timer.unref?.()
  })
}

/**
 * Owns everything the UI does not: the live DSH Agent, session switching, the
 * model catalog, the command registry, approval and question answerers, and
 * orderly shutdown. It imports no DSH package at runtime; the services arrive
 * through Cordis.
 */
export class TuiRuntime {
  exitCode = 0

  private readonly store: TuiStore
  private readonly ctx: DshContext
  private readonly options: TuiOptions
  private agent: DshAgent | undefined
  private handle: DshHandle | undefined
  private agents: { create(options: any): Promise<DshHandle>; resume(options: any): Promise<DshHandle> } | undefined
  private defaultModel: { currentSelection(): any; saveSelection(selection: ModelSelection): Promise<void> } | undefined
  private sessions: { flush(session: unknown): Promise<void> | void } | undefined
  private llm: any
  private offs: Array<() => void> = []
  private shutdownPromise: Promise<void> | undefined
  private disposed = false
  private lastErrorAt = 0

  constructor(ctx: DshContext, options: TuiOptions, store: TuiStore) {
    this.ctx = ctx
    this.options = options
    this.store = store
  }

  async start(): Promise<void> {
    await this.ctx.get('loader')?.await()
    const agents = this.ctx.get('agents')
    const defaultModel = this.ctx.get('agentDefaultModel')
    const sessions = this.ctx.get('sessions')
    if (agents === undefined || defaultModel === undefined || sessions === undefined) {
      throw new Error('the dsh-base profile layer did not provide agents, sessions and a default model')
    }
    this.agents = agents
    this.defaultModel = defaultModel
    this.sessions = sessions
    this.llm = this.ctx.get('llm')
    const selection = this.defaultSelection()
    this.store.setStarting(this.options.resume ?? '', selection.provider, selection.model)
    if (this.options.resume !== undefined) {
      await this.resumeSession(this.options.resume, { initial: true })
    } else {
      await this.createSession({ initial: true })
    }
  }

  submit(text: string): void {
    if (this.agent === undefined) {
      this.store.appendNotice('The agent is still starting.', 'muted')
      return
    }
    if (text.trim() === '') return
    try {
      this.agent.followup({
        id: `msg-${randomUUID()}`,
        role: 'user',
        content: [{ type: 'text', text }],
        source: { kind: 'user' },
      })
    } catch (error) {
      this.store.appendNotice(errorMessage(error), 'error')
    }
  }

  cancel(): void {
    try {
      this.agent?.cancel({ kind: 'user' })
    } catch (error) {
      this.store.appendNotice(errorMessage(error), 'error')
    }
  }

  currentSelection(): ModelSelection {
    const current = selectionOf(this.agent?.model?.current())
    if (current !== undefined) return current
    const selection: ModelSelection = { provider: this.store.provider, model: this.store.model }
    if (this.store.reasoningEffort !== undefined) selection.reasoningEffort = this.store.reasoningEffort
    return selection
  }

  async selectModel(selection: ModelSelection): Promise<void> {
    if (this.agent === undefined) throw new Error('the agent is not ready')
    this.agent.model?.select(selection)
    this.store.setModel(selection.provider, selection.model, selection.reasoningEffort)
    await this.refreshContextWindow()
  }

  async listModels(): Promise<ModelCatalog> {
    if (this.llm === undefined) throw new Error('the LLM registry is unavailable')
    return loadModelCatalog(this.llm)
  }

  commandList(): CommandItem[] {
    const registry = this.ctx.get('commands')
    const descriptors = this.agent !== undefined && registry !== undefined
      ? registry.list(this.agent).map((descriptor: any) => ({
        name: String(descriptor.name),
        description: String(descriptor.description ?? ''),
        ...typeof descriptor.input?.hint === 'string' ? { input: descriptor.input.hint } : {},
        source: 'dsh' as const,
      }))
      : []
    return mergeCommands(TUI_COMMANDS, descriptors)
  }

  async runDshCommand(line: string): Promise<CommandResultView> {
    const registry = this.ctx.get('commands')
    if (registry === undefined || this.agent === undefined) {
      throw new Error('the command registry is unavailable')
    }
    const execution = await registry.execute(this.agent, line, [], new AbortController().signal)
    if (execution === undefined) throw new Error(`unknown command: ${line}`)
    const result = execution.result as { kind: 'success' | 'error'; text?: string }
    return {
      kind: result.kind,
      text: result.text ?? (result.kind === 'success' ? 'done' : 'command failed'),
    }
  }

  async newSession(): Promise<string> {
    this.store.setStatus('starting')
    const selection = this.currentSelection()
    let created: { handle: DshHandle; sessionId: string }
    try {
      created = await this.createHandle(selection)
    } catch (error) {
      this.store.setStatus('idle')
      throw error
    }
    await this.detachAgent()
    this.store.resetSession(created.sessionId, selection.provider, selection.model)
    this.mount(created.handle, selection, true)
    return created.sessionId
  }

  async resumeSession(id: string, options: { initial?: boolean } = {}): Promise<void> {
    if (this.agents === undefined) throw new Error('the agent registry is unavailable')
    if (this.ctx.get('sessionPersistence') === undefined) {
      throw new Error('resume needs session persistence; the dsh-base profile layer provides it')
    }
    this.store.setStatus('starting')
    const selection = this.currentSelection()
    let handle: DshHandle
    try {
      handle = await this.agents.resume({
        resumeSessionId: id,
        agentOptions: selection,
        setup: this.setup(selection),
      })
    } catch (error) {
      this.store.setStatus('idle')
      throw error
    }
    await this.detachAgent()
    this.store.resetSession(id, selection.provider, selection.model)
    this.mount(handle, selection, false)
    if (options.initial === true) this.applyPermissionMode()
  }

  async exportTranscript(): Promise<string> {
    if (this.agent === undefined) throw new Error('the agent is not ready')
    return exportSessionTranscript(this.agent.session, this.store.title, this.store.sessionId)
  }

  async listSessions(): Promise<SessionChoice[]> {
    const query = this.ctx.get('sessionQuery')
    if (query === undefined) throw new Error('session history is unavailable')
    const records: any[] = await query.listSessions()
    const top = records
      .filter(record => record?.header?.origin !== 'subagent')
      .slice(0, 60)
    const titles = new Map<string, string>()
    try {
      const snapshots: any[] = await query.readTitleSnapshots(top.map(record => record.header.id))
      for (const snapshot of snapshots) {
        if (snapshot?.status === 'fulfilled' && typeof snapshot.value?.title === 'string') {
          titles.set(String(snapshot.value.session?.id ?? ''), snapshot.value.title)
        }
      }
    } catch { /* titles are decoration */ }
    return top.map(record => {
      const header = record.header
      const id = String(header.id)
      const title = titles.get(id)
      return {
        id,
        ...title === undefined ? {} : { title },
        ...typeof header.cwd === 'string' ? { cwd: header.cwd } : {},
        createdAt: Number(header.createdAt ?? 0),
        live: record.live === true,
        persisted: record.persisted === true,
      }
    })
  }

  listPermissions(): PermissionChoices {
    const service = this.ctx.get('permissionPresets')
    if (service === undefined || this.agent === undefined) return { current: '', options: [] }
    const catalog = service.catalog()
    return {
      current: String(service.current(this.agent.session)),
      options: Array.isArray(catalog?.options)
        ? catalog.options.map((option: any) => ({
          name: String(option.name),
          ...typeof option.description === 'string' ? { description: option.description } : {},
        }))
        : [],
    }
  }

  setPermission(name: string): void {
    const service = this.ctx.get('permissionPresets')
    if (service === undefined || this.agent === undefined) throw new Error('permission presets are unavailable')
    service.set(this.agent.session, name)
    this.store.setPermission(name)
  }

  async shutdown(): Promise<void> {
    this.shutdownPromise ??= this.shutdownOnce()
    return this.shutdownPromise
  }

  private defaultSelection(): ModelSelection {
    const raw = this.defaultModel?.currentSelection() ?? {}
    const selection: ModelSelection = {
      provider: typeof raw.provider === 'string' ? raw.provider : '',
      model: typeof raw.model === 'string' ? raw.model : '',
    }
    if (typeof raw.reasoningEffort === 'string') selection.reasoningEffort = raw.reasoningEffort
    if (this.options.model !== undefined) {
      const prefix = selection.provider === '' ? '' : `${selection.provider}/`
      selection.model = this.options.model.startsWith(prefix)
        ? this.options.model.slice(prefix.length)
        : this.options.model
    }
    return selection
  }

  private setup(selection: ModelSelection): (_agentCtx: DshContext, agent: DshAgent) => void {
    return (_agentCtx, agent) => {
      // An explicit --model overrides a resumed Session's recorded route.
      if (this.options.model !== undefined) {
        try { agent.model?.select(selection) } catch { /* optional model surface */ }
      }
    }
  }

  private async createHandle(selection: ModelSelection): Promise<{ handle: DshHandle; sessionId: string }> {
    if (this.agents === undefined) throw new Error('the agent registry is unavailable')
    const sessionId = `session-${randomUUID()}`
    const handle = await this.agents.create({
      sessionId,
      meta: { cwd: process.cwd() },
      agentOptions: selection,
      setup: this.setup(selection),
    })
    return { handle, sessionId }
  }

  private async createSession(options: { initial?: boolean } = {}): Promise<void> {
    const selection = this.currentSelection()
    this.store.setStatus('starting')
    let created: { handle: DshHandle; sessionId: string }
    try {
      created = await this.createHandle(selection)
    } catch (error) {
      this.store.setStatus('idle')
      throw error
    }
    this.store.resetSession(created.sessionId, selection.provider, selection.model)
    this.mount(created.handle, selection, true)
    if (options.initial === true) this.applyPermissionMode()
  }

  private mount(handle: DshHandle, selection: ModelSelection, fresh: boolean): void {
    this.handle = handle
    this.agent = handle.agent
    this.attach()
    this.replay()
    if (fresh) this.store.setModel(selection.provider, selection.model, selection.reasoningEffort)
    else {
      const recorded = selectionOf(handle.agent.model?.current())
      if (recorded !== undefined) this.store.setModel(recorded.provider, recorded.model, recorded.reasoningEffort)
    }
    const cwd = typeof handle.agent.session?.header?.cwd === 'string'
      ? handle.agent.session.header.cwd
      : process.cwd()
    this.store.setReady(cwd)
    const permission = this.listPermissions().current
    if (permission !== '') this.store.setPermission(permission)
    void this.refreshContextWindow()
  }

  private applyPermissionMode(): void {
    if (this.options.permissionMode === undefined) return
    const preset = this.ctx.get('permissionPresets')
    if (preset === undefined) throw new Error('--permission-mode needs the permissionPresets service')
    if (this.agent !== undefined) preset.set(this.agent.session, this.options.permissionMode)
  }

  private async refreshContextWindow(): Promise<void> {
    const llm = this.llm
    const provider = this.store.provider
    const model = this.store.model
    if (llm === undefined || provider === '' || model === '') return
    try {
      const info = await llm.resolveModelInfo(provider, model)
      const contextWindow = info?.context?.contextWindow
      if (typeof contextWindow === 'number') this.store.setContextWindow(contextWindow)
    } catch { /* the caption simply omits the window */ }
  }

  private async detachAgent(): Promise<void> {
    for (const off of this.offs) {
      try { off() } catch { /* disposal best effort */ }
    }
    this.offs = []
    const handle = this.handle
    this.handle = undefined
    this.agent = undefined
    if (handle === undefined) return
    try {
      await Promise.race([handle.dispose(), timeout(DISPOSE_TIMEOUT_MS)])
    } catch { /* the old agent is gone or still draining */ }
  }

  private async shutdownOnce(): Promise<void> {
    if (this.disposed) return
    this.disposed = true
    this.store.beginShutdown()
    for (const off of this.offs) {
      try { off() } catch { /* disposal best effort */ }
    }
    this.offs = []
    const agent = this.agent
    const handle = this.handle
    if (agent !== undefined) {
      try { agent.cancel({ kind: 'user' }) } catch { /* already idle */ }
      try {
        const seq = typeof agent.session?.seq === 'number' ? agent.session.seq : 0
        const flush = seq > 0 ? this.sessions?.flush(agent.session) : undefined
        if (flush !== undefined) {
          // A stalled persistence backend must never hold the terminal open.
          await Promise.race([flush, timeout(1500)])
        }
      } catch { /* shutdown continues */ }
    }
    if (handle !== undefined) {
      try { await Promise.race([handle.dispose(), timeout(DISPOSE_TIMEOUT_MS)]) } catch { /* best effort */ }
    }
    this.handle = undefined
    this.agent = undefined
  }

  private attach(): void {
    const agent = this.agent
    if (agent === undefined) return
    const on = (target: DshContext, event: string, handler: (...args: any[]) => any): void => {
      const off = target.on(event, handler)
      if (typeof off === 'function') this.offs.push(off)
    }
    on(this.ctx, 'agent/assistant-stream', (payload: any) => {
      if (payload?.agent !== agent) return
      const frame = payload.frame
      if (frame?.type === 'start') {
        this.store.resetLive()
        return
      }
      if (frame?.type !== 'chunk') return
      const chunk = frame.chunk
      if (chunk?.type === 'text-delta') this.store.appendText(chunk.text)
      else if (chunk?.type === 'reasoning-delta') this.store.appendReasoning(chunk.text)
      else if (chunk?.type === 'usage') this.store.addUsage(chunk.usage)
    })
    on(this.ctx, 'agent/status', (payload: any) => {
      if (payload?.agent !== agent) return
      this.store.setStatus(payload.status === 'running' ? 'running' : 'idle')
    })
    on(this.ctx, 'agent/error', (payload: any) => {
      if (payload?.agent !== agent) return
      this.lastErrorAt = Date.now()
      this.store.appendNotice(errorMessage(payload.error), 'error')
    })
    on(this.ctx, 'session/event', (session: any, event: any) => {
      if (session !== agent.session) return
      this.handleEvent(event)
    })
    on(agent.ctx, 'approval/request', async (request: any, next: () => Promise<any>) => {
      if (request?.agent !== undefined && request.agent !== agent) return next()
      if (this.store.exiting) return 'cancelled'
      return this.store.askApproval({
        toolName: String(request?.toolName ?? 'tool'),
        reason: request?.reason ?? request?.displayReason?.en,
        callId: request?.callId === undefined ? undefined : String(request.callId),
      })
    })
    on(agent.ctx, 'user-questions/request', async (request: any, next: () => Promise<any>) => {
      if (request?.agent !== undefined && request.agent !== agent) return next()
      if (this.store.exiting) return { cancelled: true }
      const questions = Array.isArray(request?.questions)
        ? request.questions.map((question: any) => ({
          id: String(question.id),
          question: String(question.question ?? ''),
          header: typeof question.header === 'string' ? question.header : undefined,
          detail: typeof question.detail === 'string' ? question.detail : undefined,
          multiSelect: question.multiSelect === true,
          options: Array.isArray(question.options)
            ? question.options.map((option: any) => ({
              label: String(option.label ?? ''),
              description: typeof option.description === 'string' ? option.description : undefined,
            }))
            : undefined,
        }))
        : []
      return this.store.askQuestions(questions)
    })
  }

  private handleEvent(event: any): void {
    switch (event?.type) {
      case 'user/message': {
        if (event.data?.source?.kind !== 'user') return
        this.store.appendUser(messageText(event.data))
        return
      }
      case 'assistant/message': {
        this.store.commitAssistant(messageText(event.data?.message))
        this.store.addUsage(event.data?.usage)
        return
      }
      case 'tool/call': {
        this.store.startTool(
          String(event.data?.callId ?? ''),
          String(event.data?.name ?? 'tool'),
          summarizeTool(String(event.data?.name ?? 'tool'), String(event.data?.arguments ?? '')),
        )
        return
      }
      case 'tool/result': {
        const message = event.data?.message
        this.store.finishTool(
          String(message?.toolCallId ?? ''),
          message?.content,
          message?.isError === true,
        )
        return
      }
      case 'turn/end': {
        const reason = event.data?.reason
        if (reason?.kind === 'error') {
          if (Date.now() - this.lastErrorAt > 1500) {
            this.store.appendNotice(`turn failed: ${errorMessage(reason.error)}`, 'error')
          }
        } else if (reason?.kind === 'aborted') {
          this.store.appendNotice('interrupted', 'muted')
        }
        return
      }
      case 'model/selection': {
        const data = event.data ?? {}
        if (typeof data.provider === 'string' && typeof data.model === 'string') {
          this.store.setModel(data.provider, data.model, data.reasoningEffort)
          void this.refreshContextWindow()
        }
        return
      }
      case 'session/title': {
        const title = event.data?.title
        if (typeof title === 'string') this.store.setTitle(title)
        return
      }
      case 'compaction/start': {
        this.store.appendNotice('compacting the conversation…', 'muted')
        return
      }
      case 'compaction/end': {
        this.store.appendNotice('conversation compacted', 'muted')
        return
      }
      default:
        return
    }
  }

  private replay(): void {
    const session = this.agent?.session
    if (session === undefined) return
    const total = typeof session.seq === 'number' ? session.seq : 0
    const pending = new Map<string, { name: string; summary: string }>()
    this.store.batch(() => {
      for (let index = 0; index < total; index += 1) {
        const event = session.eventAt(index)
        if (event === undefined) break
        switch (event.type) {
          case 'user/message': {
            if (event.data?.source?.kind === 'user') this.store.appendUser(messageText(event.data))
            break
          }
          case 'assistant/message': {
            const text = messageText(event.data?.message)
            if (text.trim() !== '') this.store.append({ kind: 'assistant', text })
            this.store.addUsage(event.data?.usage)
            break
          }
          case 'tool/call': {
            const name = String(event.data?.name ?? 'tool')
            pending.set(String(event.data?.callId ?? ''), {
              name,
              summary: summarizeTool(name, String(event.data?.arguments ?? '')),
            })
            break
          }
          case 'tool/result': {
            const message = event.data?.message
            const callId = String(message?.toolCallId ?? '')
            const live = pending.get(callId)
            pending.delete(callId)
            this.store.append({
              kind: 'tool',
              callId,
              name: live?.name ?? 'tool',
              summary: live?.summary ?? '',
              status: message?.isError === true ? 'error' : 'ok',
              output: previewOutput(textOfContent(message?.content), 6),
              durationMs: 0,
            })
            break
          }
          case 'session/title': {
            if (typeof event.data?.title === 'string') this.store.setTitle(event.data.title)
            break
          }
          case 'model/selection': {
            if (typeof event.data?.provider === 'string' && typeof event.data?.model === 'string') {
              this.store.setModel(event.data.provider, event.data.model, event.data.reasoningEffort)
            }
            break
          }
          default:
            break
        }
      }
      if (this.store.history.length > MAX_REPLAY_BLOCKS) {
        this.store.history.splice(0, this.store.history.length - MAX_REPLAY_BLOCKS)
      }
    })
  }
}

function errorMessage(error: unknown): string {
  if (error instanceof Error) return error.message
  if (error !== null && typeof error === 'object') {
    const message = (error as { message?: unknown }).message
    const code = (error as { code?: unknown }).code
    if (typeof message === 'string') return typeof code === 'string' ? `${code}: ${message}` : message
  }
  return String(error)
}