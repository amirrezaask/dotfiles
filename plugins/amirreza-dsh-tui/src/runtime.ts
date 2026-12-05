import { randomUUID } from 'node:crypto'
import type { TuiOptions } from './args.ts'
import type { TuiStore } from './store.ts'
import { previewOutput, summarizeTool, textOfContent } from './tool-format.ts'

interface DshContext {
  get(name: string): any
  on(event: string, handler: (...args: any[]) => any): (() => void) | void
}

interface DshAgent {
  session: any
  status: 'idle' | 'running'
  ctx: DshContext
  model?: { select(selection: unknown): void; current(): unknown }
  followup(message: unknown): void
  cancel(cause: { kind: string }): void
  whenIdle(): Promise<void>
}

const MAX_REPLAY_BLOCKS = 160

function messageText(message: { content?: unknown } | undefined): string {
  return message === undefined ? '' : textOfContent(message.content)
}

/**
 * Owns everything the UI does not: the DSH Agent, its durable event stream,
 * approval and question answerers, and orderly shutdown. It deliberately
 * imports no DSH package at runtime; the services arrive through Cordis.
 */
export class TuiRuntime {
  exitCode = 0

  private readonly store: TuiStore
  private readonly ctx: DshContext
  private readonly options: TuiOptions
  private agent: DshAgent | undefined
  private sessions: { flush(session: unknown): Promise<void> | void } | undefined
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
    this.sessions = sessions
    const selection = defaultModel.currentSelection() ?? {}
    const provider = typeof selection.provider === 'string' ? selection.provider : ''
    const model = typeof selection.model === 'string' ? selection.model : ''
    this.store.setStarting(this.options.resume ?? '', provider, model)
    const agentOptions = { ...selection }
    if (this.options.model !== undefined) {
      const prefix = typeof selection.provider === 'string' ? `${selection.provider}/` : ''
      agentOptions.model = this.options.model.startsWith(prefix)
        ? this.options.model.slice(prefix.length)
        : this.options.model
    }
    const setup = (_agentCtx: DshContext, agent: DshAgent): void => {
      // A resumed Session or an explicit --model continues on this run's route.
      if (this.options.model !== undefined || this.options.resume !== undefined) {
        try { agent.model?.select(agentOptions) } catch { /* optional model surface */ }
      }
    }
    let created: { agent: DshAgent }
    if (this.options.resume !== undefined) {
      if (this.ctx.get('sessionPersistence') === undefined) {
        throw new Error('--resume needs session persistence; the dsh-base profile layer provides it')
      }
      created = await agents.resume({ resumeSessionId: this.options.resume, agentOptions, setup })
    } else {
      const sessionId = `session-${randomUUID()}`
      this.store.setStarting(sessionId, provider, model)
      created = await agents.create({
        sessionId,
        meta: { cwd: process.cwd() },
        agentOptions,
        setup,
      })
    }
    this.agent = created.agent
    const preset = this.ctx.get('permissionPresets')
    if (this.options.permissionMode !== undefined) {
      if (preset === undefined) throw new Error('--permission-mode needs the permissionPresets service')
      preset.set(this.agent.session, this.options.permissionMode)
    }
    this.attach()
    this.replay()
    this.store.setReady(process.cwd())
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

  async shutdown(): Promise<void> {
    this.shutdownPromise ??= this.shutdownOnce()
    return this.shutdownPromise
  }

  private async shutdownOnce(): Promise<void> {
    if (this.disposed) return
    this.disposed = true
    this.store.beginShutdown()
    for (const off of this.offs) {
      try { off() } catch { /* disposal best effort */ }
    }
    this.offs = []
    if (this.agent !== undefined) {
        try { this.agent.cancel({ kind: 'user' }) } catch { /* already idle */ }
        try {
        const seq = typeof this.agent.session?.seq === 'number' ? this.agent.session.seq : 0
        const flush = seq > 0 ? this.sessions?.flush(this.agent.session) : undefined
        if (flush !== undefined) {
          // A stalled persistence backend must never hold the terminal open.
          await Promise.race([
            flush,
            new Promise<void>(resolve => {
              const timer = setTimeout(resolve, 1500)
              timer.unref?.()
            }),
          ])
        }
      } catch { /* shutdown continues */ }
    }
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
          // A live Agent failure already reached agent/error; do not print it twice.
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