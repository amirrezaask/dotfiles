import { textOfContent } from './tool-format.ts'

export type ApprovalOutcome = 'allowed-once' | 'rejected' | 'cancelled'

export interface ToolLive {
  callId: string
  name: string
  summary: string
  startedAt: number
}

export interface ApprovalAsk {
  id: string
  toolName: string
  reason?: string
  callId?: string
  resolve: (outcome: ApprovalOutcome) => void
}

export interface QuestionOption {
  label: string
  description?: string
}

export interface QuestionItem {
  id: string
  question: string
  header?: string
  detail?: string
  options?: QuestionOption[]
  multiSelect?: boolean
}

export interface QuestionAnswerItem {
  id: string
  selected: string[]
  custom?: string
}

export type QuestionAnswer = { answers: QuestionAnswerItem[] } | { cancelled: true }

export interface QuestionAsk {
  id: string
  questions: QuestionItem[]
  resolve: (answer: QuestionAnswer) => void
}

export interface UserBlock {
  kind: 'user'
  id: string
  text: string
}

export interface AssistantBlock {
  kind: 'assistant'
  id: string
  text: string
}

export interface ToolBlock {
  kind: 'tool'
  id: string
  callId: string
  name: string
  summary: string
  status: 'ok' | 'error'
  output: string
  durationMs: number
}

export interface NoticeBlock {
  kind: 'notice'
  id: string
  text: string
  tone: 'info' | 'error' | 'muted' | 'success'
}

export type Block = UserBlock | AssistantBlock | ToolBlock | NoticeBlock

export type NewBlock =
  | Omit<UserBlock, 'id'>
  | Omit<AssistantBlock, 'id'>
  | Omit<ToolBlock, 'id'>
  | Omit<NoticeBlock, 'id'>

export type AgentStatus = 'starting' | 'idle' | 'running'

const TEXT_FLUSH_MS = 28
const REASONING_LIMIT = 1600

/**
 * The single source of truth for the terminal app. Durable conversation
 * becomes {@link Block}s in `history` and is never mutated again, which lets
 * Ink write each finished block to the terminal exactly once. Transient stream
 * text and running tools live beside it and are flushed at a bounded rate.
 */
export class TuiStore {
  readonly history: Block[] = []
  liveText = ''
  liveReasoning = ''
  readonly tools: ToolLive[] = []
  status: AgentStatus = 'starting'
  ready = false
  provider = ''
  model = ''
  reasoningEffort: string | undefined
  contextWindow: number | undefined
  permission = ''
  sessionId = ''
  cwd = ''
  title = ''
  usageIn = 0
  usageOut = 0
  approval: ApprovalAsk | null = null
  question: QuestionAsk | null = null
  fatal: string | null = null
  hint = ''
  exiting = false

  private readonly queue: ApprovalAsk[] = []
  private readonly questionQueue: QuestionAsk[] = []
  private readonly listeners = new Set<() => void>()
  private version = 0
  private counter = 0
  private timer: ReturnType<typeof setTimeout> | null = null
  private depth = 0

  readonly subscribe = (listener: () => void): (() => void) => {
    this.listeners.add(listener)
    return () => { this.listeners.delete(listener) }
  }

  readonly getSnapshot = (): number => this.version

  /** Coalesce many structural appends (history replay) into one render. */
  batch(work: () => void): void {
    this.depth += 1
    try {
      work()
    } finally {
      this.depth -= 1
      if (this.depth === 0) this.emit(true)
    }
  }

  private emit(immediate = false): void {
    if (this.depth > 0) return
    if (immediate) {
      if (this.timer !== null) { clearTimeout(this.timer); this.timer = null }
      this.version += 1
      for (const listener of this.listeners) listener()
      return
    }
    if (this.timer !== null) return
    this.timer = setTimeout(() => {
      this.timer = null
      this.version += 1
      for (const listener of this.listeners) listener()
    }, TEXT_FLUSH_MS)
    this.timer.unref?.()
  }

  private nextId(): string {
    this.counter += 1
    return `b${this.counter}`
  }

  append(block: NewBlock): void {
    this.history.push({ ...block, id: this.nextId() } as Block)
    this.emit(true)
  }

  appendUser(text: string): void {
    if (text.trim() === '') return
    this.append({ kind: 'user', text })
  }

  appendNotice(text: string, tone: NoticeBlock['tone'] = 'info'): void {
    this.append({ kind: 'notice', text, tone })
  }

  setStarting(sessionId: string, provider: string, model: string): void {
    this.sessionId = sessionId
    this.provider = provider
    this.model = model
    this.emit(true)
  }

  setReady(cwd: string): void {
    this.cwd = cwd
    this.status = 'idle'
    this.ready = true
    this.emit(true)
  }

  setStatus(status: AgentStatus): void {
    if (this.status === status) return
    this.status = status
    this.emit(true)
  }

  setModel(provider: string, model: string, reasoningEffort?: string, contextWindow?: number): void {
    this.provider = provider
    this.model = model
    this.reasoningEffort = reasoningEffort
    if (contextWindow !== undefined) this.contextWindow = contextWindow
    this.emit(true)
  }

  /**
   * Clear every projection of the previous Session before a new or resumed one
   * mounts. Pending answerers fail closed because their Agent is being disposed.
   */
  resetSession(sessionId: string, provider: string, model: string, contextWindow?: number): void {
    this.resolveAllCancelled()
    this.history.length = 0
    this.tools.length = 0
    this.liveText = ''
    this.liveReasoning = ''
    this.sessionId = sessionId
    this.provider = provider
    this.model = model
    this.reasoningEffort = undefined
    this.contextWindow = contextWindow
    this.permission = ''
    this.title = ''
    this.usageIn = 0
    this.usageOut = 0
    this.status = 'starting'
    this.ready = false
    this.fatal = null
    this.hint = ''
    this.emit(true)
  }

  setPermission(name: string): void {
    if (name === this.permission) return
    this.permission = name
    this.emit(true)
  }

  setContextWindow(contextWindow: number | undefined): void {
    if (contextWindow === this.contextWindow) return
    this.contextWindow = contextWindow
    this.emit(true)
  }

  setTitle(title: string): void {
    if (title === this.title) return
    this.title = title
    this.emit(false)
  }

  addUsage(usage: { inputTokens?: number; outputTokens?: number } | undefined): void {
    if (usage === undefined) return
    if (typeof usage.inputTokens === 'number') this.usageIn += usage.inputTokens
    if (typeof usage.outputTokens === 'number') this.usageOut += usage.outputTokens
    this.emit(false)
  }

  appendText(delta: string): void {
    if (delta === '') return
    this.liveText += delta
    this.emit(false)
  }

  appendReasoning(delta: string): void {
    if (delta === '') return
    this.liveReasoning += delta
    if (this.liveReasoning.length > REASONING_LIMIT) {
      this.liveReasoning = this.liveReasoning.slice(-REASONING_LIMIT)
    }
    this.emit(false)
  }

  resetLive(): void {
    if (this.liveText === '' && this.liveReasoning === '') return
    this.liveText = ''
    this.liveReasoning = ''
    this.emit(true)
  }

  commitAssistant(text: string): void {
    const body = text.trim() === '' ? '' : text
    this.liveText = ''
    this.liveReasoning = ''
    if (body !== '') this.append({ kind: 'assistant', text: body })
    else this.emit(true)
  }

  startTool(callId: string, name: string, summary: string): void {
    if (this.tools.some(tool => tool.callId === callId)) return
    this.tools.push({ callId, name, summary, startedAt: Date.now() })
    this.emit(true)
  }

  finishTool(callId: string, content: unknown, isError: boolean, startedAt?: number): void {
    const index = this.tools.findIndex(tool => tool.callId === callId)
    const live = index >= 0 ? this.tools[index] : undefined
    if (index >= 0) this.tools.splice(index, 1)
    const output = textOfContent(content)
    this.append({
      kind: 'tool',
      callId,
      name: live?.name ?? 'tool',
      summary: live?.summary ?? '',
      status: isError ? 'error' : 'ok',
      output,
      durationMs: Date.now() - (live?.startedAt ?? startedAt ?? Date.now()),
    })
  }

  askApproval(request: { toolName: string; reason?: string; callId?: string }): Promise<ApprovalOutcome> {
    return new Promise(resolve => {
      const ask: ApprovalAsk = {
        id: this.nextId(),
        toolName: request.toolName,
        reason: request.reason,
        callId: request.callId,
        resolve,
      }
      if (this.exiting) { resolve('cancelled'); return }
      if (this.approval === null) {
        this.approval = ask
        this.emit(true)
      } else {
        this.queue.push(ask)
        this.emit(true)
      }
    })
  }

  answerApproval(outcome: ApprovalOutcome): void {
    const current = this.approval
    if (current === null) return
    this.approval = this.queue.shift() ?? null
    current.resolve(outcome)
    this.emit(true)
  }

  askQuestions(questions: QuestionItem[]): Promise<QuestionAnswer> {
    return new Promise(resolve => {
      const ask: QuestionAsk = { id: this.nextId(), questions, resolve }
      if (this.exiting) { resolve({ cancelled: true }); return }
      if (this.question === null) {
        this.question = ask
        this.emit(true)
      } else {
        this.questionQueue.push(ask)
        this.emit(true)
      }
    })
  }

  answerQuestions(answer: QuestionAnswer): void {
    const current = this.question
    if (current === null) return
    this.question = this.questionQueue.shift() ?? null
    current.resolve(answer)
    this.emit(true)
  }

  fail(message: string): void {
    this.fatal = message
    this.status = 'idle'
    this.exiting = true
    this.resolveAllCancelled()
    this.emit(true)
  }

  private resolveAllCancelled(): void {
    if (this.approval !== null) { this.approval.resolve('cancelled'); this.approval = null }
    for (const ask of this.queue) ask.resolve('cancelled')
    this.queue.length = 0
    if (this.question !== null) { this.question.resolve({ cancelled: true }); this.question = null }
    for (const ask of this.questionQueue) ask.resolve({ cancelled: true })
    this.questionQueue.length = 0
    this.liveText = ''
    this.liveReasoning = ''
    this.tools.length = 0
  }

  beginShutdown(): void {
    this.exiting = true
    this.resolveAllCancelled()
    this.emit(true)
  }

  dispose(): void {
    if (this.timer !== null) { clearTimeout(this.timer); this.timer = null }
    this.listeners.clear()
  }
}