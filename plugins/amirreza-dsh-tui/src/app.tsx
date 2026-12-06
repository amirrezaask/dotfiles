import React, { useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore } from 'react'
import { Box, Text, Static, useApp, useInput } from 'ink'
import { Markdown } from './markdown.tsx'
import type { Block, QuestionAsk, QuestionAnswerItem, TuiStore, ToolBlock } from './store.ts'
import { fuzzyScore, type ModelChoice } from './models.ts'
import { compactComposer, tailLines } from './limits.ts'
import { parseSlash, rankCommands } from './commands.ts'
import { formatDuration, formatTokens, previewOutput } from './tool-format.ts'
import type { PermissionOption, SessionChoice, TuiRuntime } from './runtime.ts'

const SPINNER = ['⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏']

/** Keep the dynamic area shorter than the terminal so Ink never clears every frame. */
function useTerminalSize(): { rows: number; columns: number } {
  const [size, setSize] = useState({
    rows: process.stdout.rows ?? 40,
    columns: process.stdout.columns ?? 100,
  })
  useEffect(() => {
    const update = (): void => setSize({
      rows: process.stdout.rows ?? 40,
      columns: process.stdout.columns ?? 100,
    })
    process.stdout.on('resize', update)
    return () => { process.stdout.off('resize', update) }
  }, [])
  return size
}


function shortModel(name: string, max = 34): string {
  return name.length <= max ? name : `${name.slice(0, max - 1)}…`
}

function Spinner({ active, color = 'yellow' }: { active: boolean; color?: string }): React.ReactElement {
  const [frame, setFrame] = useState(0)
  useEffect(() => {
    if (!active) return
    const timer = setInterval(() => setFrame(value => (value + 1) % SPINNER.length), 80)
    return () => clearInterval(timer)
  }, [active])
  return <Text color={color}>{active ? SPINNER[frame] : '●'}</Text>
}

function ToolBlockView({ block }: { block: ToolBlock }): React.ReactElement {
  const output = useMemo(() => previewOutput(block.output), [block.output])
  return (
    <Box flexDirection="column" marginTop={1}>
      <Box>
        <Text color={block.status === 'error' ? 'red' : 'green'}>{block.status === 'error' ? '✖' : '●'}</Text>
        <Text bold> {block.name}</Text>
        {block.summary !== '' ? <Text dimColor> {block.summary}</Text> : null}
        {block.durationMs > 0 ? <Text dimColor> · {formatDuration(block.durationMs)}</Text> : null}
      </Box>
      {output !== '' ? (
        <Box paddingLeft={2}>
          <Text dimColor>{output}</Text>
        </Box>
      ) : null}
    </Box>
  )
}

function BlockView({ block }: { block: Block }): React.ReactElement {
  switch (block.kind) {
    case 'user':
      return (
        <Box marginTop={1}>
          <Text color="cyan" bold>{'❯ '}</Text>
          <Text>{block.text}</Text>
        </Box>
      )
    case 'assistant':
      return (
        <Box marginTop={1}>
          <Markdown text={block.text} />
        </Box>
      )
    case 'tool':
      return <ToolBlockView block={block} />
    case 'notice': {
      const color = block.tone === 'error' ? 'red' : block.tone === 'success' ? 'green' : block.tone === 'muted' ? 'gray' : 'blue'
      return (
        <Box marginTop={1}>
          <Text color={color}>{block.tone === 'error' ? '✖ ' : '· '}</Text>
          <Text color={color} dimColor={block.tone === 'muted'}>{block.text}</Text>
        </Box>
      )
    }
    default:
      return <Text> </Text>
  }
}

function ApprovalView({ store }: { store: TuiStore }): React.ReactElement | null {
  const approval = store.approval
  if (approval === null) return null
  const live = approval.callId === undefined
    ? undefined
    : store.tools.find(tool => tool.callId === approval.callId)
  return (
    <Box flexDirection="column" borderStyle="round" borderColor="yellow" paddingX={1} marginTop={1}>
      <Text bold color="yellow">Permission needed</Text>
      <Text><Text bold>{approval.toolName}</Text>{live !== undefined ? <Text dimColor> {live.summary}</Text> : null}</Text>
      {approval.reason !== undefined ? <Text dimColor>{approval.reason}</Text> : null}
      <Text>
        <Text color="green">y</Text> allow once   <Text color="red">n</Text> deny   <Text dimColor>esc cancel</Text>
      </Text>
    </Box>
  )
}

function QuestionView({ store, onAnswer }: {
  store: TuiStore
  onAnswer: (answer: QuestionAnswerItem[] | 'cancelled') => void
}): React.ReactElement | null {
  const ask = store.question
  if (ask === null) return null
  return <QuestionBody key={ask.id} ask={ask} onAnswer={onAnswer} />
}

function QuestionBody({ ask, onAnswer }: {
  ask: QuestionAsk
  onAnswer: (answer: QuestionAnswerItem[] | 'cancelled') => void
}): React.ReactElement {
  const [index, setIndex] = useState(0)
  const [option, setOption] = useState(0)
  const [selected, setSelected] = useState<string[]>([])
  const [answers, setAnswers] = useState<QuestionAnswerItem[]>([])
  const [text, setText] = useState('')
  const question = ask.questions[index]

  const finish = useCallback((item: QuestionAnswerItem): void => {
    const next = [...answers, item]
    if (index + 1 < ask.questions.length) {
      setAnswers(next)
      setIndex(index + 1)
      setOption(0)
      setSelected([])
      setText('')
    } else {
      onAnswer(next)
    }
  }, [answers, ask.questions.length, index, onAnswer])

  useInput((input, key) => {
    if (key.escape) { onAnswer('cancelled'); return }
    if (question === undefined) { onAnswer('cancelled'); return }
    if (question.options === undefined || question.options.length === 0) {
      if (key.return) {
        finish({ id: question.id, selected: [], ...text.trim() === '' ? {} : { custom: text } })
        return
      }
      if (key.backspace) { setText(value => value.slice(0, -1)); return }
      if (key.ctrl && input === 'c') { onAnswer('cancelled'); return }
      if (!key.ctrl && !key.meta && input !== '') setText(value => value + input)
      return
    }
    if (key.upArrow) { setOption(value => (value - 1 + question.options!.length) % question.options!.length); return }
    if (key.downArrow) { setOption(value => (value + 1) % question.options!.length); return }
    if (input === ' ' && question.multiSelect === true) {
      const label = question.options[option]!.label
      setSelected(value => value.includes(label) ? value.filter(item => item !== label) : [...value, label])
      return
    }
    if (key.return) {
      const label = question.options[option]!.label
      if (question.multiSelect === true) {
        const chosen = selected.includes(label) ? selected : [...selected, label]
        if (chosen.length === 0) return
        finish({ id: question.id, selected: chosen })
      } else {
        finish({ id: question.id, selected: [label] })
      }
    }
  })

  return (
    <Box flexDirection="column" borderStyle="round" borderColor="cyan" paddingX={1} marginTop={1}>
      <Text bold color="cyan">{question?.header ?? 'Question'}</Text>
      <Text>{question?.question ?? 'The agent asked a question.'}</Text>
      {question?.detail !== undefined ? <Text dimColor>{question.detail}</Text> : null}
      {question?.options?.map((item, position) => {
        const active = position === option
        const checked = selected.includes(item.label)
        return (
          <Text key={item.label} color={active ? 'cyan' : undefined} inverse={active}>
            {question.multiSelect === true ? `[${checked ? 'x' : ' '}] ` : `${active ? '❯' : ' '} `}
            {item.label}
            {item.description !== undefined ? <Text dimColor>  {item.description}</Text> : null}
          </Text>
        )
      })}
      {question?.options === undefined || question.options.length === 0 ? (
        <Text><Text color="green">{'> '}</Text>{text}<Text inverse> </Text></Text>
      ) : null}
      <Text dimColor>
        {question?.options?.length ? '↑/↓ choose · enter select · esc cancel' : 'type an answer · enter send · esc cancel'}
      </Text>
    </Box>
  )
}

function StatusLine({ store }: { store: TuiStore }): React.ReactElement {
  const running = store.status === 'running'
  const label = store.status === 'starting' ? 'starting' : store.status === 'running' ? 'working' : 'ready'
  const effort = store.reasoningEffort === undefined ? '' : `:${store.reasoningEffort}`
  const tokens = store.usageIn + store.usageOut
  const cwd = store.cwd === '' ? '' : store.cwd.split('/').filter(Boolean).at(-1) ?? ''
  return (
    <Box justifyContent="space-between" width="100%" marginTop={1}>
      <Box flexShrink={1}>
        <Spinner active={running} />
        <Text> </Text>
        <Text color={running ? 'yellow' : 'green'}>{label}</Text>
        {store.model !== '' ? <Text dimColor> · {shortModel(store.model, 26)}{effort}</Text> : null}
        {store.permission !== '' ? <Text dimColor> · {store.permission}</Text> : null}
      </Box>
      <Box flexShrink={1}>
        <Text dimColor wrap="truncate">{tokens > 0 ? `${formatTokens(tokens)} tokens · ${cwd}` : cwd}</Text>
      </Box>
    </Box>
  )
}

function Composer({ store, buffer, cursor, columns }: {
  store: TuiStore
  buffer: string
  cursor: number
  columns: number
}): React.ReactElement {
  const running = store.status === 'running'
  const lines = buffer.split('\n')
  const compact = buffer.length > Math.max(160, columns * 2) || lines.length > 6
  if (compact) {
    // Keep the composer one visual line tall for a pasted or very long prompt.
    const preview = compactComposer(buffer, cursor, columns)
    return (
      <Box borderStyle="round" borderColor={running ? 'yellow' : 'gray'} paddingX={1} width="100%">
        <Text color={running ? 'yellow' : 'green'}>{'> '}</Text>
        <Text>{preview.start > 0 ? '…' : ''}{preview.before}</Text>
        <Text inverse>{preview.after === '' ? ' ' : preview.after}</Text>
        <Text>{preview.rest}</Text>
      </Box>
    )
  }
  const before = buffer.slice(0, cursor)
  const after = buffer.slice(cursor)
  return (
    <Box borderStyle="round" borderColor={running ? 'yellow' : 'gray'} paddingX={1} width="100%">
      <Text color={running ? 'yellow' : 'green'}>{'> '}</Text>
      <Text>{before}</Text>
      <Text inverse>{after.slice(0, 1) === '' ? ' ' : after.slice(0, 1)}</Text>
      <Text>{after.slice(1)}</Text>
    </Box>
  )
}

interface PickerItem {
  id: string
  label: string
  description?: string
  badge?: string
  model?: ModelChoice
  effort?: { id: string; name: string; description?: string }
  session?: SessionChoice
  permission?: string
}

interface PickerState {
  kind: 'model' | 'effort' | 'resume' | 'permissions'
  title: string
  query: string
  index: number
  items: PickerItem[]
  loading: boolean
  error?: string
  empty?: string
  model?: ModelChoice
}

function scoreItems(items: readonly PickerItem[], query: string): PickerItem[] {
  const needle = query.trim()
  if (needle === '') return [...items]
  return items
    .map((item, index) => {
      const score = fuzzyScore(needle, `${item.label} ${item.description ?? ''} ${item.id}`)
      return score === undefined ? undefined : { item, score, index }
    })
    .filter((entry): entry is { item: PickerItem; score: number; index: number } => entry !== undefined)
    .sort((left, right) => left.score - right.score || left.index - right.index)
    .map(entry => entry.item)
}

function PickerView({ picker, items, index, rows }: {
  picker: PickerState
  items: readonly PickerItem[]
  index: number
  rows: number
}): React.ReactElement {
  const size = Math.max(3, Math.min(10, rows - 16))
  const start = Math.max(0, Math.min(index - Math.floor(size / 2), items.length - size))
  const window = items.slice(start, start + size)
  return (
    <Box flexDirection="column" borderStyle="round" borderColor="cyan" paddingX={1} marginTop={1}>
      <Box>
        <Text bold color="cyan">{picker.title}</Text>
        {picker.loading ? <Text> </Text> : null}
        {picker.loading ? <Spinner active /> : null}
      </Box>
      <Text><Text color="green">search </Text>{picker.query}<Text inverse> </Text></Text>
      {picker.error !== undefined ? <Text color="red">{picker.error}</Text> : null}
      {items.length === 0 && !picker.loading ? <Text dimColor>{picker.empty ?? 'No matches'}</Text> : null}
      {items.length > 0 ? (
        <Box flexDirection="column" marginTop={0}>
          {window.map((item, offset) => {
            const active = start + offset === index
            return (
              <Text key={item.id} color={active ? 'cyan' : undefined} inverse={active}>
                {active ? '❯ ' : '  '}{item.label}
                {item.badge !== undefined ? <Text color="green"> [{item.badge}]</Text> : null}
                {item.description !== undefined ? <Text dimColor>  {item.description}</Text> : null}
              </Text>
            )
          })}
        </Box>
      ) : null}
      <Text dimColor>↑/↓ select · enter confirm · esc cancel</Text>
    </Box>
  )
}

export function App({ store, runtime }: { store: TuiStore; runtime: TuiRuntime }): React.ReactElement {
  const version = useSyncExternalStore(store.subscribe, store.getSnapshot)
  const { rows, columns } = useTerminalSize()
  const liveLimit = Math.max(2, Math.min(10, rows - 22))
  const toolLimit = Math.max(1, Math.min(3, rows - 26))
  const { exit } = useApp()
  const [buffer, setBuffer] = useState('')
  const [cursor, setCursor] = useState(0)
  const [prompts, setPrompts] = useState<string[]>([])
  const [promptIndex, setPromptIndex] = useState(-1)
  const [hint, setHint] = useState('')
  const [picker, setPicker] = useState<PickerState | null>(null)
  const [suggestionIndex, setSuggestionIndex] = useState(0)
  const lastInterrupt = useRef(0)
  const quitting = useRef(false)

  const historyLength = store.history.length
  const history = useMemo(() => store.history.slice(), [historyLength])

  const commands = useMemo(
    () => runtime.commandList(),
    // The DSH registry list is session-scoped; local commands never change.
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [store.sessionId, store.ready],
  )

  const suggestions = useMemo(() => {
    if (picker !== null) return []
    if (!buffer.startsWith('/') || buffer.slice(1).includes(' ')) return []
    return rankCommands(commands, buffer.slice(1)).slice(0, 7)
  }, [buffer, commands, picker])

  useEffect(() => { setSuggestionIndex(0) }, [buffer])

  const quit = useCallback(async (code: number): Promise<void> => {
    if (quitting.current) return
    quitting.current = true
    runtime.exitCode = code
    await runtime.shutdown()
    exit()
  }, [exit, runtime])

  const formatSession = (session: SessionChoice): PickerItem => ({
    id: session.id,
    label: session.title ?? session.id,
    description: [
      session.cwd ?? '',
      new Date(session.createdAt).toLocaleString(),
      session.live ? 'live' : '',
    ].filter(Boolean).join(' · '),
    session,
  })

  const openModelPicker = async (query: string): Promise<void> => {
    setPicker({ kind: 'model', title: 'Select model', query, index: 0, items: [], loading: true })
    try {
      const catalog = await runtime.listModels()
      const current = runtime.currentSelection()
      const items: PickerItem[] = catalog.models.map(model => ({
        id: `${model.provider}/${model.model}`,
        label: model.name,
        description: [
          model.providerName,
          model.model,
          model.contextWindow === undefined ? '' : `${formatTokens(model.contextWindow)} ctx`,
        ].filter(Boolean).join(' · '),
        ...model.provider === current.provider && model.model === current.model ? { badge: 'current' } : {},
        model,
      }))
      setPicker(previous => {
        if (previous === null || previous.kind !== 'model') return previous
        const currentIndex = items.findIndex(item =>
          item.model?.provider === current.provider && item.model.model === current.model)
        return {
          ...previous,
          items,
          loading: false,
          ...catalog.failures.length === 0 ? {} : { error: `provider unavailable: ${catalog.failures[0]}` },
          ...items.length === 0 ? { empty: 'No models are available' } : {},
          index: previous.query.trim() === '' ? Math.max(0, currentIndex) : 0,
        }
      })
    } catch (error) {
      setPicker(previous => previous === null ? null : { ...previous, loading: false, error: messageOf(error) })
    }
  }

  const applyModel = async (model: ModelChoice, effort?: string): Promise<void> => {
    setPicker(null)
    try {
      await runtime.selectModel({
        provider: model.provider,
        model: model.model,
        ...effort === undefined ? {} : { reasoningEffort: effort },
      })
      store.appendNotice(`model ${model.name}${effort === undefined ? '' : ` · ${effort}`}`, 'muted')
    } catch (error) {
      store.appendNotice(messageOf(error), 'error')
    }
  }

  const chooseModel = (model: ModelChoice): void => {
    const efforts = model.reasoning?.efforts ?? []
    if (efforts.length === 0) { void applyModel(model); return }
    const defaultEffort = model.reasoning?.defaultEffort
    setPicker({
      kind: 'effort',
      title: `${model.name} · reasoning effort`,
      query: '',
      model,
      loading: false,
      index: defaultEffort === undefined ? 0 : Math.max(0, efforts.findIndex(effort => effort.id === defaultEffort) + 1),
      items: [
        { id: 'default', label: 'Default', description: defaultEffort === undefined ? 'adapter default' : `adapter default (${defaultEffort})`, effort: { id: 'default', name: 'Default' } },
        ...efforts.map(effort => ({
          id: effort.id,
          label: effort.name,
          description: effort.description,
          effort: { id: effort.id, name: effort.name, ...effort.description === undefined ? {} : { description: effort.description } },
        })),
      ],
    })
  }

  const openResumePicker = async (query: string): Promise<void> => {
    setPicker({ kind: 'resume', title: 'Resume session', query, index: 0, items: [], loading: true })
    try {
      const sessions = (await runtime.listSessions()).filter(session =>
        session.id !== store.sessionId && !session.live)
      setPicker(previous => previous === null || previous.kind !== 'resume' ? previous : {
        ...previous,
        items: sessions.map(formatSession),
        loading: false,
        ...sessions.length === 0 ? { empty: 'No other saved sessions' } : {},
      })
    } catch (error) {
      setPicker(previous => previous === null ? null : { ...previous, loading: false, error: messageOf(error) })
    }
  }

  const openPermissionPicker = (): void => {
    const { current, options } = runtime.listPermissions()
    setPicker({
      kind: 'permissions',
      title: 'Permission preset',
      query: '',
      loading: false,
      index: Math.max(0, options.findIndex(option => option.name === current)),
      ...options.length === 0 ? { empty: 'No permission presets are configured' } : {},
      items: options.map((option: PermissionOption) => ({
        id: option.name,
        label: option.name,
        description: option.description,
        ...option.name === current ? { badge: 'current' } : {},
        permission: option.name,
      })),
    })
  }

  const resumeChoice = async (session: SessionChoice): Promise<void> => {
    setPicker(null)
    if (session.id === store.sessionId) { store.appendNotice('already in this session', 'muted'); return }
    try {
      await runtime.resumeSession(session.id)
      store.appendNotice(`resumed ${session.id}`, 'muted')
    } catch (error) {
      store.appendNotice(`resume failed: ${messageOf(error)}`, 'error')
    }
  }

  const handlePickerSelect = (item: PickerItem | undefined): void => {
    if (picker === null || item === undefined) return
    switch (picker.kind) {
      case 'model': if (item.model !== undefined) chooseModel(item.model); return
      case 'effort':
        if (picker.model !== undefined) {
          const effort = item.effort?.id
          void applyModel(picker.model, effort === 'default' ? undefined : effort)
        }
        return
      case 'resume': if (item.session !== undefined) void resumeChoice(item.session); return
      case 'permissions':
        if (item.permission !== undefined) {
          try {
            runtime.setPermission(item.permission)
            store.appendNotice(`permission preset ${item.permission}`, 'muted')
          } catch (error) {
            store.appendNotice(messageOf(error), 'error')
          }
          setPicker(null)
        }
        return
    }
  }

  const statusText = (): string => [
    `session ${store.sessionId || 'starting'}`,
    `model ${store.provider}/${store.model}${store.reasoningEffort === undefined ? '' : ` (${store.reasoningEffort})`}`,
    `cwd ${store.cwd}`,
    `status ${store.status}${store.permission === '' ? '' : ` · ${store.permission}`}`,
    `tokens ${formatTokens(store.usageIn + store.usageOut)} (in ${formatTokens(store.usageIn)}, out ${formatTokens(store.usageOut)})`,
  ].join('\n')

  const runSlash = async (text: string): Promise<void> => {
    const parsed = parseSlash(text)
    if (parsed === undefined) {
      store.appendNotice(`unknown command: ${text}`, 'error')
      return
    }
    switch (parsed.name) {
      case 'quit':
      case 'exit':
        void quit(store.fatal === null ? 0 : 1)
        return
      case 'help': {
        const lines = commands.map(command =>
          `/${command.name}${command.input === undefined ? '' : ` ${command.input}`}  ${command.description}`)
        store.appendNotice(`commands\n${lines.join('\n')}`, 'muted')
        return
      }
      case 'model':
        void openModelPicker(parsed.raw.trim())
        return
      case 'new':
      case 'clear': {
        try {
          const sessionId = await runtime.newSession()
          store.appendNotice(`${parsed.name === 'new' ? 'new' : 'fresh'} session ${sessionId}`, 'muted')
        } catch (error) {
          store.appendNotice(messageOf(error), 'error')
        }
        return
      }
      case 'resume':
        void openResumePicker(parsed.raw.trim())
        return
      case 'permissions':
        openPermissionPicker()
        return
      case 'init':
        runtime.submit('Analyze this repository and write an AGENTS.md that tells future coding agents how to build, test, and work in it. Keep it concise and repository-specific.')
        return
      case 'export':
        try { store.appendNotice('exported ' + await runtime.exportTranscript(), 'success') }
        catch (error) { store.appendNotice(messageOf(error), 'error') }
        return
      case 'status':
        store.appendNotice(statusText(), 'muted')
        return
      case 'cost':
        store.appendNotice(
          `usage · in ${formatTokens(store.usageIn)} · out ${formatTokens(store.usageOut)} · total ${formatTokens(store.usageIn + store.usageOut)}`,
          'muted',
        )
        return
      case 'context': {
        const total = store.usageIn + store.usageOut
        store.appendNotice(
          store.contextWindow === undefined
            ? `context · ${formatTokens(total)} tokens this session · window unknown`
            : `context · ${formatTokens(total)} tokens this session · window ${formatTokens(store.contextWindow)}`,
          'muted',
        )
        return
      }
      default: {
        try {
          const result = await runtime.runDshCommand(text)
          store.appendNotice(result.text, result.kind === 'success' ? 'success' : 'error')
        } catch (error) {
          store.appendNotice(messageOf(error), 'error')
        }
      }
    }
  }

  const insert = useCallback((text: string): void => {
    setBuffer(value => value.slice(0, cursor) + text + value.slice(cursor))
    setCursor(value => value + text.length)
  }, [cursor])

  const submitText = useCallback((value: string): void => {
    const text = value.trim()
    if (text === '') return
    setPrompts(prompts => [...prompts, text])
    setPromptIndex(-1)
    setBuffer('')
    setCursor(0)
    if (text.startsWith('/')) { void runSlash(text); return }
    runtime.submit(text)
  }, [runSlash, runtime])

  const submit = useCallback((): void => submitText(buffer), [buffer, submitText])

  const suggestionStart = Math.max(0, Math.min(suggestionIndex - 3, suggestions.length - 7))
  const visibleSuggestions = suggestions.slice(suggestionStart, suggestionStart + 7)
  const pickerItems = picker === null ? [] : scoreItems(picker.items, picker.query)
  const pickerIndex = picker === null ? 0 : Math.min(picker.index, Math.max(0, pickerItems.length - 1))

  useInput((input, key) => {
    if (store.exiting && !store.fatal) { void quit(0); return }
    if (picker !== null) {
      if (key.escape) { setPicker(null); return }
      if (key.upArrow) {
        setPicker({ ...picker, index: (pickerIndex - 1 + Math.max(1, pickerItems.length)) % Math.max(1, pickerItems.length) })
        return
      }
      if (key.downArrow) {
        setPicker({ ...picker, index: (pickerIndex + 1) % Math.max(1, pickerItems.length) })
        return
      }
      if (key.return) { handlePickerSelect(pickerItems[pickerIndex]); return }
      if (key.backspace) { setPicker({ ...picker, query: picker.query.slice(0, -1), index: 0 }); return }
      if (!key.ctrl && !key.meta && input !== '') {
        setPicker({ ...picker, query: picker.query + input, index: 0 })
      }
      return
    }
    if (store.approval !== null) {
      if (input === 'y' || input === 'Y') { store.answerApproval('allowed-once'); return }
      if (input === 'n' || input === 'N') { store.answerApproval('rejected'); return }
      if (key.escape || (key.ctrl && input === 'c')) { store.answerApproval('cancelled'); return }
      return
    }
    if (store.question !== null) return

    if (key.ctrl && input === 'c') {
      const now = Date.now()
      if (store.status === 'running') {
        if (now - lastInterrupt.current < 900) { void quit(store.fatal === null ? 0 : 1); return }
        lastInterrupt.current = now
        runtime.cancel()
        return
      }
      if (buffer !== '') { setBuffer(''); setCursor(0); return }
      if (now - lastInterrupt.current < 900) { void quit(store.fatal === null ? 0 : 1); return }
      lastInterrupt.current = now
      setHint('press ctrl+c again to quit')
      setTimeout(() => setHint(''), 1600).unref?.()
      return
    }
    if (key.ctrl && input === 'd') {
      if (buffer === '' && store.status !== 'running') void quit(0)
      return
    }
    if (key.escape) {
      if (store.status === 'running') runtime.cancel()
      else if (buffer !== '') { setBuffer(''); setCursor(0) }
      return
    }
    if (store.fatal !== null) return
    // Ink delivers a fast keystroke run or a paste as one chunk. Keep the
    // literal text, but honour the newline that ends it as submission.
    if (!key.ctrl && !key.meta && /[\r\n]/.test(input) && input !== '\r' && input !== '\n') {
      const normalized = input.replace(/\r\n/g, '\n').replace(/\r/g, '\n')
      const trailing = /\n$/.test(normalized)
      const body = trailing ? normalized.replace(/\n+$/, '') : normalized
      const next = buffer.slice(0, cursor) + body + buffer.slice(cursor)
      if (trailing) submitText(next)
      else { setBuffer(next); setCursor(cursor + body.length) }
      return
    }
    if (key.return) {
      if (suggestions.length > 0 && !buffer.includes(' ')) {
        const chosen = suggestions[Math.min(suggestionIndex, suggestions.length - 1)]
        setBuffer('')
        setCursor(0)
        if (chosen !== undefined) void runSlash(`/${chosen.name}`)
        return
      }
      if (key.meta || key.shift) { insert('\n'); return }
      submit()
      return
    }
    if (key.ctrl && input === 'j') { insert('\n'); return }
    if (key.tab) {
      if (suggestions.length > 0) {
        const chosen = suggestions[Math.min(suggestionIndex, suggestions.length - 1)]
        if (chosen !== undefined) {
          const completed = `/${chosen.name}${chosen.input === undefined ? '' : ' '}`
          setBuffer(completed)
          setCursor(completed.length)
        }
      }
      return
    }
    if (key.backspace || key.delete) {
      if (cursor === 0) return
      setBuffer(value => value.slice(0, cursor - 1) + value.slice(cursor))
      setCursor(value => value - 1)
      return
    }
    if (key.leftArrow) { setCursor(value => Math.max(0, value - 1)); return }
    if (key.rightArrow) { setCursor(value => Math.min(buffer.length, value + 1)); return }
    if (key.ctrl && input === 'a') { setCursor(0); return }
    if (key.ctrl && input === 'e') { setCursor(buffer.length); return }
    if (key.ctrl && input === 'u') { setBuffer(''); setCursor(0); return }
    if (key.ctrl && input === 'k') { setBuffer(value => value.slice(0, cursor)); return }
    if (key.ctrl && input === 'w') {
      const before = buffer.slice(0, cursor).replace(/\s*\S+\s*$/, '')
      setBuffer(before + buffer.slice(cursor))
      setCursor(before.length)
      return
    }
    if (key.upArrow || key.downArrow) {
      if (suggestions.length > 0) {
        setSuggestionIndex(value => key.upArrow
          ? (value - 1 + suggestions.length) % suggestions.length
          : (value + 1) % suggestions.length)
        return
      }
      if (prompts.length === 0) return
      const next = key.upArrow
        ? (promptIndex < 0 ? prompts.length - 1 : Math.max(0, promptIndex - 1))
        : (promptIndex < 0 ? -1 : Math.min(prompts.length - 1, promptIndex + 1))
      setPromptIndex(next)
      const value = next >= 0 ? prompts[next]! : ''
      setBuffer(value)
      setCursor(value.length)
      return
    }
    if (input !== '' && !key.ctrl && !key.meta) insert(input)
  })

  const welcome = !store.ready && store.fatal === null
  const showPrompt = store.ready && store.question === null && picker === null && store.fatal === null

  return (
    <Box flexDirection="column" paddingX={1}>
      <Box marginBottom={1}>
        <Text bold color="magenta">◆ DeepSeek Harness</Text>
        <Text dimColor>  {shortModel(store.model, 40)}</Text>
      </Box>
      {welcome ? (
        <Box>
          <Spinner active />
          <Text dimColor>  starting the agent…</Text>
        </Box>
      ) : null}
      <Static items={history}>
        {(block: Block) => <BlockView key={block.id} block={block} />}
      </Static>
      {store.liveReasoning !== '' && store.liveText === '' ? (
        <Box paddingLeft={1}><Text dimColor>{'∴ thinking '}{store.liveReasoning.split('\n').slice(-3).join('\n')}</Text></Box>
      ) : null}
      {store.liveText !== '' ? (
        <Box paddingLeft={1} marginTop={1}>
          <Text>{tailLines(store.liveText, liveLimit, columns)}</Text>
        </Box>
      ) : null}
      {store.tools.slice(-toolLimit).map(tool => (
        <Box key={tool.callId} marginTop={1}>
          <Spinner active />
          <Text bold> {tool.name}</Text>
          {tool.summary !== '' ? <Text dimColor> {tool.summary}</Text> : null}
        </Box>
      ))}
      {store.tools.length > toolLimit ? (
        <Text dimColor>  … {store.tools.length - toolLimit} more running</Text>
      ) : null}
      {store.fatal !== null ? (
        <Box marginTop={1} flexDirection="column">
          <Text color="red" bold>✖ {store.fatal}</Text>
          <Text dimColor>press ctrl+c to exit</Text>
        </Box>
      ) : null}
      {suggestions.length > 0 ? (
        <Box flexDirection="column" paddingLeft={2} marginTop={1}>
          {visibleSuggestions.map((command, position) => (
            <Text key={command.name} color={suggestionStart + position === suggestionIndex ? 'cyan' : undefined} inverse={suggestionStart + position === suggestionIndex}>
              /{command.name}{command.input === undefined ? '' : ` ${command.input}`}
              <Text dimColor>  {command.description}</Text>
            </Text>
          ))}
        </Box>
      ) : null}
      {picker !== null ? (
        <PickerView picker={picker} items={pickerItems} index={pickerIndex} rows={rows} />
      ) : null}
      {store.approval !== null ? <ApprovalView store={store} /> : null}
      {store.question !== null ? (
        <QuestionView store={store} onAnswer={answer => {
          if (answer === 'cancelled') store.answerQuestions({ cancelled: true })
          else store.answerQuestions({ answers: answer })
        }} />
      ) : null}
      <StatusLine store={store} />
      {showPrompt ? <Composer store={store} buffer={buffer} cursor={cursor} columns={columns} /> : null}
      <Box>
        <Text dimColor>
          {hint !== ''
            ? hint
            : picker !== null
              ? 'picker open'
              : store.approval !== null
                ? 'approval pending'
                : 'enter send · / commands · ctrl+j newline · esc interrupt · ctrl+c twice to quit'}
        </Text>
      </Box>
    </Box>
  )
}

function messageOf(error: unknown): string {
  if (error instanceof Error) return error.message
  if (error !== null && typeof error === 'object') {
    const message = (error as { message?: unknown }).message
    const code = (error as { code?: unknown }).code
    if (typeof message === 'string') return typeof code === 'string' ? `${code}: ${message}` : message
  }
  return String(error)
}