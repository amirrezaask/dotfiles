import React, { useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore } from 'react'
import { Box, Text, Static, useApp, useInput } from 'ink'
import { Markdown } from './markdown.tsx'
import type { Block, QuestionAsk, QuestionAnswerItem, TuiStore, ToolBlock } from './store.ts'
import { formatDuration, formatTokens, previewOutput } from './tool-format.ts'
import type { TuiRuntime } from './runtime.ts'

const SPINNER = ['⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏']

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
  const cwd = store.cwd === '' ? '' : store.cwd.replace(process.env.HOME ?? '', '~')
  return (
    <Box justifyContent="space-between" width="100%" marginTop={1}>
      <Box>
        <Spinner active={running} />
        <Text> </Text>
        <Text color={running ? 'yellow' : 'green'}>{label}</Text>
        {store.model !== '' ? <Text dimColor> · {store.model}{effort}</Text> : null}
      </Box>
      <Box>
        {tokens > 0 ? <Text dimColor>{formatTokens(tokens)} tokens · </Text> : null}
        <Text dimColor>{cwd}</Text>
      </Box>
    </Box>
  )
}

function Composer({ store, buffer, cursor }: {
  store: TuiStore
  buffer: string
  cursor: number
}): React.ReactElement {
  const before = buffer.slice(0, cursor)
  const after = buffer.slice(cursor)
  const running = store.status === 'running'
  return (
    <Box borderStyle="round" borderColor={running ? 'yellow' : 'gray'} paddingX={1} width="100%">
      <Text color={running ? 'yellow' : 'green'}>{'> '}</Text>
      <Text>{before}</Text>
      <Text inverse>{after.slice(0, 1) === '' ? ' ' : after.slice(0, 1)}</Text>
      <Text>{after.slice(1)}</Text>
    </Box>
  )
}

export function App({ store, runtime }: { store: TuiStore; runtime: TuiRuntime }): React.ReactElement {
  const version = useSyncExternalStore(store.subscribe, store.getSnapshot)
  // Static memoizes on the items array identity, so hand it a fresh slice per
  // committed version; anything else leaves new blocks invisible.
  const historyLength = store.history.length
  const history = useMemo(() => store.history.slice(), [historyLength])
  const { exit } = useApp()
  const [buffer, setBuffer] = useState('')
  const [cursor, setCursor] = useState(0)
  const [prompts, setPrompts] = useState<string[]>([])
  const [promptIndex, setPromptIndex] = useState(-1)
  const [hint, setHint] = useState('')
  const lastInterrupt = useRef(0)
  const quitting = useRef(false)

  const quit = useCallback(async (code: number): Promise<void> => {
    if (quitting.current) return
    quitting.current = true
    runtime.exitCode = code
    await runtime.shutdown()
    exit()
  }, [exit, runtime])

  const insert = useCallback((text: string): void => {
    setBuffer(value => value.slice(0, cursor) + text + value.slice(cursor))
    setCursor(value => value + text.length)
  }, [cursor])

  const submit = useCallback((): void => {
    const text = buffer.trim()
    if (text === '') return
    setPrompts(value => [...value, text])
    setPromptIndex(-1)
    setBuffer('')
    setCursor(0)
    if (text.startsWith('/')) {
      const [command, ...rest] = text.slice(1).split(/\s+/)
      switch (command) {
        case 'quit':
        case 'exit':
          void quit(0)
          return
        case 'help':
          store.appendNotice('commands: /help /quit /model /session · enter send · ctrl+j newline · esc interrupt', 'muted')
          return
        case 'model':
          store.appendNotice(`${store.provider}/${store.model}${store.reasoningEffort === undefined ? '' : ` (${store.reasoningEffort})`}`, 'muted')
          return
        case 'session':
          store.appendNotice(`session ${store.sessionId}`, 'muted')
          return
        default:
          store.appendNotice(`unknown command: /${command}${rest.length > 0 ? ' ' + rest.join(' ') : ''}`, 'error')
          return
      }
    }
    runtime.submit(text)
  }, [buffer, quit, runtime, store])

  useInput((input, key) => {
    if (store.exiting && !store.fatal) { void quit(0); return }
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
        // The first press interrupts; a quick second press still leaves.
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
    if (key.return) {
      if (key.meta || key.shift) { insert('\n'); return }
      submit()
      return
    }
    if (key.ctrl && input === 'j') { insert('\n'); return }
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
    if (key.tab) return
    if (input !== '' && !key.ctrl && !key.meta) insert(input)
  })

  const welcome = !store.ready && store.fatal === null
  const showPrompt = store.ready && store.question === null && store.fatal === null

  return (
    <Box flexDirection="column" paddingX={1}>
      <Box marginBottom={1}>
        <Text bold color="magenta">◆ DeepSeek Harness</Text>
        <Text dimColor>  {store.provider !== '' ? `${store.provider}/` : ''}{store.model}</Text>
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
          <Text>{store.liveText}</Text>
        </Box>
      ) : null}
      {store.tools.map(tool => (
        <Box key={tool.callId} marginTop={1}>
          <Spinner active />
          <Text bold> {tool.name}</Text>
          {tool.summary !== '' ? <Text dimColor> {tool.summary}</Text> : null}
        </Box>
      ))}
      {store.fatal !== null ? (
        <Box marginTop={1} flexDirection="column">
          <Text color="red" bold>✖ {store.fatal}</Text>
          <Text dimColor>press ctrl+c to exit</Text>
        </Box>
      ) : null}
      {store.approval !== null ? <ApprovalView store={store} /> : null}
      {store.question !== null ? (
        <QuestionView store={store} onAnswer={answer => {
          if (answer === 'cancelled') store.answerQuestions({ cancelled: true })
          else store.answerQuestions({ answers: answer })
        }} />
      ) : null}
      <StatusLine store={store} />
      {showPrompt ? <Composer store={store} buffer={buffer} cursor={cursor} /> : null}
      <Box>
        <Text dimColor>{hint !== '' ? hint : store.approval !== null ? 'approval pending' : 'enter send · ctrl+j newline · esc interrupt · ctrl+c twice to quit'}</Text>
      </Box>
    </Box>
  )
}