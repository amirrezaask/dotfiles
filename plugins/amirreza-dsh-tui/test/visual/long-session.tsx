import React from 'react'
import { render } from 'ink'
import { App } from '../../src/app.tsx'
import { TuiStore } from '../../src/store.ts'
import type { TuiRuntime } from '../../src/runtime.ts'
import { TUI_COMMANDS } from '../../src/commands.ts'

const scenario = process.argv[2] ?? 'history'
const store = new TuiStore()

function longMarkdown(index: number, lines: number): string {
  const parts: string[] = ['## Response ' + index, '', 'This is a long assistant response with **bold**, `inline code`, and Unicode: 🚀 日本語 ✓.', '']
  for (let line = 0; line < lines; line += 1) {
    if (line % 17 === 0) parts.push('### Section ' + line, '')
    if (line % 23 === 0) {
      parts.push('```ts', 'const value' + line + ' = { alpha: 1, beta: "two" }', 'console.log(value' + line + ')', '```', '')
    } else if (line % 11 === 0) {
      parts.push('- bullet ' + line + ' with a fairly long line of text that should wrap in a narrow terminal')
    } else {
      parts.push('Paragraph ' + line + ': lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua.')
    }
  }
  return parts.join('\n')
}

const longOutput = Array.from({ length: 120 }, (_, index) => 'line ' + index + ' of tool output ' + 'x'.repeat(40)).join('\n')

const historyCount = Number(process.env.MOCK_HISTORY ?? (scenario === 'short' || scenario === 'input' ? 4 : 60))
store.setStarting('session-mock-long', 'mock-provider', 'mock-model-with-a-long-name')
store.batch(() => {
  for (let index = 0; index < historyCount; index += 1) {
    store.appendUser('User message ' + index + ': please inspect the repository and explain what is happening in this module.')
    store.append({ kind: 'assistant', text: longMarkdown(index, Number(process.env.MOCK_LINES ?? (index % 3 === 0 ? 28 : 6))) })
    if (index % 2 === 0) {
      store.append({
        kind: 'tool', callId: 'tool-' + index, name: 'bash', summary: 'npm test -- --runInBand ' + index,
        status: index % 7 === 0 ? 'error' : 'ok', output: longOutput, durationMs: 1200 + index,
      })
    }
  }
})
store.setReady('/Users/example/very/long/project/path/with/many/segments/for-layout')
if (scenario === 'stream') {
  store.appendUser('Stream a very long answer now.')
}
if (scenario === 'tools') {
  store.appendText(Array.from({ length: 40 }, (_, index) => 'live line ' + index + ' ' + 'z'.repeat(100)).join('\n'))
  for (let index = 0; index < 40; index += 1) store.startTool('live-' + index, 'bash', 'command number ' + index)
}

const runtime = {
  exitCode: 0,
  commandList: () => [...TUI_COMMANDS],
  submit: () => {},
  cancel: () => {},
  shutdown: async () => {},
  currentSelection: () => ({ provider: 'mock-provider', model: 'mock-model-with-a-long-name' }),
  selectModel: async () => {},
  listModels: async () => ({ models: [], failures: [] }),
  listSessions: async () => [],
  resumeSession: async () => {},
  newSession: async () => 'session-mock-long',
  listPermissions: () => ({ current: 'workspace-write', options: [{ name: 'workspace-write', description: 'write inside the workspace' }] }),
  setPermission: () => {},
  runDshCommand: async () => ({ kind: 'success', text: 'ok' }),
  exportTranscript: async () => '/tmp/mock.md',
} as unknown as TuiRuntime

const app = render(<App store={store} runtime={runtime} />, { exitOnCtrlC: false })

if (scenario === 'stream') {
  const line = 'streaming line with some text and a unicode marker 🚀 — the quick brown fox jumps over the lazy dog.\n'
  let index = 0
  const total = 2400
  const timer = setInterval(() => {
    for (let batch = 0; batch < 6 && index < total; batch += 1) {
      store.appendText(line + 'line ' + index + '\n' + line)
      index += 1
    }
    if (index >= total) {
      clearInterval(timer)
      store.commitAssistant('Final long response.\n\n' + line.repeat(400))
    }
  }, 16)
  setTimeout(() => { clearInterval(timer) }, 6000)
}

setTimeout(() => {
  app.unmount()
  setTimeout(() => process.exit(0), 120)
}, Number(process.env.MOCK_HOLD ?? (scenario === 'stream' || scenario === 'input' || scenario === 'tools' ? 9000 : 2500)))