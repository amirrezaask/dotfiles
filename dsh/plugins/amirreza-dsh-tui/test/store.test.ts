import assert from 'node:assert/strict'
import test from 'node:test'
import { TuiStore } from '../src/store.ts'

test('commits streamed assistant text once', () => {
  const store = new TuiStore()
  store.appendText('hello ')
  store.appendText('world')
  assert.equal(store.liveText, 'hello world')
  store.commitAssistant('hello world')
  assert.equal(store.liveText, '')
  assert.equal(store.history.at(-1)?.kind, 'assistant')
})

test('flushes a batch of history appends in one notification', () => {
  const store = new TuiStore()
  let notifications = 0
  store.subscribe(() => { notifications += 1 })
  store.batch(() => {
    store.appendUser('one')
    store.appendUser('two')
    store.append({ kind: 'notice', text: 'three', tone: 'muted' })
  })
  assert.equal(store.history.length, 3)
  assert.equal(notifications, 1)
})

test('queues approvals in arrival order and fails closed on shutdown', async () => {
  const store = new TuiStore()
  const first = store.askApproval({ toolName: 'bash', reason: 'write outside workspace' })
  const second = store.askApproval({ toolName: 'write' })
  assert.equal(store.approval?.toolName, 'bash')
  store.answerApproval('allowed-once')
  assert.equal(await first, 'allowed-once')
  assert.equal(store.approval?.toolName, 'write')
  store.beginShutdown()
  assert.equal(await second, 'cancelled')
  assert.equal(store.approval, null)
})

test('records tool results against the live call', () => {
  const store = new TuiStore()
  store.startTool('call-1', 'bash', 'npm test')
  store.finishTool('call-1', [{ type: 'text', text: 'ok' }], false)
  const block = store.history.at(-1)
  assert.equal(block?.kind, 'tool')
  if (block?.kind === 'tool') {
    assert.equal(block.name, 'bash')
    assert.equal(block.output, 'ok')
    assert.equal(block.status, 'ok')
  }
  assert.equal(store.tools.length, 0)
})
