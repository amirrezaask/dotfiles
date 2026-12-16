import assert from 'node:assert/strict'
import { mkdtempSync, readFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import test from 'node:test'
import { exportSessionTranscript } from '../src/export.ts'

test('writes a readable Markdown transcript', async () => {
  const dir = mkdtempSync(join(tmpdir(), 'dsh-tui-export-'))
  const events = [
    { type: 'user/message', data: { content: [{ type: 'text', text: 'hello' }], source: { kind: 'user' } } },
    { type: 'assistant/message', data: { message: { content: [{ type: 'text', text: 'world' }] } } },
  ]
  const session = {
    seq: events.length,
    header: { id: 'session-1' },
    eventAt: (index: number) => events[index],
  }
  const target = await exportSessionTranscript(session, 'Title', 'session-1', dir)
  const text = readFileSync(target, 'utf8')
  assert.match(text, /^# Title/)
  assert.match(text, /## User\n\nhello/)
  assert.match(text, /## Assistant\n\nworld/)
})
