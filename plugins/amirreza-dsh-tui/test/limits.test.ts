import assert from 'node:assert/strict'
import test from 'node:test'
import { compactComposer, tailLines } from '../src/limits.ts'

test('the live tail is bounded by lines and columns', () => {
  const text = Array.from({ length: 100 }, (_, index) => 'line ' + index + ' ' + 'x'.repeat(200)).join('\n')
  const tail = tailLines(text, 8, 40)
  const lines = tail.split('\n')
  assert.ok(lines.length <= 9)
  for (const line of lines) assert.ok(line.length <= 34, line.length + ' > ' + 34)
  assert.match(tail, /line 99/)
})

test('the compact composer keeps the caret window in one line', () => {
  const newline = compactComposer('a\nb', 1, 80)
  assert.equal(newline.after, '⏎')
  const buffer = ('A'.repeat(100) + '\n').repeat(50)
  const preview = compactComposer(buffer, buffer.length, 80)
  const width = preview.before.length + preview.after.length + preview.rest.length + (preview.start > 0 ? 1 : 0)
  assert.ok(width <= 72, String(width))
  assert.equal(preview.after, '')
  assert.ok(preview.start > 0)
})