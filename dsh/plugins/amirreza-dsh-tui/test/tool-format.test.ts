import assert from 'node:assert/strict'
import test from 'node:test'
import { formatDuration, formatTokens, previewOutput, summarizeTool, textOfContent } from '../src/tool-format.ts'

test('summarizes the common tool shapes', () => {
  assert.equal(summarizeTool('bash', '{"command":"npm test"}'), 'npm test')
  assert.equal(summarizeTool('read', '{"path":"src/index.ts"}'), 'read src/index.ts')
  assert.equal(summarizeTool('write', '{"file_path":"a.ts"}'), 'write a.ts')
  assert.equal(summarizeTool('grep', '{"pattern":"TODO","path":"src"}'), 'TODO in src')
  assert.equal(summarizeTool('bash', 'not json'), 'not json')
})

test('previews only the leading lines of a result', () => {
  const output = Array.from({ length: 12 }, (_, index) => `line ${index}`).join('\n')
  const preview = previewOutput(output, 3)
  assert.match(preview, /^line 0\nline 1\nline 2/)
  assert.match(preview, /9 more lines/)
  assert.equal(previewOutput('', 3), '')
})

test('joins text content blocks only', () => {
  assert.equal(textOfContent([{ type: 'text', text: 'a' }, { type: 'image', data: 'x' }, { type: 'text', text: 'b' }]), 'a\nb')
  assert.equal(textOfContent('plain'), 'plain')
})

test('formats durations and token counts', () => {
  assert.equal(formatDuration(420), '420ms')
  assert.equal(formatDuration(1500), '1.5s')
  assert.equal(formatDuration(62_000), '1m 2s')
  assert.equal(formatTokens(999), '999')
  assert.equal(formatTokens(12_300), '12k')
  assert.equal(formatTokens(1_500_000), '1.5m')
})
