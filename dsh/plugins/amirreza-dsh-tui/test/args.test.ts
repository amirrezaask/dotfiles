import assert from 'node:assert/strict'
import test from 'node:test'
import { ArgError, helpText, parseArgs } from '../src/args.ts'

test('parses the terminal app flags', () => {
  assert.deepEqual(parseArgs(['--resume', 'session-1', '--model=deepseek-v4', '--permission-mode', 'read-only']), {
    resume: 'session-1',
    model: 'deepseek-v4',
    permissionMode: 'read-only',
    help: false,
    version: false,
  })
})

test('supports short flags, inline values and help', () => {
  assert.deepEqual(parseArgs(['-r', 'abc', '-m', 'm', '-h']), {
    resume: 'abc',
    model: 'm',
    help: true,
    version: false,
  })
  assert.match(helpText(), /--resume/)
})

test('rejects missing values and unknown options', () => {
  assert.throws(() => parseArgs(['--resume']), ArgError)
  assert.throws(() => parseArgs(['--resume', '--model', 'x']), ArgError)
  assert.throws(() => parseArgs(['--resume', '   ']), ArgError)
  assert.throws(() => parseArgs(['--nope']), ArgError)
})
