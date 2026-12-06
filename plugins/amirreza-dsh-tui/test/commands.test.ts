import assert from 'node:assert/strict'
import test from 'node:test'
import { mergeCommands, parseSlash, rankCommands, TUI_COMMANDS, type CommandItem } from '../src/commands.ts'

test('parses slash names and keeps the raw input', () => {
  assert.deepEqual(parseSlash('/model gpt-6'), { name: 'model', raw: 'gpt-6' })
  assert.deepEqual(parseSlash('/new'), { name: 'new', raw: '' })
  assert.equal(parseSlash('/Model'), undefined)
  assert.equal(parseSlash('model'), undefined)
})

test('local commands shadow the DSH registry by name', () => {
  const dsh: CommandItem[] = [
    { name: 'model', description: 'registry copy', source: 'dsh' },
    { name: 'compact', description: 'Compact history', source: 'dsh' },
  ]
  const merged = mergeCommands(TUI_COMMANDS, dsh)
  assert.equal(merged.filter(command => command.name === 'model').length, 1)
  assert.equal(merged.find(command => command.name === 'model')?.source, 'tui')
  assert.ok(merged.some(command => command.name === 'compact'))
})

test('ranks exact command prefixes first', () => {
  const ranked = rankCommands(TUI_COMMANDS, 'mo')
  assert.equal(ranked[0]?.name, 'model')
  assert.ok(ranked.length > 1)
  assert.equal(rankCommands(TUI_COMMANDS, 'zzzz').length, 0)
})
