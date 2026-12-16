import assert from 'node:assert/strict'
import test from 'node:test'
import { filterModels, fuzzyScore, loadModelCatalog, type ModelChoice } from '../src/models.ts'

const models: ModelChoice[] = [
  { provider: 'b', providerName: 'Beta', model: 'beta-1', name: 'Beta One' },
  { provider: 'a', providerName: 'Alpha', model: 'alpha-1', name: 'Alpha One' },
  { provider: 'a', providerName: 'Alpha', model: 'codex', name: 'GPT Sol' },
]

test('fuzzy search rewards prefixes and tolerates gaps', () => {
  assert.equal(fuzzyScore('alpha', 'Alpha One'), 0)
  assert.ok(fuzzyScore('ao', 'Alpha One') !== undefined)
  assert.equal(fuzzyScore('zzz', 'Alpha One'), undefined)
  assert.deepEqual(filterModels(models, '').length, 3)
  assert.equal(filterModels(models, 'alpha')[0]?.name, 'Alpha One')
  assert.equal(filterModels(models, 'gpt')[0]?.model, 'codex')
})

test('loads provider groups, reasoning, context, and failures', async () => {
  const llm = {
    listProviders: () => [{ id: 'p', name: 'Provider' }, { id: 'broken', name: 'Broken' }],
    listModels: async (provider: string) => {
      if (provider === 'broken') throw new Error('offline')
      return [{ id: 'm', name: 'Model' }]
    },
    resolveModelInfo: async () => ({
      context: { contextWindow: 128000 },
      reasoning: { efforts: [{ id: 'high', name: 'High' }], defaultEffort: 'high' },
    }),
  }
  const catalog = await loadModelCatalog(llm)
  assert.equal(catalog.models.length, 1)
  assert.equal(catalog.models[0]?.contextWindow, 128000)
  assert.equal(catalog.models[0]?.reasoning?.defaultEffort, 'high')
  assert.equal(catalog.failures.length, 1)
  assert.match(catalog.failures[0]!, /offline/)
})
