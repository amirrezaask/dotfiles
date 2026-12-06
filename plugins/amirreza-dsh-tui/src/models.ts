export interface ReasoningEffort {
  id: string
  name: string
  description?: string
}

export interface ModelChoice {
  provider: string
  providerName: string
  model: string
  name: string
  description?: string
  contextWindow?: number
  reasoning?: {
    efforts: ReasoningEffort[]
    defaultEffort?: string
  }
}

export interface ModelCatalog {
  models: ModelChoice[]
  failures: string[]
}

interface LlmProviderInfo {
  id: string
  name?: string
}

interface LlmModelInfo {
  id: string
  name?: string
  description?: string
}

const PROVIDER_PRIORITY: Record<string, number> = {
  'deepseek-account': 0,
  'deepseek-official': 1,
}

function providerRank(id: string): number {
  return PROVIDER_PRIORITY[id] ?? 2
}

/**
 * Read the live LLM registry into the flat, provider-tagged list a terminal
 * picker can search. A provider or model that cannot resolve is reported in
 * `failures` instead of hiding every other route.
 */
export async function loadModelCatalog(llm: {
  listProviders(): readonly LlmProviderInfo[]
  listModels(provider: string): Promise<readonly LlmModelInfo[]>
  resolveModelInfo(provider: string, model: string): Promise<{
    context?: { contextWindow?: number }
    reasoning?: { efforts: readonly ReasoningEffort[]; defaultEffort?: string }
  }>
}): Promise<ModelCatalog> {
  const failures: string[] = []
  const providers = [...llm.listProviders()].sort((left, right) =>
    providerRank(left.id) - providerRank(right.id))
  const groups = await Promise.all(providers.map(async (provider) => {
    let models: readonly LlmModelInfo[]
    try {
      models = await llm.listModels(provider.id)
    } catch (error) {
      failures.push(`${provider.name ?? provider.id}: ${messageOf(error)}`)
      return []
    }
    const entries = await Promise.all(models.map(async (model): Promise<ModelChoice | undefined> => {
      try {
        const info = await llm.resolveModelInfo(provider.id, model.id)
        const reasoning = info.reasoning === undefined
          ? undefined
          : {
            efforts: info.reasoning.efforts.map(effort => ({
              id: String(effort.id),
              name: effort.name,
              ...effort.description === undefined ? {} : { description: effort.description },
            })),
            ...info.reasoning.defaultEffort === undefined
              ? {}
              : { defaultEffort: String(info.reasoning.defaultEffort) },
          }
        return {
          provider: provider.id,
          providerName: provider.name ?? provider.id,
          model: model.id,
          name: model.name ?? model.id,
          ...model.description === undefined ? {} : { description: model.description },
          ...info.context?.contextWindow === undefined ? {} : { contextWindow: info.context.contextWindow },
          ...reasoning === undefined ? {} : { reasoning },
        }
      } catch (error) {
        failures.push(`${provider.id}/${model.id}: ${messageOf(error)}`)
        return undefined
      }
    }))
    return entries.filter((entry): entry is ModelChoice => entry !== undefined)
  }))
  return { models: groups.flat(), failures }
}

/** Case-insensitive non-consecutive match with prefix and substring bonuses. */
export function fuzzyScore(query: string, text: string): number | undefined {
  const needle = query.trim().toLowerCase()
  if (needle === '') return 0
  const haystack = text.toLowerCase()
  if (haystack.startsWith(needle)) return 0
  const substring = haystack.indexOf(needle)
  if (substring >= 0) return 1 + substring / Math.max(1, haystack.length)
  let position = 0
  for (const character of needle) {
    const found = haystack.indexOf(character, position)
    if (found < 0) return undefined
    position = found + 1
  }
  return 2
}

/** Filter and rank models for the /model search field. */
export function filterModels(models: readonly ModelChoice[], query: string): ModelChoice[] {
  const needle = query.trim()
  if (needle === '') return [...models]
  return models
    .map((model, index) => {
      const label = `${model.name} ${model.model} ${model.providerName} ${model.provider}`
      const score = fuzzyScore(needle, label)
      return score === undefined ? undefined : { model, score, index }
    })
    .filter((entry): entry is { model: ModelChoice; score: number; index: number } => entry !== undefined)
    .sort((left, right) => left.score - right.score || left.index - right.index)
    .map(entry => entry.model)
}

function messageOf(error: unknown): string {
  return error instanceof Error ? error.message : String(error)
}
