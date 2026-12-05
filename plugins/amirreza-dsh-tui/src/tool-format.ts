const MAX_SUMMARY = 96

function clip(text: string, max = MAX_SUMMARY): string {
  const flat = text.replace(/\s+/g, ' ').trim()
  return flat.length <= max ? flat : `${flat.slice(0, max - 1)}…`
}

function firstString(value: unknown): string | undefined {
  if (typeof value === 'string') return value
  if (Array.isArray(value)) {
    for (const item of value) {
      const found = firstString(item)
      if (found !== undefined) return found
    }
    return undefined
  }
  if (value !== null && typeof value === 'object') {
    for (const item of Object.values(value)) {
      const found = firstString(item)
      if (found !== undefined) return found
    }
  }
  return undefined
}

/** One line that lets the reader recognize a tool call without opening it. */
export function summarizeTool(name: string, rawArguments: string): string {
  let parsed: Record<string, unknown> | undefined
  try {
    const value = JSON.parse(rawArguments)
    if (value !== null && typeof value === 'object' && !Array.isArray(value)) parsed = value as Record<string, unknown>
  } catch {
    return clip(rawArguments)
  }
  if (parsed === undefined) return clip(rawArguments)
  const lower = name.toLowerCase()
  const pick = (...keys: string[]): unknown => {
    for (const key of keys) if (parsed![key] !== undefined) return parsed![key]
    return undefined
  }
  if (lower.includes('bash') || lower.includes('shell') || lower.includes('exec')) {
    return clip(String(pick('command', 'cmd', 'script', 'code') ?? firstString(parsed) ?? ''))
  }
  if (lower.includes('read') || lower.includes('write') || lower.includes('edit') || lower.includes('notebook')) {
    const path = pick('path', 'file_path', 'file', 'filename')
    if (path !== undefined) {
      const suffix = lower.includes('write') ? 'write' : lower.includes('edit') ? 'edit' : 'read'
      return clip(`${suffix} ${String(path)}`)
    }
  }
  if (lower.includes('grep') || lower.includes('search')) {
    const pattern = pick('pattern', 'query', 'regex')
    const path = pick('path', 'directory', 'dir')
    return clip([pattern, path !== undefined ? `in ${String(path)}` : undefined].filter(Boolean).join(' '))
  }
  if (lower.includes('glob') || lower.includes('find')) {
    return clip(String(pick('pattern', 'glob') ?? ''))
  }
  if (lower.includes('todowrite') || lower.includes('todo')) {
    const todos = pick('todos')
    if (Array.isArray(todos)) return clip(`${todos.length} item${todos.length === 1 ? '' : 's'}`)
  }
  if (lower.includes('task') || lower.includes('agent')) {
    return clip(String(pick('description', 'prompt', 'task') ?? ''))
  }
  return clip(firstString(parsed) ?? '')
}

export function textOfContent(content: unknown): string {
  if (!Array.isArray(content)) return typeof content === 'string' ? content : ''
  const parts: string[] = []
  for (const block of content) {
    if (block !== null && typeof block === 'object' && (block as { type?: unknown }).type === 'text') {
      const text = (block as { text?: unknown }).text
      if (typeof text === 'string') parts.push(text)
    }
  }
  return parts.join('\n')
}

/** Compact preview of a tool result, preserving the beginning of long output. */
export function previewOutput(text: string, maxLines = 6, maxChars = 1600): string {
  const trimmed = text.replace(/\s+$/, '')
  if (trimmed === '') return ''
  const lines = trimmed.split('\n')
  const shown = lines.slice(0, maxLines)
  let preview = shown.join('\n')
  if (preview.length > maxChars) preview = `${preview.slice(0, maxChars - 1)}…`
  const hidden = lines.length - shown.length
  return hidden > 0 ? `${preview}\n… ${hidden} more line${hidden === 1 ? '' : 's'}` : preview
}

export function formatDuration(ms: number): string {
  if (!Number.isFinite(ms) || ms < 0) return ''
  if (ms < 1000) return `${Math.round(ms)}ms`
  if (ms < 60_000) return `${(ms / 1000).toFixed(1)}s`
  const minutes = Math.floor(ms / 60_000)
  const seconds = Math.round((ms % 60_000) / 1000)
  return `${minutes}m ${seconds}s`
}

export function formatTokens(count: number): string {
  if (count < 1000) return String(count)
  if (count < 1_000_000) return `${(count / 1000).toFixed(count < 10_000 ? 1 : 0)}k`
  return `${(count / 1_000_000).toFixed(1)}m`
}
