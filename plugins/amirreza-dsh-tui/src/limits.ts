/** Keep the live streaming tail within the terminal so Ink never clears every frame. */
export function tailLines(text: string, maxLines: number, columns: number): string {
  const lines = text.split('\n')
  const shown = lines.slice(-maxLines).map(line => {
    // Root and live-box padding consume columns before Text wraps.
    const width = Math.max(1, columns - 6)
    return line.length <= width ? line : line.slice(0, Math.max(1, width - 1)) + '…'
  })
  return (lines.length > maxLines ? '…\n' : '') + shown.join('\n')
}

export interface ComposerPreview {
  /** Start offset of the shown window in the full buffer. */
  start: number
  /** Text before the caret, with newlines collapsed for the single-line view. */
  before: string
  /** One character under the caret. */
  after: string
  /** A short look-ahead after the caret. */
  rest: string
}

/** Collapse a pasted or very long prompt to one visual line around the caret. */
export function compactComposer(buffer: string, cursor: number, columns: number): ComposerPreview {
  const budget = Math.max(16, columns - 8)
  const start = Math.max(0, cursor - (budget - 8))
  const before = buffer.slice(start, cursor).replace(/\n/g, '⏎')
  const after = buffer.slice(cursor, cursor + 1).replace(/\n/g, '⏎')
  const room = Math.max(0, budget - (start > 0 ? 1 : 0) - before.length - 1)
  const rest = buffer.slice(cursor + 1, cursor + 1 + room).replace(/\n/g, '⏎')
  return { start, before, after, rest }
}