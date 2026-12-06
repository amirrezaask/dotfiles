export interface CommandItem {
  name: string
  description: string
  input?: string
  source: 'tui' | 'dsh'
}

/** Commands the terminal app owns; everything else is delegated to the DSH registry. */
export const TUI_COMMANDS: readonly CommandItem[] = [
  { name: 'help', description: 'Show available commands', source: 'tui' },
  { name: 'model', description: 'Select the model and reasoning effort', input: '[query]', source: 'tui' },
  { name: 'new', description: 'Start a new session with a fresh context', source: 'tui' },
  { name: 'clear', description: 'Clear the conversation and start a fresh context', source: 'tui' },
  { name: 'resume', description: 'Resume a previous session', input: '[query]', source: 'tui' },
  { name: 'permissions', description: 'Choose the permission preset', source: 'tui' },
  { name: 'status', description: 'Show the session, model, and working directory', source: 'tui' },
  { name: 'cost', description: 'Show token usage for this session', source: 'tui' },
  { name: 'context', description: 'Show context usage and the model window', source: 'tui' },
  { name: 'init', description: 'Analyze the repository and write AGENTS.md', source: 'tui' },
  { name: 'export', description: 'Write the session transcript to Markdown', source: 'tui' },
  { name: 'quit', description: 'Exit the terminal app', source: 'tui' },
  { name: 'exit', description: 'Exit the terminal app', source: 'tui' },
]

export interface SlashCommand {
  name: string
  raw: string
}

/** Parse the slash syntax the DSH command registry also accepts. */
export function parseSlash(line: string): SlashCommand | undefined {
  const match = /^\/([a-z][a-z0-9_-]*)(?:\s([\s\S]*))?$/.exec(line)
  if (match === null) return undefined
  return { name: match[1]!, raw: match[2] ?? '' }
}

/** Local commands first, then the DSH registry, with one row per name. */
export function mergeCommands(local: readonly CommandItem[], dsh: readonly CommandItem[]): CommandItem[] {
  const seen = new Set(local.map(command => command.name))
  return [...local, ...dsh.filter(command => !seen.has(command.name))]
}

/** Filter the command menu for the typed token after the slash. */
export function rankCommands(commands: readonly CommandItem[], token: string): CommandItem[] {
  const needle = token.trim().toLowerCase()
  if (needle === '') return [...commands]
  return commands
    .map((command, index) => {
      const name = command.name
      if (name.startsWith(needle)) return { command, score: 0, index }
      if (name.includes(needle)) return { command, score: 1, index }
      let position = 0
      for (const character of needle) {
        const found = name.indexOf(character, position)
        if (found < 0) return undefined
        position = found + 1
      }
      return { command, score: 2, index }
    })
    .filter((entry): entry is { command: CommandItem; score: number; index: number } => entry !== undefined)
    .sort((left, right) => left.score - right.score || left.index - right.index)
    .map(entry => entry.command)
}