export const TUI_VERSION = '0.1.0'

export interface TuiOptions {
  resume?: string
  model?: string
  permissionMode?: string
  help: boolean
  version: boolean
}

export class ArgError extends Error {}

function takeValue(argv: readonly string[], index: number, flag: string): string {
  const value = argv[index]
  if (value === undefined || value === '' || value.startsWith('-')) {
    throw new ArgError(`${flag} needs a value`)
  }
  return value
}

/**
 * Parse the arguments the launcher forwards to this app. The launcher consumes
 * its own flags first, so argv here contains only TUI options.
 */
export function parseArgs(argv: readonly string[]): TuiOptions {
  const options: TuiOptions = { help: false, version: false }
  for (let index = 0; index < argv.length; index += 1) {
    const arg = argv[index]!
    if (arg === '--') continue
    if (arg === '--help' || arg === '-h') { options.help = true; continue }
    if (arg === '--version' || arg === '-V') { options.version = true; continue }
    const [flag, inline] = arg.includes('=') ? [arg.slice(0, arg.indexOf('=')), arg.slice(arg.indexOf('=') + 1)] : [arg, undefined]
    if (flag === '--resume' || flag === '-r') {
      const value = inline ?? takeValue(argv, ++index, '--resume')
      if (value.trim() === '') throw new ArgError('--resume needs a non-empty session id')
      options.resume = value
      continue
    }
    if (flag === '--model' || flag === '-m') {
      const value = inline ?? takeValue(argv, ++index, '--model')
      if (value.trim() === '') throw new ArgError('--model needs a non-empty model id')
      options.model = value
      continue
    }
    if (flag === '--permission-mode') {
      const value = inline ?? takeValue(argv, ++index, '--permission-mode')
      if (value.trim() === '') throw new ArgError('--permission-mode needs a non-empty preset name')
      options.permissionMode = value.trim()
      continue
    }
    throw new ArgError(`unknown option: ${arg}`)
  }
  return options
}

export function helpText(): string {
  return `Usage: dsh --profile tui [options]

A fast, native terminal UI for DeepSeek Harness.

Options:
  -r, --resume <session-id>      resume a persisted Session
  -m, --model <model>            select the model for a new or resumed Session
      --permission-mode <preset> select a configured permission preset
  -h, --help                     show this help
  -V, --version                  print the TUI version

Keys:
  enter       send (queues a follow-up while the agent is running)
  ctrl+j      insert a newline
  esc         interrupt the current turn / clear the composer
  ctrl+c      interrupt, then twice to quit
  ctrl+d      quit when idle
  up / down   prompt history

Examples:
  dsh --profile tui
  dsh --profile tui --resume session-…
`
}
