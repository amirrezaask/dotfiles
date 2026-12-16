import React from 'react'
import { render } from 'ink'
import { ArgError, TUI_VERSION, helpText, parseArgs } from './args.ts'
import { App } from './app.tsx'
import { TuiRuntime } from './runtime.ts'
import { TuiStore } from './store.ts'

/** Stable Cordis plugin name. */
export const name = 'amirreza-dsh-tui'

/** Core services the terminal app cannot start without. */
export const inject = ['cmdlineArgs', 'agents', 'sessions', 'agentDefaultModel']

interface HostContext {
  get(name: string): any
  on(event: string, handler: (...args: any[]) => any): (() => void) | void
}

function fail(message: string, exitCode: number): void {
  process.stderr.write(`dsh-tui: ${message}\n`)
  process.exitCode = exitCode
}

/**
 * Mount the terminal UI over dsh-base. The app owns the terminal, the Agent,
 * and its event loop until the user leaves; the launcher owns process exit.
 */
export function apply(ctx: HostContext): void {
  const argv: string[] = ctx.get('cmdlineArgs')?.get() ?? []
  let options
  try {
    options = parseArgs(argv)
  } catch (error) {
    fail(error instanceof ArgError ? error.message : String(error), 2)
    if (error instanceof ArgError) process.stderr.write(`\n${helpText()}`)
    ctx.get('appExit')?.(2)
    return
  }
  if (options.help) {
    process.stdout.write(helpText())
    ctx.get('appExit')?.(0)
    return
  }
  if (options.version) {
    process.stdout.write(`${TUI_VERSION}\n`)
    ctx.get('appExit')?.(0)
    return
  }
  if (!process.stdin.isTTY || !process.stdout.isTTY) {
    fail('the terminal UI needs an interactive TTY', 1)
    ctx.get('appExit')?.(1)
    return
  }

  const store = new TuiStore()
  const runtime = new TuiRuntime(ctx, options, store)
  const app = render(<App store={store} runtime={runtime} />, {
    exitOnCtrlC: false,
    patchConsole: true,
  })

  void runtime.start().catch((error: unknown) => {
    store.fail(error instanceof Error ? error.message : String(error))
  })

  void app.waitUntilExit().then(async () => {
    await runtime.shutdown()
    store.dispose()
    ctx.get('appExit')?.(runtime.exitCode)
  }).catch((error: unknown) => {
    fail(error instanceof Error ? error.message : String(error), 1)
    ctx.get('appExit')?.(1)
  })
}