import { spawnSync } from 'node:child_process'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { build } from 'esbuild'

const outfile = join(tmpdir(), 'dsh-tui-long-session.mjs')

await build({
  entryPoints: ['test/visual/long-session.tsx'],
  bundle: true,
  platform: 'node',
  format: 'esm',
  target: 'node20',
  outfile,
  jsx: 'automatic',
  jsxImportSource: 'react',
  alias: { 'react-devtools-core': './src/devtools-stub.ts' },
  banner: {
    js: "import { createRequire as __createRequire } from 'node:module'; const require = __createRequire(import.meta.url);",
  },
  logLevel: 'warning',
})

const result = spawnSync(process.execPath, [outfile, process.argv[2] ?? 'history'], {
  stdio: 'inherit',
  env: { ...process.env, MOCK_HOLD: process.env.MOCK_HOLD ?? '9000' },
})
process.exit(result.status ?? 1)
