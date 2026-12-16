import { build } from 'esbuild'

await build({
  entryPoints: ['src/index.tsx'],
  bundle: true,
  platform: 'node',
  format: 'esm',
  target: 'node20',
  outfile: 'lib/index.js',
  jsx: 'automatic',
  jsxImportSource: 'react',
  alias: { 'react-devtools-core': './src/devtools-stub.ts' },
  minify: false,
  sourcemap: false,
  banner: {
    js: "import { createRequire as __createRequire } from 'node:module'; const require = __createRequire(import.meta.url);",
  },
  logLevel: 'info',
})