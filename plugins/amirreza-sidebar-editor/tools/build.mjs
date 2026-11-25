/** Build the browser bundle (with Monaco's CSS and worker inlined) and the Host entry. */
import { build } from "esbuild";
import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

const root = join(import.meta.dirname, "..");
const dist = join(root, "dist");
await mkdir(dist, { recursive: true });

const assets = {
  ".ttf": "dataurl",
  ".woff": "dataurl",
  ".woff2": "dataurl",
  ".eot": "dataurl",
  ".png": "dataurl",
  ".svg": "dataurl",
  ".gif": "dataurl",
  ".jpg": "dataurl",
};

const common = {
  absWorkingDir: root,
  bundle: true,
  write: false,
  platform: "browser",
  target: "es2022",
  loader: assets,
  logLevel: "warning",
};

// Monaco's stylesheet is collected once, with fonts inlined, so the editor needs
// no extra route or asset directory.
const monacoBasicOnly = {
  name: "monaco-basic-only",
  setup(build) {
    // The editor's demo language services would register TypeScript, JSON, CSS,
    // and HTML workers. The sidebar uses its own language server instead; the
    // basic language definitions still color every file.
    build.onResolve({ filter: /\/languages\/features\/(typescript|json|css|html)\/register\.js$/ }, (args) => ({
      path: args.path,
      namespace: "monaco-basic-only",
    }));
    build.onLoad({ filter: /.*/, namespace: "monaco-basic-only" }, () => ({
      contents: "export default {};",
      loader: "js",
    }));
  },
};

const css = await build({
  ...common,
  entryPoints: ["src/client/css-entry.ts"],
  outdir: dist,
  plugins: [monacoBasicOnly],
});
const cssText = css.outputFiles
  .filter((file) => file.path.endsWith(".css"))
  .map((file) => file.text)
  .join("\n");
if (cssText === "") throw new Error("Monaco produced no stylesheet");

// The editor worker runs from a Blob URL, so it needs no sibling file.
const worker = await build({
  ...common,
  entryPoints: ["monaco-editor/editor/editor.worker.js"],
  format: "iife",
  minify: true,
  legalComments: "eof",
  outfile: join(dist, "editor.worker.js"),
});
const workerFile = worker.outputFiles.find((file) => file.path.endsWith(".js"));
if (workerFile === undefined) throw new Error("Monaco produced no editor worker");
const workerSource = workerFile.text;

const virtual = {
  name: "amirreza-sidebar-editor-virtual",
  setup(build) {
    build.onResolve({ filter: /^virtual:(editor-worker|editor-css)$/ }, (args) => ({
      path: args.path,
      namespace: "amirreza-sidebar-editor-virtual",
    }));
    build.onLoad({ filter: /.*/, namespace: "amirreza-sidebar-editor-virtual" }, (args) => ({
      contents: "export default " + JSON.stringify(args.path === "virtual:editor-worker" ? workerSource : cssText) + ";",
      loader: "js",
    }));
  },
};

const client = await build({
  ...common,
  entryPoints: ["src/client.tsx"],
  format: "iife",
  minify: true,
  legalComments: "eof",
  jsx: "transform",
  outfile: join(dist, "client.js"),
  plugins: [monacoBasicOnly, virtual],
});
const clientFile = client.outputFiles.find((file) => file.path.endsWith(".js"));
if (clientFile === undefined) throw new Error("The client bundle produced no script");
await writeFile(join(dist, "client.js"), clientFile.text);

await build({
  absWorkingDir: root,
  entryPoints: ["src/index.ts"],
  bundle: true,
  format: "esm",
  platform: "node",
  target: "node22",
  outfile: join(dist, "index.js"),
  logLevel: "warning",
});

console.log("built dist/client.js (" + String(Math.round(clientFile.text.length / 1024)) + " KiB) and dist/index.js");