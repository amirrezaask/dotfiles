import assert from "node:assert/strict";
import { mkdtemp, realpath, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pathToFileURL } from "node:url";
import { test } from "node:test";
import { LspManager, serverKeyFor } from "./host/lsp.ts";

test("starts the TypeScript server, opens a document, and answers hover", { timeout: 30_000 }, async () => {
  const root = await mkdtemp(join(tmpdir(), "amirreza-lsp-"));
  const file = join(root, "a.ts");
  const text = "const greeting: string = \"hello\";\nconsole.log(greeting.toUpperCase());\n";
  await writeFile(file, text);
  const uri = pathToFileURL(file).href;
  const manager = new LspManager();
  const controller = new AbortController();
  const deadline = setTimeout(() => { controller.abort(); }, 20_000);
  try {
    const key = "typescript";
    await manager.send(key, root, {
      jsonrpc: "2.0",
      id: 1,
      method: "initialize",
      params: { capabilities: {} },
    });
    let answer = await manager.poll(key, root, 0, 0, controller.signal);
    const initialized = answer.messages.find((message) => message.id === 1) as
      | { result?: { capabilities?: Record<string, unknown> } }
      | undefined;
    assert.ok(initialized?.result?.capabilities, "initialize response carries capabilities");
    assert.ok(initialized.result.capabilities.completionProvider, "completion is advertised");
    await manager.send(key, root, { jsonrpc: "2.0", method: "initialized", params: {} });
    await manager.send(key, root, {
      jsonrpc: "2.0",
      method: "textDocument/didOpen",
      params: { textDocument: { uri, languageId: "typescript", version: 1, text } },
    });
    await manager.send(key, root, {
      jsonrpc: "2.0",
      id: 2,
      method: "textDocument/hover",
      params: { textDocument: { uri }, position: { line: 1, character: 13 } },
    });
    let cursor = answer.cursor;
    let generation = answer.generation;
    let hover: unknown;
    while (!controller.signal.aborted) {
      answer = await manager.poll(key, root, cursor, generation, controller.signal);
      cursor = answer.cursor;
      generation = answer.generation;
      const found = answer.messages.find((message) => message.id === 2);
      if (found !== undefined) {
        hover = found;
        break;
      }
    }
    assert.ok(hover, "hover response arrives");
    assert.match(JSON.stringify(hover), /greeting/);
  } finally {
    clearTimeout(deadline);
    manager.dispose();
  }
});

test("maps Monaco languages to the server that owns them", () => {
  assert.equal(serverKeyFor("typescript"), "typescript");
  assert.equal(serverKeyFor("javascript"), "typescript");
  assert.equal(serverKeyFor("css"), "css");
  assert.equal(serverKeyFor("scss"), "css");
  assert.equal(serverKeyFor("json"), "json");
  assert.equal(serverKeyFor("html"), "html");
  assert.equal(serverKeyFor("python"), undefined);
});

test("starts the CSS server and answers hover", { timeout: 30_000 }, async () => {
  const root = await realpath(await mkdtemp(join(tmpdir(), "amirreza-lsp-css-")));
  const file = join(root, "a.css");
  const text = "body { color: red; }\n";
  await writeFile(file, text);
  const uri = pathToFileURL(file).href;
  const manager = new LspManager();
  const controller = new AbortController();
  const deadline = setTimeout(() => { controller.abort(); }, 20_000);
  try {
    await manager.send("css", root, {
      jsonrpc: "2.0",
      id: 1,
      method: "initialize",
      params: { capabilities: { textDocument: { hover: { contentFormat: ["markdown", "plaintext"] } } } },
    });
    let answer = await manager.poll("css", root, 0, 0, controller.signal);
    const initialized = answer.messages.find((message) => message.id === 1) as
      | { result?: { capabilities?: Record<string, unknown> } }
      | undefined;
    assert.ok(initialized?.result?.capabilities?.hoverProvider, "the CSS server advertises hover");
    await manager.send("css", root, { jsonrpc: "2.0", method: "initialized", params: {} });
    await manager.send("css", root, {
      jsonrpc: "2.0",
      method: "textDocument/didOpen",
      params: { textDocument: { uri, languageId: "css", version: 1, text } },
    });
    await manager.send("css", root, {
      jsonrpc: "2.0",
      id: 2,
      method: "textDocument/hover",
      params: { textDocument: { uri }, position: { line: 0, character: 1 } },
    });
    let cursor = answer.cursor;
    let generation = answer.generation;
    let hover: unknown;
    while (!controller.signal.aborted) {
      answer = await manager.poll("css", root, cursor, generation, controller.signal);
      cursor = answer.cursor;
      generation = answer.generation;
      const found = answer.messages.find((message) => message.id === 2);
      if (found !== undefined) {
        hover = found;
        break;
      }
    }
    assert.ok(hover, "the CSS hover response arrives");
    assert.match(JSON.stringify(hover), /body/i);
  } finally {
    clearTimeout(deadline);
    manager.dispose();
  }
});


test("keeps a document away from a server that does not own its language", { timeout: 30_000 }, async () => {
  const root = await realpath(await mkdtemp(join(tmpdir(), "amirreza-lsp-filter-")));
  const file = join(root, "a.ts");
  await writeFile(file, "export const a = 1;\n");
  const uri = pathToFileURL(file).href;
  const manager = new LspManager();
  const controller = new AbortController();
  try {
    await manager.send("css", root, {
      jsonrpc: "2.0",
      id: 1,
      method: "initialize",
      params: { capabilities: {} },
    });
    let answer = await manager.poll("css", root, 0, 0, controller.signal);
    await manager.send("css", root, { jsonrpc: "2.0", method: "initialized", params: {} });
    await manager.send("css", root, {
      jsonrpc: "2.0",
      method: "textDocument/didOpen",
      params: { textDocument: { uri, languageId: "typescript", version: 1, text: "export const a = 1;\n" } },
    });
    await manager.send("css", root, {
      jsonrpc: "2.0",
      id: 2,
      method: "textDocument/diagnostic",
      params: { textDocument: { uri } },
    });
    let cursor = answer.cursor;
    let generation = answer.generation;
    let report: { result?: unknown } | undefined;
    while (report === undefined) {
      answer = await manager.poll("css", root, cursor, generation, controller.signal);
      cursor = answer.cursor;
      generation = answer.generation;
      report = answer.messages.find((message) => message.id === 2) as { result?: unknown } | undefined;
    }
    assert.deepEqual(report.result, { kind: "full", items: [] });
  } finally {
    manager.dispose();
  }
});
