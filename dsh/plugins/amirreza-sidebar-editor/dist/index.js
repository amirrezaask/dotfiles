// src/host/workspace.ts
import { execFile } from "node:child_process";
import { lstat, readFile, realpath, stat, writeFile } from "node:fs/promises";
import { basename, dirname, isAbsolute, join, relative, resolve } from "node:path";
import { promisify } from "node:util";
var run = promisify(execFile);
var MAX_FILE_BYTES = 8 * 1024 * 1024;
var EditorError = class extends Error {
  code;
  status;
  constructor(code, message, status = 400) {
    super(message);
    this.name = "EditorError";
    this.code = code;
    this.status = status;
  }
};
async function sessionRoot(ctx, sessionId) {
  const session = ctx.sessions.get(sessionId);
  const cwd = session?.header.cwd;
  if (cwd === void 0 || cwd === "") {
    throw new EditorError("session/not-found", `Session "${sessionId}" has no working directory.`, 404);
  }
  try {
    return await realpath(cwd);
  } catch {
    throw new EditorError("workspace/not-found", `The working directory does not exist: ${cwd}`, 404);
  }
}
function isInside(root, candidate) {
  const rel = relative(root, candidate);
  return rel === "" || !rel.startsWith("..") && !isAbsolute(rel);
}
async function resolveTarget(root, requested) {
  if (typeof requested !== "string" || requested === "") {
    throw new EditorError("file/path-required", "A file path is required.");
  }
  const absolute = isAbsolute(requested) ? resolve(requested) : resolve(root, requested);
  const canonicalRoot2 = await realpath(root).catch(() => root);
  let canonical;
  try {
    canonical = await realpath(absolute);
  } catch {
    try {
      canonical = join(await realpath(dirname(absolute)), basename(absolute));
    } catch {
      throw new EditorError("file/not-found", `No such file or directory: ${requested}`, 404);
    }
  }
  if (!isInside(canonicalRoot2, canonical)) {
    throw new EditorError("file/outside-workspace", `The path is outside this thread's worktree: ${requested}`, 403);
  }
  return canonical;
}
async function readTextFile(root, requested) {
  const path = await resolveTarget(root, requested);
  const info = await lstat(path);
  if (info.isSymbolicLink()) throw new EditorError("file/symlink", "The editor refuses symbolic links.", 400);
  if (!info.isFile()) throw new EditorError("file/not-regular", "The path is not a regular file.", 400);
  if (info.size > MAX_FILE_BYTES) {
    throw new EditorError("file/too-large", `The file is larger than ${MAX_FILE_BYTES} bytes.`, 413);
  }
  const bytes = await readFile(path);
  if (bytes.includes(0)) throw new EditorError("file/not-text", "The file is binary.", 415);
  let content;
  try {
    content = new TextDecoder("utf-8", { fatal: true }).decode(bytes);
  } catch {
    throw new EditorError("file/not-text", "The file is not valid UTF-8.", 415);
  }
  return { path, content, mtimeMs: info.mtimeMs, size: info.size };
}
async function writeTextFile(root, requested, content, expectedMtimeMs) {
  if (typeof content !== "string") throw new EditorError("file/content-required", "File content must be a string.");
  if (Buffer.byteLength(content, "utf8") > MAX_FILE_BYTES) {
    throw new EditorError("file/too-large", `The file is larger than ${MAX_FILE_BYTES} bytes.`, 413);
  }
  const path = await resolveTarget(root, requested);
  const current = await stat(path).catch(() => void 0);
  if (current !== void 0 && !current.isFile()) {
    throw new EditorError("file/not-regular", "The path is not a regular file.", 400);
  }
  if (expectedMtimeMs !== void 0 && current !== void 0 && Math.abs(current.mtimeMs - expectedMtimeMs) > 1) {
    throw new EditorError("file/changed", "The file changed on disk since it was opened.", 409);
  }
  await writeFile(path, content, "utf8");
  const saved = await stat(path);
  return { path, mtimeMs: saved.mtimeMs, size: saved.size };
}
async function statFile(root, requested) {
  const path = await resolveTarget(root, requested);
  const info = await stat(path).catch(() => void 0);
  return info === void 0 ? { path, exists: false } : { path, exists: true, mtimeMs: info.mtimeMs, size: info.size };
}
async function worktreeInfo(root) {
  try {
    const { stdout } = await run(
      "git",
      ["-C", root, "rev-parse", "--show-toplevel", "--abbrev-ref", "HEAD", "--absolute-git-dir", "--git-common-dir"],
      { timeout: 5e3, maxBuffer: 64 * 1024 }
    );
    const [repositoryRoot, branch, gitDir, commonDir] = stdout.trim().split("\n");
    if (repositoryRoot === void 0 || gitDir === void 0 || commonDir === void 0) {
      return { root, repositoryRoot: null, branch: null, isWorktree: false };
    }
    const absoluteGitDir = isAbsolute(gitDir) ? gitDir : resolve(repositoryRoot, gitDir);
    const absoluteCommonDir = isAbsolute(commonDir) ? commonDir : resolve(repositoryRoot, commonDir);
    return {
      root,
      repositoryRoot,
      branch: branch === void 0 || branch === "HEAD" ? null : branch,
      isWorktree: absoluteGitDir !== absoluteCommonDir
    };
  } catch {
    return { root, repositoryRoot: null, branch: null, isWorktree: false };
  }
}

// src/host/route.ts
var ROUTE_PATH = "/api/amirreza-sidebar-editor";
function ok(value) {
  return Response.json({ ok: true, value });
}
function fail(code, message, status = 200) {
  return Response.json({ ok: false, error: { code, message } }, { status });
}
async function handleEditorRequest(ctx, lsp, request) {
  if (request.method !== "POST") return new Response(null, { status: 405, headers: { allow: "POST" } });
  let body;
  try {
    body = await request.json();
  } catch {
    return fail("request/not-json", "The request body is not JSON.", 400);
  }
  if (typeof body !== "object" || body === null || Array.isArray(body)) {
    return fail("request/invalid", "The request body must be an object.", 400);
  }
  const sessionId = body.sessionId;
  if (typeof sessionId !== "string" || sessionId === "") {
    return fail("session/required", "A sessionId is required.", 400);
  }
  try {
    const root = await sessionRoot(ctx, sessionId);
    switch (body.op) {
      case "worktree":
        return ok({ ...await worktreeInfo(root), sessionId });
      case "read":
        return ok(await readTextFile(root, String(body.path ?? "")));
      case "stat":
        return ok(await statFile(root, String(body.path ?? "")));
      case "write": {
        if (typeof body.content !== "string") return fail("file/content-required", "File content must be a string.");
        return ok(await writeTextFile(
          root,
          String(body.path ?? ""),
          body.content,
          typeof body.expectedMtimeMs === "number" ? body.expectedMtimeMs : void 0
        ));
      }
      case "lsp": {
        const key = body.key;
        if (typeof key !== "string" || key === "") return fail("lsp/key-required", "A language server key is required.");
        if (body.action === "send") {
          const message = body.message;
          if (message === void 0 || typeof message !== "object") return fail("lsp/message-required", "An LSP message is required.");
          await lsp.send(key, root, message);
          return ok(null);
        }
        if (body.action === "poll") {
          const answer = await lsp.poll(
            key,
            root,
            typeof body.cursor === "number" ? body.cursor : 0,
            typeof body.generation === "number" ? body.generation : -1,
            request.signal
          );
          return ok(answer);
        }
        return fail("lsp/action-unknown", "Unknown LSP action.");
      }
      default:
        return fail("request/op-unknown", "Unknown editor operation.", 400);
    }
  } catch (error) {
    if (error instanceof EditorError) return fail(error.code, error.message);
    return fail("editor/internal", error instanceof Error ? error.message : String(error), 500);
  }
}

// src/host/lsp.ts
import { spawn } from "node:child_process";
import { realpathSync } from "node:fs";
import { createRequire } from "node:module";
import { basename as basename2 } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

// src/host/jsonrpc.ts
function encodeMessage(message) {
  const body = JSON.stringify(message);
  return `Content-Length: ${Buffer.byteLength(body, "utf8")}\r
\r
${body}`;
}
function decodeMessages(buffer) {
  const messages = [];
  let offset = 0;
  while (true) {
    const headerEnd = buffer.indexOf("\r\n\r\n", offset);
    if (headerEnd < 0) break;
    const header = buffer.subarray(offset, headerEnd).toString("ascii");
    const match = /(?:^|\r\n)content-length:\s*(\d+)/i.exec(header);
    if (match === null) throw new Error("language server sent a frame without Content-Length");
    const length = Number(match[1]);
    const start = headerEnd + 4;
    if (buffer.length < start + length) break;
    const body = buffer.subarray(start, start + length).toString("utf8");
    messages.push(JSON.parse(body));
    offset = start + length;
  }
  return { messages, rest: buffer.subarray(offset) };
}

// src/host/lsp.ts
var SERVER_SPECS = {
  typescript: {
    cli: "typescript-language-server/lib/cli.mjs",
    languages: /* @__PURE__ */ new Set(["typescript", "javascript"])
  },
  css: {
    cli: "vscode-langservers-extracted/bin/vscode-css-language-server",
    languages: /* @__PURE__ */ new Set(["css", "scss", "less"])
  },
  json: {
    cli: "vscode-langservers-extracted/bin/vscode-json-language-server",
    languages: /* @__PURE__ */ new Set(["json"])
  },
  html: {
    cli: "vscode-langservers-extracted/bin/vscode-html-language-server",
    languages: /* @__PURE__ */ new Set(["html"])
  }
};
var QUEUE_LIMIT = 2e3;
var POLL_WAIT_MS = 2e4;
var IDLE_MS = 10 * 6e4;
var require2 = createRequire(import.meta.url);
var cliPaths = /* @__PURE__ */ new Map();
function languageServerCli(key) {
  const cached = cliPaths.get(key);
  if (cached !== void 0) return cached;
  const spec = SERVER_SPECS[key];
  if (spec === void 0) throw new Error(`No language server for "${key}".`);
  const path = require2.resolve(spec.cli);
  cliPaths.set(key, path);
  return path;
}
var CASE_INSENSITIVE = process.platform === "darwin" || process.platform === "win32";
function docKey(uri) {
  return CASE_INSENSITIVE ? uri.toLowerCase() : uri;
}
function withDocumentUri(message, uri) {
  const params = message.params;
  const textDocument = params?.textDocument;
  if (textDocument === void 0) return message;
  return { ...message, params: { ...params, textDocument: { ...textDocument, uri } } };
}
function canonicalUri(uri) {
  try {
    return pathToFileURL(realpathSync(fileURLToPath(uri))).href;
  } catch {
    return uri;
  }
}
function canonicalRoot(root) {
  try {
    return realpathSync(root);
  } catch {
    return root;
  }
}
function uriInside(root, uri) {
  if (typeof uri !== "string" || !uri.startsWith("file:")) return false;
  try {
    const path = fileURLToPath(uri);
    return isInside(
      CASE_INSENSITIVE ? root.toLowerCase() : root,
      CASE_INSENSITIVE ? path.toLowerCase() : path
    );
  } catch {
    return false;
  }
}
function applyContentChanges(text, changes) {
  let value = text;
  for (const change of changes) {
    if (change.range === void 0) {
      value = change.text;
      continue;
    }
    const start = offsetOf(value, change.range.start.line, change.range.start.character);
    const end = offsetOf(value, change.range.end.line, change.range.end.character);
    value = value.slice(0, start) + change.text + value.slice(end);
  }
  return value;
}
function offsetOf(text, line, character) {
  let offset = 0;
  let currentLine = 0;
  while (currentLine < line) {
    const next = text.indexOf("\n", offset);
    if (next < 0) return text.length;
    offset = next + 1;
    currentLine += 1;
  }
  return Math.min(text.length, offset + character);
}
var LspManager = class {
  servers = /* @__PURE__ */ new Map();
  idleTimer;
  constructor() {
    this.idleTimer = setInterval(() => {
      this.reapIdle();
    }, 6e4);
    this.idleTimer.unref();
  }
  /**
   * Forward one client message, starting or reusing the language server.
   * @param key - server family (`typescript`).
   * @param root - the current thread's worktree root.
   * @param message - the raw LSP message from Monaco.
   */
  async send(key, root, message) {
    const spec = SERVER_SPECS[key];
    if (spec === void 0) throw new Error(`No language server for "${key}".`);
    const workspace = canonicalRoot(root);
    const state = this.server(key, workspace);
    state.lastUsed = Date.now();
    if (message.method === "initialize") {
      state.initializeParams = message.params ?? {};
      if (state.initialized && state.initResult !== void 0) {
        if (message.id !== void 0) {
          this.queue(state, { jsonrpc: "2.0", id: message.id, result: state.initResult });
        }
        return;
      }
      state.clientInitialize = { id: message.id };
      await this.start(state);
      return;
    }
    if (message.method === "initialized") return;
    if (message.method === "dsh/workspace") {
      this.changeRoot(state, workspace);
      return;
    }
    await this.start(state);
    const incoming = message.method?.startsWith("textDocument/") === true ? this.normalizeDocumentUri(message) : message;
    const params = incoming.params;
    const textDocument = params?.textDocument;
    const uri = textDocument?.uri;
    let outgoing = incoming;
    if (message.method?.startsWith("textDocument/") === true) {
      if (!uriInside(workspace, uri)) {
        if (message.id !== void 0) this.queue(state, {
          jsonrpc: "2.0",
          id: message.id,
          error: { code: -32602, message: "The document is outside this thread's worktree." }
        });
        return;
      }
      const documentKey = typeof uri === "string" ? docKey(uri) : void 0;
      if (documentKey === void 0) return;
      const existing = state.docs.get(documentKey);
      if (message.method === "textDocument/didOpen") {
        const languageId = String(textDocument?.languageId ?? "");
        if (!spec.languages.has(languageId)) return;
        if (existing === void 0) {
          state.docs.set(documentKey, {
            uri: typeof uri === "string" ? uri : documentKey,
            languageId,
            version: Number(textDocument?.version ?? 0),
            text: String(textDocument?.text ?? "")
          });
        } else {
          existing.languageId = languageId;
          existing.version = Number(textDocument?.version ?? existing.version);
          existing.text = String(textDocument?.text ?? existing.text);
          outgoing = withDocumentUri(message, existing.uri);
        }
      } else if (message.method === "textDocument/didChange") {
        if (existing === void 0) return;
        existing.version = Number(textDocument?.version ?? existing.version);
        const changes = params?.contentChanges ?? [];
        existing.text = applyContentChanges(existing.text, changes);
        outgoing = withDocumentUri(message, existing.uri);
      } else if (message.method === "textDocument/didClose") {
        if (existing === void 0) return;
        outgoing = withDocumentUri(message, existing.uri);
        state.docs.delete(documentKey);
      } else if (existing === void 0) {
        if (message.id !== void 0) {
          const result = message.method === "textDocument/diagnostic" ? { kind: "full", items: [] } : null;
          this.queue(state, { jsonrpc: "2.0", id: message.id, result });
        }
        return;
      } else {
        outgoing = withDocumentUri(message, existing.uri);
      }
    }
    if (outgoing.id !== void 0 && outgoing.method !== void 0) {
      const id = state.nextId++;
      const timer = setTimeout(() => {
        state.pending.delete(id);
      }, 3e4);
      state.pending.set(id, {
        clientId: outgoing.id,
        method: outgoing.method,
        resolve: (answer) => {
          clearTimeout(timer);
          state.pending.delete(id);
          this.queue(state, { ...answer, id: outgoing.id });
        },
        reject: (error) => {
          clearTimeout(timer);
          state.pending.delete(id);
          this.queue(state, { jsonrpc: "2.0", id: outgoing.id, error: { code: -32603, message: error.message } });
        },
        timer
      });
      this.write(state, { ...outgoing, id });
      return;
    }
    this.write(state, outgoing);
  }
  /**
   * Read messages queued since a cursor.
   * @param key - server family.
   * @param root - the current thread's worktree root.
   * @param cursor - the last sequence the browser processed.
   * @param generation - the server generation the browser last saw.
   * @param signal - aborted when the browser cancels the poll.
   */
  async poll(key, root, cursor, generation, signal) {
    const state = this.server(key, canonicalRoot(root));
    state.lastUsed = Date.now();
    if (state.generation !== generation) {
      return { generation: state.generation, cursor: state.seq, messages: state.queue };
    }
    if (state.seq > cursor) {
      const first2 = Math.max(0, state.seq - state.queue.length);
      const from2 = Math.max(cursor, first2);
      return { generation: state.generation, cursor: state.seq, messages: state.queue.slice(from2 - first2) };
    }
    await this.wait(state, signal);
    const first = Math.max(0, state.seq - state.queue.length);
    const from = Math.max(cursor, first);
    return { generation: state.generation, cursor: state.seq, messages: state.queue.slice(from - first) };
  }
  /** Stop every language server. */
  dispose() {
    clearInterval(this.idleTimer);
    for (const state of this.servers.values()) this.stop(state);
    this.servers.clear();
  }
  server(key, root) {
    let state = this.servers.get(key);
    if (state === void 0) {
      state = {
        key,
        root,
        child: void 0,
        buffer: Buffer.alloc(0),
        nextId: 1,
        pending: /* @__PURE__ */ new Map(),
        initializeParams: void 0,
        initResult: void 0,
        initialized: false,
        initPromise: void 0,
        queue: [],
        seq: 0,
        generation: 0,
        waiters: /* @__PURE__ */ new Set(),
        docs: /* @__PURE__ */ new Map(),
        stderr: "",
        clientInitialize: void 0,
        lastUsed: Date.now()
      };
      this.servers.set(key, state);
    } else if (state.root !== root && state.initialized) {
      this.changeRoot(state, root);
    } else {
      state.root = root;
    }
    return state;
  }
  changeRoot(state, root) {
    if (state.root === root) return;
    const previous = pathToFileURL(state.root).href;
    const next = pathToFileURL(root).href;
    const previousName = basename2(state.root);
    state.root = root;
    if (!state.initialized) return;
    this.write(state, {
      jsonrpc: "2.0",
      method: "workspace/didChangeWorkspaceFolders",
      params: {
        event: {
          added: [{ uri: next, name: basename2(root) }],
          removed: [{ uri: previous, name: previousName }]
        }
      }
    });
  }
  async start(state) {
    if (state.initialized) return;
    if (state.initPromise !== void 0) {
      await state.initPromise;
      return;
    }
    state.initPromise = this.startNow(state).finally(() => {
      state.initPromise = void 0;
    });
    await state.initPromise;
  }
  async startNow(state) {
    if (state.child !== void 0) this.stop(state);
    const child = spawn(process.execPath, [languageServerCli(state.key), "--stdio"], {
      cwd: state.root,
      stdio: ["pipe", "pipe", "pipe"],
      env: { ...process.env, NO_COLOR: "1" }
    });
    state.child = child;
    state.buffer = Buffer.alloc(0);
    state.stderr = "";
    child.stdout.on("data", (chunk) => {
      this.onData(state, chunk);
    });
    child.stderr.on("data", (chunk) => {
      state.stderr = (state.stderr + chunk.toString("utf8")).slice(-8192);
    });
    child.stdin.on("error", () => void 0);
    child.on("error", (error) => {
      state.stderr = (state.stderr + "\n" + error.message).slice(-8192);
    });
    child.on("exit", () => {
      this.onExit(state, child);
    });
    const params = state.initializeParams ?? {};
    const rootUri = pathToFileURL(state.root).href;
    const requestId = state.nextId++;
    const result = await new Promise((resolve2, reject) => {
      const timer = setTimeout(() => {
        state.pending.delete(requestId);
        reject(new Error(`Language server did not initialize. ${state.stderr.slice(-2e3)}`));
      }, 2e4);
      state.pending.set(requestId, {
        clientId: -1,
        method: "initialize",
        resolve: (answer) => {
          clearTimeout(timer);
          if (answer.error !== void 0) reject(new Error(answer.error.message));
          else resolve2(answer.result ?? {});
        },
        reject: (error) => {
          clearTimeout(timer);
          reject(error);
        },
        timer
      });
      this.write(state, {
        jsonrpc: "2.0",
        id: requestId,
        method: "initialize",
        params: {
          ...params,
          rootUri,
          workspaceFolders: [{ uri: rootUri, name: basename2(state.root) }]
        }
      });
    });
    state.initResult = result;
    state.initialized = true;
    this.write(state, { jsonrpc: "2.0", method: "initialized", params: {} });
    if (state.clientInitialize !== void 0) {
      this.queue(state, { jsonrpc: "2.0", id: state.clientInitialize.id, result });
      state.clientInitialize = void 0;
    }
    for (const doc of state.docs.values()) {
      if (!uriInside(state.root, doc.uri)) continue;
      this.write(state, {
        jsonrpc: "2.0",
        method: "textDocument/didOpen",
        params: { textDocument: { uri: doc.uri, languageId: doc.languageId, version: doc.version, text: doc.text } }
      });
    }
  }
  /** Rewrite a document URI to its on-disk spelling before any filtering or forwarding. */
  normalizeDocumentUri(message) {
    const params = message.params;
    const textDocument = params?.textDocument;
    const uri = textDocument?.uri;
    if (typeof uri !== "string" || !uri.startsWith("file:")) return message;
    return {
      ...message,
      params: {
        ...params,
        textDocument: { ...textDocument, uri: canonicalUri(uri) }
      }
    };
  }
  write(state, message) {
    const child = state.child;
    if (child === void 0 || child.stdin.destroyed) return;
    child.stdin.write(encodeMessage(message));
  }
  onData(state, chunk) {
    state.buffer = Buffer.concat([state.buffer, chunk]);
    let decoded;
    try {
      decoded = decodeMessages(state.buffer);
    } catch (error) {
      state.buffer = Buffer.alloc(0);
      this.queue(state, {
        jsonrpc: "2.0",
        method: "window/showMessage",
        params: { type: 1, message: error instanceof Error ? error.message : String(error) }
      });
      return;
    }
    state.buffer = decoded.rest;
    for (const message of decoded.messages) this.onMessage(state, message);
  }
  onMessage(state, message) {
    if (message.id !== void 0 && message.method === void 0) {
      const pending = state.pending.get(Number(message.id));
      if (pending !== void 0) {
        state.pending.delete(Number(message.id));
        pending.resolve(message);
      }
      return;
    }
    if (message.id !== void 0 && message.method !== void 0) {
      this.answerServerRequest(state, message);
      return;
    }
    if (message.method === "textDocument/publishDiagnostics") {
      const params = message.params;
      const uri = params?.uri;
      if (!uriInside(state.root, uri)) return;
      const canonical = typeof uri === "string" ? canonicalUri(uri) : uri;
      this.queue(state, canonical === uri ? message : { ...message, params: { ...params, uri: canonical } });
      return;
    }
    this.queue(state, message);
  }
  answerServerRequest(state, message) {
    const method = message.method ?? "";
    const params = message.params;
    if (method === "client/registerCapability" || method === "client/unregisterCapability" || method === "workspace/applyEdit") {
      this.queue(state, message);
      return;
    }
    let result = null;
    if (method === "workspace/configuration") {
      const items = params?.items ?? [];
      result = items.map(() => ({}));
    } else if (method === "workspace/workspaceFolders") {
      const uri = pathToFileURL(state.root).href;
      result = [{ uri, name: basename2(state.root) }];
    } else if (method === "workspace/applyEdit") {
      result = { applied: false };
    } else if (method === "window/workDoneProgress/create" || method === "window/showMessageRequest") {
      result = null;
    } else {
      this.write(state, {
        jsonrpc: "2.0",
        id: message.id,
        error: { code: -32601, message: `Unsupported server request: ${method}` }
      });
      return;
    }
    this.write(state, { jsonrpc: "2.0", id: message.id, result });
  }
  onExit(state, child) {
    if (state.child !== child) return;
    state.child = void 0;
    state.initialized = false;
    const detail = state.stderr.trim().split("\n").slice(-3).join(" ").trim();
    for (const pending of state.pending.values()) {
      pending.reject(new Error(`Language server exited. ${state.stderr.slice(-2e3)}`));
    }
    state.pending.clear();
    state.queue = [];
    state.seq = 0;
    state.generation += 1;
    this.queue(state, {
      jsonrpc: "2.0",
      method: "window/showMessage",
      params: { type: 1, message: detail === "" ? "The language server stopped unexpectedly." : `The language server stopped: ${detail}` }
    });
  }
  stop(state) {
    const child = state.child;
    state.child = void 0;
    state.initialized = false;
    if (child !== void 0) {
      try {
        child.stdin.write(encodeMessage({ jsonrpc: "2.0", method: "exit" }));
      } catch {
      }
      child.kill("SIGTERM");
      setTimeout(() => {
        if (!child.killed) child.kill("SIGKILL");
      }, 1e3).unref();
    }
    for (const pending of state.pending.values()) pending.reject(new Error("Language server stopped."));
    state.pending.clear();
    state.queue = [];
    state.seq = 0;
    state.generation += 1;
    this.notify(state);
  }
  queue(state, message) {
    state.queue.push(message);
    state.seq += 1;
    if (state.queue.length > QUEUE_LIMIT) state.queue.splice(0, state.queue.length - QUEUE_LIMIT);
    this.notify(state);
  }
  notify(state) {
    for (const wake of state.waiters) wake();
    state.waiters.clear();
  }
  wait(state, signal) {
    if (signal.aborted) return Promise.resolve();
    return new Promise((resolve2) => {
      const wake = () => {
        clearTimeout(timer);
        signal.removeEventListener("abort", wake);
        state.waiters.delete(wake);
        resolve2();
      };
      const timer = setTimeout(wake, POLL_WAIT_MS);
      signal.addEventListener("abort", wake, { once: true });
      state.waiters.add(wake);
    });
  }
  reapIdle() {
    const now = Date.now();
    for (const state of this.servers.values()) {
      if (state.child !== void 0 && now - state.lastUsed > IDLE_MS) this.stop(state);
    }
  }
};

// src/index.ts
var inject = ["connection", "sessions"];
function apply(ctx) {
  const lsp = new LspManager();
  ctx.effect(() => {
    const remove = ctx.connection.fetch.register({
      path: ROUTE_PATH,
      methods: ["POST"],
      requestBody: "buffered",
      fetch: (request) => handleEditorRequest(ctx, lsp, request)
    });
    return () => {
      void remove();
      lsp.dispose();
    };
  }, "amirreza-sidebar-editor: route");
}
export {
  apply,
  inject
};
