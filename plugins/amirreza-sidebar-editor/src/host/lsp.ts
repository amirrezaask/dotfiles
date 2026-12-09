/** One stdio language server per language family, multiplexed to browser long-polls. */
import { spawn, type ChildProcessWithoutNullStreams } from "node:child_process";
import { realpathSync } from "node:fs";
import { createRequire } from "node:module";
import { basename } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { decodeMessages, encodeMessage, type JsonRpcId, type JsonRpcMessage } from "./jsonrpc.ts";
import { isInside } from "./workspace.ts";

/** One bundled language server family and the Monaco languages it serves. */
interface ServerSpec {
  /** Module path resolved from the plugin, spawned with --stdio. */
  readonly cli: string;
  /** Monaco language ids this server is allowed to open. */
  readonly languages: ReadonlySet<string>;
}

/** Every language server the sidebar can start. */
const SERVER_SPECS: Readonly<Record<string, ServerSpec>> = {
  typescript: {
    cli: "typescript-language-server/lib/cli.mjs",
    languages: new Set(["typescript", "javascript"]),
  },
  css: {
    cli: "vscode-langservers-extracted/bin/vscode-css-language-server",
    languages: new Set(["css", "scss", "less"]),
  },
  json: {
    cli: "vscode-langservers-extracted/bin/vscode-json-language-server",
    languages: new Set(["json"]),
  },
  html: {
    cli: "vscode-langservers-extracted/bin/vscode-html-language-server",
    languages: new Set(["html"]),
  },
};

/** The server key for a Monaco language id. */
export function serverKeyFor(languageId: string): string | undefined {
  for (const [key, spec] of Object.entries(SERVER_SPECS)) {
    if (spec.languages.has(languageId)) return key;
  }
  return undefined;
}

interface Pending {
  readonly clientId: JsonRpcId;
  readonly method: string;
  readonly resolve: (value: JsonRpcMessage) => void;
  readonly reject: (error: Error) => void;
  readonly timer: NodeJS.Timeout;
}

interface Document {
  /** The first URI seen for this document, reused for every later message. */
  uri: string;
  languageId: string;
  version: number;
  text: string;
}

interface ServerState {
  readonly key: string;
  root: string;
  child: ChildProcessWithoutNullStreams | undefined;
  buffer: Buffer;
  nextId: number;
  pending: Map<number, Pending>;
  initializeParams: Record<string, unknown> | undefined;
  initResult: Record<string, unknown> | undefined;
  initialized: boolean;
  initPromise: Promise<void> | undefined;
  queue: JsonRpcMessage[];
  seq: number;
  generation: number;
  waiters: Set<() => void>;
  docs: Map<string, Document>;
  stderr: string;
  clientInitialize: { readonly id: JsonRpcId } | undefined;
  lastUsed: number;
}

/** The largest number of queued server messages kept for a reconnecting poller. */
const QUEUE_LIMIT = 2000;

/** How long one long-poll waits for a server message. */
const POLL_WAIT_MS = 20_000;

/** How long a language server may sit idle before it is stopped. */
const IDLE_MS = 10 * 60_000;

const require = createRequire(import.meta.url);

const cliPaths = new Map<string, string>();

/** The bundled entry point for one language server family. */
function languageServerCli(key: string): string {
  const cached = cliPaths.get(key);
  if (cached !== undefined) return cached;
  const spec = SERVER_SPECS[key];
  if (spec === undefined) throw new Error(`No language server for "${key}".`);
  const path = require.resolve(spec.cli);
  cliPaths.set(key, path);
  return path;
}

/** Whether document URIs compare case-insensitively on this platform. */
const CASE_INSENSITIVE = process.platform === "darwin" || process.platform === "win32";

/** The document-map key for a URI: case-insensitive where the filesystem is. */
function docKey(uri: string): string {
  return CASE_INSENSITIVE ? uri.toLowerCase() : uri;
}

/** Copy a message with a different document URI. */
function withDocumentUri(message: JsonRpcMessage, uri: string): JsonRpcMessage {
  const params = message.params as Record<string, unknown> | undefined;
  const textDocument = params?.textDocument as Record<string, unknown> | undefined;
  if (textDocument === undefined) return message;
  return { ...message, params: { ...params, textDocument: { ...textDocument, uri } } };
}

/** The on-disk spelling of a file URI, so lowercased Monaco URIs match server requests. */
function canonicalUri(uri: string): string {
  try {
    return pathToFileURL(realpathSync(fileURLToPath(uri))).href;
  } catch {
    return uri;
  }
}

/** The on-disk spelling of a workspace root, so file URLs compare equal. */
function canonicalRoot(root: string): string {
  try {
    return realpathSync(root);
  } catch {
    return root;
  }
}

/** Whether a document URI is a file inside the workspace root. */
function uriInside(root: string, uri: unknown): boolean {
  if (typeof uri !== "string" || !uri.startsWith("file:")) return false;
  try {
    const path = fileURLToPath(uri);
    return isInside(
      CASE_INSENSITIVE ? root.toLowerCase() : root,
      CASE_INSENSITIVE ? path.toLowerCase() : path,
    );
  } catch {
    return false;
  }
}

/** Apply LSP incremental content changes to a stored document. */
export function applyContentChanges(
  text: string,
  changes: readonly {
    readonly range?: { readonly start: { readonly line: number; readonly character: number }; readonly end: { readonly line: number; readonly character: number } };
    readonly text: string;
  }[],
): string {
  let value = text;
  for (const change of changes) {
    if (change.range === undefined) {
      value = change.text;
      continue;
    }
    const start = offsetOf(value, change.range.start.line, change.range.start.character);
    const end = offsetOf(value, change.range.end.line, change.range.end.character);
    value = value.slice(0, start) + change.text + value.slice(end);
  }
  return value;
}

/** The UTF-16 offset of a zero-based line and character. */
function offsetOf(text: string, line: number, character: number): number {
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

/** The long-poll answer one browser transport receives. */
export interface PollAnswer {
  readonly generation: number;
  readonly cursor: number;
  readonly messages: readonly JsonRpcMessage[];
}

/** Manage language server processes for the browser editor. */
export class LspManager {
  private readonly servers = new Map<string, ServerState>();
  private readonly idleTimer: NodeJS.Timeout;

  constructor() {
    this.idleTimer = setInterval(() => { this.reapIdle(); }, 60_000);
    this.idleTimer.unref();
  }

  /**
   * Forward one client message, starting or reusing the language server.
   * @param key - server family (`typescript`).
   * @param root - the current thread's worktree root.
   * @param message - the raw LSP message from Monaco.
   */
  async send(key: string, root: string, message: JsonRpcMessage): Promise<void> {
    const spec = SERVER_SPECS[key];
    if (spec === undefined) throw new Error(`No language server for "${key}".`);
    const workspace = canonicalRoot(root);
    const state = this.server(key, workspace);
    state.lastUsed = Date.now();
    if (message.method === "initialize") {
      state.initializeParams = (message.params ?? {}) as Record<string, unknown>;
      // A reconnecting client (for example after a bundle reload) can initialize
      // against an already-running server; answer from the cached result instead
      // of leaving its initialize request pending forever.
      if (state.initialized && state.initResult !== undefined) {
        if (message.id !== undefined) {
          this.queue(state, { jsonrpc: "2.0", id: message.id, result: state.initResult });
        }
        return;
      }
      state.clientInitialize = { id: message.id as JsonRpcId };
      await this.start(state);
      return;
    }
    if (message.method === "initialized") return;
    if (message.method === "dsh/workspace") {
      this.changeRoot(state, workspace);
      return;
    }
    await this.start(state);
    const incoming = message.method?.startsWith("textDocument/") === true
      ? this.normalizeDocumentUri(message)
      : message;
    const params = incoming.params as Record<string, unknown> | undefined;
    const textDocument = params?.textDocument as Record<string, unknown> | undefined;
    const uri = textDocument?.uri;
    let outgoing = incoming;
    if (message.method?.startsWith("textDocument/") === true) {
      if (!uriInside(workspace, uri)) {
        if (message.id !== undefined) this.queue(state, {
          jsonrpc: "2.0",
          id: message.id,
          error: { code: -32602, message: "The document is outside this thread's worktree." },
        });
        return;
      }
      const documentKey = typeof uri === "string" ? docKey(uri) : undefined;
      if (documentKey === undefined) return;
      const existing = state.docs.get(documentKey);

      if (message.method === "textDocument/didOpen") {
        const languageId = String(textDocument?.languageId ?? "");
        // Monaco's bridge syncs every model to every client, so this filter is
        // the real document selector: a server only opens its own languages.
        if (!spec.languages.has(languageId)) return;
        if (existing === undefined) {
          state.docs.set(documentKey, {
            uri: typeof uri === "string" ? uri : documentKey,
            languageId,
            version: Number(textDocument?.version ?? 0),
            text: String(textDocument?.text ?? ""),
          });
        } else {
          existing.languageId = languageId;
          existing.version = Number(textDocument?.version ?? existing.version);
          existing.text = String(textDocument?.text ?? existing.text);
          outgoing = withDocumentUri(message, existing.uri);
        }
      } else if (message.method === "textDocument/didChange") {
        if (existing === undefined) return;
        existing.version = Number(textDocument?.version ?? existing.version);
        const changes = (params?.contentChanges ?? []) as Parameters<typeof applyContentChanges>[1];
        existing.text = applyContentChanges(existing.text, changes);
        outgoing = withDocumentUri(message, existing.uri);
      } else if (message.method === "textDocument/didClose") {
        if (existing === undefined) return;
        outgoing = withDocumentUri(message, existing.uri);
        state.docs.delete(documentKey);
      } else if (existing === undefined) {
        // Monaco can ask before its synchronizer opens a model. Answer locally
        // instead of letting the server reject an unopened document. Pull
        // diagnostics expect a report object, not null.
        if (message.id !== undefined) {
          const result = message.method === "textDocument/diagnostic"
            ? { kind: "full", items: [] }
            : null;
          this.queue(state, { jsonrpc: "2.0", id: message.id, result });
        }
        return;
      } else {
        outgoing = withDocumentUri(message, existing.uri);
      }
    }
    if (outgoing.id !== undefined && outgoing.method !== undefined) {
      const id = state.nextId++;
      const timer = setTimeout(() => { state.pending.delete(id); }, 30_000);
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
        timer,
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
  async poll(
    key: string,
    root: string,
    cursor: number,
    generation: number,
    signal: AbortSignal,
  ): Promise<PollAnswer> {
    const state = this.server(key, canonicalRoot(root));
    state.lastUsed = Date.now();
    if (state.generation !== generation) {
      return { generation: state.generation, cursor: state.seq, messages: state.queue };
    }
    if (state.seq > cursor) {
      const first = Math.max(0, state.seq - state.queue.length);
      const from = Math.max(cursor, first);
      return { generation: state.generation, cursor: state.seq, messages: state.queue.slice(from - first) };
    }
    await this.wait(state, signal);
    const first = Math.max(0, state.seq - state.queue.length);
    const from = Math.max(cursor, first);
    return { generation: state.generation, cursor: state.seq, messages: state.queue.slice(from - first) };
  }

  /** Stop every language server. */
  dispose(): void {
    clearInterval(this.idleTimer);
    for (const state of this.servers.values()) this.stop(state);
    this.servers.clear();
  }

  private server(key: string, root: string): ServerState {
    let state = this.servers.get(key);
    if (state === undefined) {
      state = {
        key,
        root,
        child: undefined,
        buffer: Buffer.alloc(0),
        nextId: 1,
        pending: new Map(),
        initializeParams: undefined,
        initResult: undefined,
        initialized: false,
        initPromise: undefined,
        queue: [],
        seq: 0,
        generation: 0,
        waiters: new Set(),
        docs: new Map(),
        stderr: "",
        clientInitialize: undefined,
        lastUsed: Date.now(),
      };
      this.servers.set(key, state);
    } else if (state.root !== root && state.initialized) {
      this.changeRoot(state, root);
    } else {
      state.root = root;
    }
    return state;
  }

  private changeRoot(state: ServerState, root: string): void {
    if (state.root === root) return;
    const previous = pathToFileURL(state.root).href;
    const next = pathToFileURL(root).href;
    const previousName = basename(state.root);
    state.root = root;
    if (!state.initialized) return;
    this.write(state, {
      jsonrpc: "2.0",
      method: "workspace/didChangeWorkspaceFolders",
      params: {
        event: {
          added: [{ uri: next, name: basename(root) }],
          removed: [{ uri: previous, name: previousName }],
        },
      },
    });
  }

  private async start(state: ServerState): Promise<void> {
    if (state.initialized) return;
    if (state.initPromise !== undefined) {
      await state.initPromise;
      return;
    }
    state.initPromise = this.startNow(state).finally(() => { state.initPromise = undefined; });
    await state.initPromise;
  }

  private async startNow(state: ServerState): Promise<void> {
    if (state.child !== undefined) this.stop(state);
    const child = spawn(process.execPath, [languageServerCli(state.key), "--stdio"], {
      cwd: state.root,
      stdio: ["pipe", "pipe", "pipe"],
      env: { ...process.env, NO_COLOR: "1" },
    });
    state.child = child;
    state.buffer = Buffer.alloc(0);
    state.stderr = "";
    child.stdout.on("data", (chunk: Buffer) => { this.onData(state, chunk); });
    child.stderr.on("data", (chunk: Buffer) => {
      state.stderr = (state.stderr + chunk.toString("utf8")).slice(-8192);
    });
    child.stdin.on("error", () => undefined);
    child.on("error", (error) => {
      state.stderr = (state.stderr + "\n" + error.message).slice(-8192);
    });
    child.on("exit", () => { this.onExit(state, child); });
    const params = state.initializeParams ?? {};
    const rootUri = pathToFileURL(state.root).href;
    const requestId = state.nextId++;
    const result = await new Promise<Record<string, unknown>>((resolve, reject) => {
      const timer = setTimeout(() => {
        state.pending.delete(requestId);
        reject(new Error(`Language server did not initialize. ${state.stderr.slice(-2000)}`));
      }, 20_000);
      state.pending.set(requestId, {
        clientId: -1,
        method: "initialize",
        resolve: (answer) => {
          clearTimeout(timer);
          if (answer.error !== undefined) reject(new Error(answer.error.message));
          else resolve((answer.result ?? {}) as Record<string, unknown>);
        },
        reject: (error) => { clearTimeout(timer); reject(error); },
        timer,
      });
      this.write(state, {
        jsonrpc: "2.0",
        id: requestId,
        method: "initialize",
        params: {
          ...params,
          rootUri,
          workspaceFolders: [{ uri: rootUri, name: basename(state.root) }],
        },
      });
    });
    state.initResult = result;
    state.initialized = true;
    this.write(state, { jsonrpc: "2.0", method: "initialized", params: {} });
    if (state.clientInitialize !== undefined) {
      this.queue(state, { jsonrpc: "2.0", id: state.clientInitialize.id, result });
      state.clientInitialize = undefined;
    }
    for (const doc of state.docs.values()) {
      if (!uriInside(state.root, doc.uri)) continue;
      this.write(state, {
        jsonrpc: "2.0",
        method: "textDocument/didOpen",
        params: { textDocument: { uri: doc.uri, languageId: doc.languageId, version: doc.version, text: doc.text } },
      });
    }
  }

  /** Rewrite a document URI to its on-disk spelling before any filtering or forwarding. */
  private normalizeDocumentUri(message: JsonRpcMessage): JsonRpcMessage {
    const params = message.params as Record<string, unknown> | undefined;
    const textDocument = params?.textDocument as Record<string, unknown> | undefined;
    const uri = textDocument?.uri;
    if (typeof uri !== "string" || !uri.startsWith("file:")) return message;
    return {
      ...message,
      params: {
        ...params,
        textDocument: { ...textDocument, uri: canonicalUri(uri) },
      },
    };
  }

  private write(state: ServerState, message: JsonRpcMessage): void {
    const child = state.child;
    if (child === undefined || child.stdin.destroyed) return;
    child.stdin.write(encodeMessage(message));
  }

  private onData(state: ServerState, chunk: Buffer): void {
    state.buffer = Buffer.concat([state.buffer, chunk]);
    let decoded: { messages: JsonRpcMessage[]; rest: Buffer };
    try {
      decoded = decodeMessages(state.buffer);
    } catch (error) {
      state.buffer = Buffer.alloc(0);
      this.queue(state, {
        jsonrpc: "2.0",
        method: "window/showMessage",
        params: { type: 1, message: error instanceof Error ? error.message : String(error) },
      });
      return;
    }
    state.buffer = decoded.rest;
    for (const message of decoded.messages) this.onMessage(state, message);
  }

  private onMessage(state: ServerState, message: JsonRpcMessage): void {
    if (message.id !== undefined && message.method === undefined) {
      const pending = state.pending.get(Number(message.id));
      if (pending !== undefined) {
        state.pending.delete(Number(message.id));
        pending.resolve(message);
      }
      return;
    }
    if (message.id !== undefined && message.method !== undefined) {
      this.answerServerRequest(state, message);
      return;
    }
    if (message.method === "textDocument/publishDiagnostics") {
      const params = message.params as { readonly uri?: unknown } | undefined;
      const uri = params?.uri;
      if (!uriInside(state.root, uri)) return;
      const canonical = typeof uri === "string" ? canonicalUri(uri) : uri;
      this.queue(state, canonical === uri ? message : { ...message, params: { ...params, uri: canonical } });
      return;
    }
    this.queue(state, message);
  }

  private answerServerRequest(state: ServerState, message: JsonRpcMessage): void {
    const method = message.method ?? "";
    const params = message.params as Record<string, unknown> | undefined;
    // Registration and edit requests belong to the Monaco client: the document
    // synchronizer starts only after it sees textDocument/didChange registered.
    if (method === "client/registerCapability" || method === "client/unregisterCapability"
      || method === "workspace/applyEdit") {
      this.queue(state, message);
      return;
    }
    let result: unknown = null;
    if (method === "workspace/configuration") {
      const items = (params?.items ?? []) as unknown[];
      result = items.map(() => ({}));
    } else if (method === "workspace/workspaceFolders") {
      const uri = pathToFileURL(state.root).href;
      result = [{ uri, name: basename(state.root) }];
    } else if (method === "workspace/applyEdit") {
      result = { applied: false };
    } else if (method === "window/workDoneProgress/create" || method === "window/showMessageRequest") {
      result = null;
    } else {
      this.write(state, {
        jsonrpc: "2.0",
        id: message.id,
        error: { code: -32601, message: `Unsupported server request: ${method}` },
      });
      return;
    }
    this.write(state, { jsonrpc: "2.0", id: message.id, result });
  }

  private onExit(state: ServerState, child: ChildProcessWithoutNullStreams): void {
    // An intentional stop clears state.child before the process exits; a stale
    // exit from a replaced server must never clear the current one.
    if (state.child !== child) return;
    state.child = undefined;
    state.initialized = false;
    const detail = state.stderr.trim().split("\n").slice(-3).join(" ").trim();
    for (const pending of state.pending.values()) {
      pending.reject(new Error(`Language server exited. ${state.stderr.slice(-2000)}`));
    }
    state.pending.clear();
    state.queue = [];
    state.seq = 0;
    state.generation += 1;
    this.queue(state, {
      jsonrpc: "2.0",
      method: "window/showMessage",
      params: { type: 1, message: detail === "" ? "The language server stopped unexpectedly." : `The language server stopped: ${detail}` },
    });
  }

  private stop(state: ServerState): void {
    const child = state.child;
    state.child = undefined;
    state.initialized = false;
    if (child !== undefined) {
      try { child.stdin.write(encodeMessage({ jsonrpc: "2.0", method: "exit" })); } catch { /* already gone */ }
      child.kill("SIGTERM");
      setTimeout(() => { if (!child.killed) child.kill("SIGKILL"); }, 1000).unref();
    }
    for (const pending of state.pending.values()) pending.reject(new Error("Language server stopped."));
    state.pending.clear();
    state.queue = [];
    state.seq = 0;
    state.generation += 1;
    this.notify(state);
  }

  private queue(state: ServerState, message: JsonRpcMessage): void {
    state.queue.push(message);
    state.seq += 1;
    if (state.queue.length > QUEUE_LIMIT) state.queue.splice(0, state.queue.length - QUEUE_LIMIT);
    this.notify(state);
  }

  private notify(state: ServerState): void {
    for (const wake of state.waiters) wake();
    state.waiters.clear();
  }

  private wait(state: ServerState, signal: AbortSignal): Promise<void> {
    if (signal.aborted) return Promise.resolve();
    return new Promise((resolve) => {
      const wake = (): void => {
        clearTimeout(timer);
        signal.removeEventListener("abort", wake);
        state.waiters.delete(wake);
        resolve();
      };
      const timer = setTimeout(wake, POLL_WAIT_MS);
      signal.addEventListener("abort", wake, { once: true });
      state.waiters.add(wake);
    });
  }

  private reapIdle(): void {
    const now = Date.now();
    for (const state of this.servers.values()) {
      if (state.child !== undefined && now - state.lastUsed > IDLE_MS) this.stop(state);
    }
  }
}