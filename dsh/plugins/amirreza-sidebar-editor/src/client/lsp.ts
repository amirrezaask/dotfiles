/** Monaco's built-in LSP client wired to the Host's long-poll transport. */
import * as monaco from "monaco-editor";
import { hostRequest } from "./api.ts";
import { clearLspStatus, setLspStatus } from "./lsp-status.ts";
import { languageFor } from "./paths.ts";

interface PollAnswer {
  readonly generation: number;
  readonly cursor: number;
  readonly messages: readonly unknown[];
}

interface ActiveSession {
  readonly sessionId: string;
  readonly root: string;
}

interface ReadResult {
  readonly path: string;
  readonly content: string;
  readonly mtimeMs: number;
  readonly size: number;
}

/** Requests whose result points at files the server may not have open. */
const LOCATION_METHODS = new Set([
  "textDocument/definition",
  "textDocument/declaration",
  "textDocument/typeDefinition",
  "textDocument/implementation",
  "textDocument/references",
]);

/** How many files one response may open for translation, at most. */
const PREOPEN_LIMIT = 16;

let active: ActiveSession | undefined;

const transports = new Map<string, HostLspTransport>();
const clients = new Map<string, unknown>();
const prefetched = new Set<monaco.editor.ITextModel>();
const opening = new Map<string, Promise<void>>();

/** A stable, case-insensitive key for a file URI. */
function uriKey(uri: string): string {
  return uri.toLowerCase();
}

/** The open model for a URI, matched the way Monaco's LSP bridge matches it. */
function findModel(uri: string): monaco.editor.ITextModel | undefined {
  const key = uriKey(uri);
  return monaco.editor.getModels().find((model) => uriKey(model.uri.toString(true)) === key);
}

/** The message text of a caught value. */
function messageOf(error: unknown): string {
  return error instanceof Error ? error.message : String(error);
}

/** The file URIs a definition/reference result points at. */
function locationsFrom(result: unknown): string[] {
  const found = new Set<string>();
  const visit = (value: unknown): void => {
    if (Array.isArray(value)) {
      for (const item of value) visit(item);
      return;
    }
    if (value === null || typeof value !== "object") return;
    const record = value as Record<string, unknown>;
    const uri = typeof record.targetUri === "string" ? record.targetUri : record.uri;
    if (typeof uri === "string" && uri.startsWith("file:")) found.add(uri);
  };
  visit(result);
  return [...found];
}

/** The file URIs one `workspace/applyEdit` touches. */
function editUris(params: unknown): string[] {
  const edit = (params as { edit?: Record<string, unknown> } | undefined)?.edit;
  if (edit === undefined) return [];
  const found = new Set<string>();
  const changes = edit.changes;
  if (changes !== null && typeof changes === "object") {
    for (const uri of Object.keys(changes)) if (uri.startsWith("file:")) found.add(uri);
  }
  const documentChanges = edit.documentChanges;
  if (Array.isArray(documentChanges)) {
    for (const change of documentChanges) {
      const uri = (change as { textDocument?: { uri?: unknown } } | undefined)?.textDocument?.uri;
      if (typeof uri === "string" && uri.startsWith("file:")) found.add(uri);
    }
  }
  return [...found];
}

/**
 * Open a file as a hidden model so Monaco's LSP bridge can translate a location
 * or diagnostic that points outside the visible tab. The Host still guards the
 * read, so a URI outside the Session's worktree is refused.
 */
function ensureModel(uri: string): Promise<void> {
  const session = active;
  if (session === undefined) return Promise.resolve();
  const parsed = monaco.Uri.parse(uri);
  if (parsed.scheme !== "file") return Promise.resolve();
  if (findModel(uri) !== undefined) return Promise.resolve();
  const key = uriKey(uri);
  const running = opening.get(key);
  if (running !== undefined) return running;
  const job = (async (): Promise<void> => {
    try {
      const file = await hostRequest<ReadResult>({
        op: "read",
        sessionId: session.sessionId,
        path: parsed.fsPath,
      });
      if (findModel(uri) !== undefined) return;
      const target = monaco.Uri.file(file.path);
      if (monaco.editor.getModel(target) !== null) return;
      const model = monaco.editor.createModel(file.content, languageFor(file.path).id, target);
      prefetched.add(model);
    } catch {
      // A file outside the worktree, unreadable, or not text: the location is
      // simply left untranslated and Monaco falls back to its own message.
    }
  })().finally(() => { opening.delete(key); });
  opening.set(key, job);
  return job;
}

/** Open every target a location response points at before Monaco sees it. */
async function preopenModels(uris: readonly string[]): Promise<void> {
  const seen = new Set<string>();
  const targets: string[] = [];
  for (const uri of uris) {
    const key = uriKey(uri);
    if (seen.has(key)) continue;
    seen.add(key);
    targets.push(uri);
    if (targets.length >= PREOPEN_LIMIT) break;
  }
  await Promise.all(targets.map(ensureModel));
}

/** Claim a prefetched model as a real editor tab's model. */
export function claimPrefetched(model: monaco.editor.ITextModel): void {
  prefetched.delete(model);
}

/** Drop prefetched models that no tab ever claimed. */
export function disposePrefetched(): void {
  for (const model of prefetched) if (!model.isDisposed()) model.dispose();
  prefetched.clear();
}

/** One browser-to-Host transport for one language server family. */
class HostLspTransport {
  readonly state = {
    value: { state: "open" as "open" | "closed" },
    onChange: (): (() => void) => () => undefined,
  };

  private listener: ((message: unknown) => void) | undefined;
  private cursor = 0;
  private generation = -1;
  private controller = new AbortController();
  private stopped = false;
  private session: ActiveSession | undefined;
  private running = false;
  private initializeId: string | number | undefined;
  private readonly pendingMethods = new Map<string | number, string>();

  private readonly key: string;

  constructor(key: string) {
    this.key = key;
  }

  setListener(listener: ((message: unknown) => void) | undefined): void {
    this.listener = listener;
  }

  toString(): string {
    return "dsh-sidebar-editor/" + this.key;
  }

  setSession(session: ActiveSession): void {
    if (this.session?.sessionId === session.sessionId && this.session.root === session.root) return;
    this.session = session;
    this.restart();
  }

  async send(message: unknown): Promise<void> {
    if (this.stopped) throw new Error("The language server transport is closed.");
    const session = this.session;
    if (session === undefined) throw new Error("The editor has no active Session.");
    const record = message as { readonly id?: string | number; readonly method?: string } | undefined;
    if (record?.method === "initialize") {
      this.initializeId = record.id;
      setLspStatus(this.key, { phase: "starting", message: undefined });
    }
    if (record?.id !== undefined && record.method !== undefined) this.pendingMethods.set(record.id, record.method);
    try {
      await hostRequest({
        op: "lsp",
        action: "send",
        sessionId: session.sessionId,
        key: this.key,
        message,
      });
    } catch (error) {
      setLspStatus(this.key, { phase: "error", message: messageOf(error) });
      throw error;
    }
  }

  dispose(): void {
    this.stopped = true;
    this.controller.abort();
    setLspStatus(this.key, { phase: "idle", message: undefined });
  }

  private restart(): void {
    if (this.stopped) return;
    this.controller.abort();
    this.controller = new AbortController();
    this.cursor = 0;
    this.generation = -1;
    setLspStatus(this.key, { phase: "starting", message: undefined });
    void this.send({ jsonrpc: "2.0", method: "dsh/workspace", params: {} }).catch(() => undefined);
    if (!this.running) {
      this.running = true;
      void this.loop();
    }
  }

  private async loop(): Promise<void> {
    while (!this.stopped) {
      const session = this.session;
      if (session === undefined) {
        await new Promise((resolve) => { setTimeout(resolve, 200); });
        continue;
      }
      try {
        const answer = await hostRequest<PollAnswer>({
          op: "lsp",
          action: "poll",
          sessionId: session.sessionId,
          key: this.key,
          cursor: this.cursor,
          generation: this.generation,
        }, this.controller.signal);
        if (answer.generation !== this.generation) {
          this.generation = answer.generation;
          this.cursor = 0;
        }
        for (const message of answer.messages) {
          try {
            if (await this.prepare(message)) this.listener?.(message);
          } catch (error) {
            // One unparseable or untranslatable message must not stall the
            // stream or replay the batch forever.
            console.warn("amirreza-sidebar-editor: dropped an LSP message", error);
          }
        }
        this.cursor = answer.cursor;
      } catch (error) {
        if (this.stopped || (error instanceof DOMException && error.name === "AbortError")) return;
        setLspStatus(this.key, { phase: "error", message: messageOf(error) });
        await new Promise((resolve) => { setTimeout(resolve, 500); });
      }
    }
  }

  /** Track status and translate locations before Monaco's bridge sees them. */
  private async prepare(raw: unknown): Promise<boolean> {
    const message = raw as {
      readonly id?: string | number | null;
      readonly method?: string;
      readonly result?: unknown;
      readonly error?: { readonly message?: unknown };
      readonly params?: unknown;
    } | undefined;
    if (message === undefined) return false;
    if (message.method === undefined && message.id !== undefined && message.id !== null) {
      const method = this.pendingMethods.get(message.id);
      this.pendingMethods.delete(message.id);
      if (message.id === this.initializeId) {
        this.initializeId = undefined;
        if (message.error !== undefined) {
          setLspStatus(this.key, { phase: "error", message: typeof message.error.message === "string" ? message.error.message : "The language server did not start." });
        } else {
          setLspStatus(this.key, { phase: "ready", message: undefined });
        }
      }
      if (message.error === undefined && method !== undefined && LOCATION_METHODS.has(method)) {
        await preopenModels(locationsFrom(message.result));
      }
      return true;
    }
    if (message.id !== undefined && message.id !== null && message.method !== undefined) {
      if (message.method === "workspace/applyEdit") await preopenModels(editUris(message.params));
      return true;
    }
    if (message.method === "textDocument/publishDiagnostics") {
      // Monaco's bridge needs a managed model to translate the URI; a diagnostic
      // for a file that was never opened would throw and poison the batch.
      const uri = (message.params as { uri?: unknown } | undefined)?.uri;
      return typeof uri !== "string" || findModel(uri) !== undefined;
    }
    if (message.method === "window/showMessage") {
      const params = message.params as { readonly type?: number; readonly message?: unknown } | undefined;
      if (params?.type === 1) setLspStatus(this.key, { phase: "error", message: typeof params.message === "string" ? params.message : undefined });
    }
    return true;
  }
}

/** Point every open editor at the Session's current worktree. */
export function activateSession(sessionId: string, root: string): void {
  active = { sessionId, root };
  for (const transport of transports.values()) transport.setSession(active);
}

/** Create the Monaco LSP client for one server family on first use. */
export function ensureLsp(key: string): void {
  if (active === undefined) return;
  if (clients.has(key)) return;
  const transport = new HostLspTransport(key);
  transport.setSession(active);
  transports.set(key, transport);
  clients.set(key, new monaco.lsp.MonacoLspClient(transport as never));
}

/** Stop every language server transport. */
export function disposeLsp(): void {
  for (const transport of transports.values()) transport.dispose();
  for (const key of transports.keys()) clearLspStatus(key);
  transports.clear();
  clients.clear();
  active = undefined;
  disposePrefetched();
}
