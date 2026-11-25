/** Monaco's built-in LSP client wired to the Host's long-poll transport. */
import * as monaco from "monaco-editor";
import { hostRequest } from "./api.ts";

interface PollAnswer {
  readonly generation: number;
  readonly cursor: number;
  readonly messages: readonly unknown[];
}

interface ActiveSession {
  readonly sessionId: string;
  readonly root: string;
}

let active: ActiveSession | undefined;

const transports = new Map<string, HostLspTransport>();
const clients = new Map<string, unknown>();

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
    const session = this.session;
    if (session === undefined) throw new Error("The editor has no active Session.");
    await hostRequest({
      op: "lsp",
      action: "send",
      sessionId: session.sessionId,
      key: this.key,
      message,
    });
  }

  dispose(): void {
    this.stopped = true;
    this.controller.abort();
  }

  private restart(): void {
    if (this.stopped) return;
    this.controller.abort();
    this.controller = new AbortController();
    this.cursor = 0;
    this.generation = -1;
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
        for (const message of answer.messages) this.listener?.(message);
        this.cursor = answer.cursor;
      } catch (error) {
        if (this.stopped || (error instanceof DOMException && error.name === "AbortError")) return;
        await new Promise((resolve) => { setTimeout(resolve, 500); });
      }
    }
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
  transports.clear();
  clients.clear();
  active = undefined;
}