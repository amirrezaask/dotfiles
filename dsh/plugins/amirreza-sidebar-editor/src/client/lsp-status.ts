/** Live language-server state per server family, for the editor status bar. */

/** How far a language server has progressed. */
export type LspPhase = "idle" | "starting" | "ready" | "error";

/** The state one server family is in. */
export interface LspStatus {
  readonly phase: LspPhase;
  readonly message: string | undefined;
}

const IDLE: LspStatus = { phase: "idle", message: undefined };

const statuses = new Map<string, LspStatus>();
const listeners = new Set<() => void>();

/** The current status of one server family. */
export function lspStatusOf(key: string): LspStatus {
  return statuses.get(key) ?? IDLE;
}

/** Subscribe to any server status change. */
export function subscribeLspStatus(listener: () => void): () => void {
  listeners.add(listener);
  return () => { listeners.delete(listener); };
}

/** Replace the status of one server family. */
export function setLspStatus(key: string, patch: Partial<LspStatus>): void {
  const current = lspStatusOf(key);
  const next = { ...current, ...patch };
  if (next.phase === current.phase && next.message === current.message) return;
  statuses.set(key, next);
  for (const listener of listeners) listener();
}

/** Forget one server family's status. */
export function clearLspStatus(key: string): void {
  if (!statuses.delete(key)) return;
  for (const listener of listeners) listener();
}
