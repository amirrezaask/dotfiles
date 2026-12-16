/** Per-file editor status shared by the body and the tab title. */

export interface EditorStatus {
  readonly dirty: boolean;
  readonly saving: boolean;
  readonly error: string | undefined;
  readonly mtimeMs: number | undefined;
}

const EMPTY: EditorStatus = { dirty: false, saving: false, error: undefined, mtimeMs: undefined };

const statuses = new Map<string, EditorStatus>();
const listeners = new Set<() => void>();

/** The status of one file address. */
export function statusOf(address: string): EditorStatus {
  return statuses.get(address) ?? EMPTY;
}

/** Subscribe to status changes. */
export function subscribeStatus(listener: () => void): () => void {
  listeners.add(listener);
  return () => { listeners.delete(listener); };
}

/** Replace the status of one file address. */
export function setStatus(address: string, patch: Partial<EditorStatus>): void {
  const current = statusOf(address);
  const next = { ...current, ...patch };
  if (next.dirty === current.dirty && next.saving === current.saving
    && next.error === current.error && next.mtimeMs === current.mtimeMs) return;
  statuses.set(address, next);
  for (const listener of listeners) listener();
}

/** Forget one file address. */
export function forgetStatus(address: string): void {
  if (!statuses.delete(address)) return;
  for (const listener of listeners) listener();
}
