/** Board state derived from the same workspace and session snapshots the sidebar uses. */

export type SessionSummary = {
  id: string;
  displayTitle: string;
  cwd?: string;
  origin?: string;
  blank: boolean;
  updatedAt: number;
  running?: boolean;
  projectionValues?: {
    worktree?: readonly { worktree: { path: string; branch: string } }[];
  };
  retainedBy: Readonly<Partial<Record<string, number>>>;
};

export type SessionList = {
  phase: "pending" | "ready";
  ids: readonly string[];
  byId: Readonly<Record<string, SessionSummary | undefined>>;
};

export type WorkspaceView = {
  workspaceId: string;
  title: string;
  sessionIds: readonly string[];
};

export type WorkspaceList = {
  phase: "pending" | "ready";
  items: readonly WorkspaceView[];
  archivedSessionIds: readonly string[];
  state?: "idle" | "loading" | "error";
  error?: { message?: string } | null;
};

export type SessionStatus = {
  running?: boolean;
  pendingInteraction?: { kind: string } | undefined;
  completionUnread: boolean;
};

export type ColumnId = "input" | "running" | "idle" | "archived";

export type ColumnDefinition = {
  id: ColumnId;
  title: string;
  empty: string;
};

export const COLUMNS: readonly ColumnDefinition[] = [
  { id: "input", title: "Needs input", empty: "Nothing waiting" },
  { id: "running", title: "Running", empty: "Nothing running" },
  { id: "idle", title: "Idle", empty: "No idle threads" },
  { id: "archived", title: "Archived", empty: "No archived threads" },
];

export const DEFAULT_COLUMN_ORDER: readonly ColumnId[] = COLUMNS.map(({ id }) => id);

export type BoardCard = {
  session: SessionSummary;
  status: SessionStatus | undefined;
  column: ColumnId;
  archived: boolean;
  /** Workspace title, or the thread's folder when it belongs to no workspace. */
  project: string;
};

export type BoardColumn = ColumnDefinition & { cards: BoardCard[] };

export type Activity = {
  label: string;
  tone: "warning" | "running" | "finished";
};

export const DRAWER_MIN_WIDTH = 360;
export const DRAWER_MAX_WIDTH = 1100;
export const DEFAULT_DRAWER_WIDTH = 760;

const COLUMN_ORDER_KEY = "amirreza-kanban.columns";
const DRAWER_WIDTH_KEY = "amirreza-kanban.drawerWidth";

export function columnOf(
  session: SessionSummary,
  status: SessionStatus | undefined,
  archived: boolean,
): ColumnId {
  if (archived) return "archived";

  if (status?.pendingInteraction !== undefined) return "input";

  if (status?.running === true || (status?.running === undefined && session.running === true))
    return "running";

  return "idle";
}

export function workspaceOwners(workspaces: WorkspaceList): Map<string, WorkspaceView> {
  const owners = new Map<string, WorkspaceView>();

  for (const workspace of workspaces.items) {
    for (const id of workspace.sessionIds) {
      if (!owners.has(id)) owners.set(id, workspace);
    }
  }

  return owners;
}

export function projectTitleOf(
  session: SessionSummary,
  owners: ReadonlyMap<string, WorkspaceView>,
): string {
  const owner = owners.get(session.id);

  if (owner !== undefined) return owner.title;

  const folder = session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1);

  return folder ?? "Other threads";
}

export function projectTitleForSession(
  workspaces: WorkspaceList,
  sessions: SessionList,
  sessionId: string,
): string {
  const session = sessions.byId[sessionId];

  if (session === undefined) return "Thread";

  return projectTitleOf(session, workspaceOwners(workspaces));
}

export function buildBoard(
  workspaces: WorkspaceList,
  sessions: SessionList,
  statuses: ReadonlyMap<string, SessionStatus>,
  query: string,
): BoardColumn[] {
  const archived = new Set(workspaces.archivedSessionIds);
  const owners = workspaceOwners(workspaces);
  const terms = searchTerms(query);
  const cards: BoardCard[] = [];

  for (const id of sessions.ids) {
    const session = sessions.byId[id];

    if (session === undefined || session.origin === "subagent") continue;
    if (session.blank && (session.retainedBy.mainView ?? 0) === 0) continue;

    const project = projectTitleOf(session, owners);
    const searchable = `${project} ${session.displayTitle} ${session.cwd ?? ""}`.toLowerCase();

    if (!terms.every((term) => searchable.includes(term))) continue;

    const status = statuses.get(id);
    const isArchived = archived.has(id);

    cards.push({
      session,
      status,
      column: columnOf(session, status, isArchived),
      archived: isArchived,
      project,
    });
  }

  const byColumn = new Map<ColumnId, BoardCard[]>(COLUMNS.map(({ id }) => [id, []]));

  for (const card of cards) byColumn.get(card.column)?.push(card);

  return COLUMNS.map((column) => ({
    ...column,
    cards: (byColumn.get(column.id) ?? []).sort(
      (left, right) => right.session.updatedAt - left.session.updatedAt,
    ),
  }));
}

export function isColumnOrder(value: readonly string[] | undefined): value is ColumnId[] {
  if (value === undefined || value.length !== COLUMNS.length) return false;

  const ids = new Set(value);

  return ids.size === COLUMNS.length && COLUMNS.every(({ id }) => ids.has(id));
}

export function normalizeColumnOrder(value: readonly string[] | undefined): ColumnId[] {
  return isColumnOrder(value) ? [...value] : [...DEFAULT_COLUMN_ORDER];
}

export function applyColumnOrder(
  columns: readonly BoardColumn[],
  order: readonly ColumnId[],
): BoardColumn[] {
  const byId = new Map(columns.map((column) => [column.id, column]));

  return order.flatMap((id) => {
    const column = byId.get(id);

    return column === undefined ? [] : [column];
  });
}

export function reorderColumn(
  order: readonly ColumnId[],
  source: ColumnId,
  target: ColumnId,
): ColumnId[] {
  const from = order.indexOf(source);
  const to = order.indexOf(target);

  if (from < 0 || to < 0 || from === to) return [...order];

  const next = [...order];

  next.splice(from, 1);

  const targetIndex = next.indexOf(target);

  next.splice(targetIndex, 0, source);

  return next;
}

export function readStoredColumnOrder(): ColumnId[] {
  try {
    const raw = browserStorage()?.getItem(COLUMN_ORDER_KEY);

    if (raw === undefined || raw === null) return [...DEFAULT_COLUMN_ORDER];

    const parsed: unknown = JSON.parse(raw);

    if (!Array.isArray(parsed)) return [...DEFAULT_COLUMN_ORDER];

    return normalizeColumnOrder(
      parsed.filter((value): value is string => typeof value === "string"),
    );
  } catch {
    return [...DEFAULT_COLUMN_ORDER];
  }
}

export function storeColumnOrder(order: readonly ColumnId[]): void {
  try {
    browserStorage()?.setItem(COLUMN_ORDER_KEY, JSON.stringify(order));
  } catch {
    // A locked-down browser keeps the order for this page only.
  }
}

export function drawerMaxWidth(viewport: number): number {
  return Math.max(DRAWER_MIN_WIDTH, Math.min(DRAWER_MAX_WIDTH, viewport * 0.96));
}

export function clampDrawerWidth(width: number, viewport: number): number {
  const max = drawerMaxWidth(viewport);

  return Math.round(Math.min(max, Math.max(DRAWER_MIN_WIDTH, width)));
}

export function readStoredDrawerWidth(viewport: number): number {
  try {
    const raw = browserStorage()?.getItem(DRAWER_WIDTH_KEY);
    const value = raw === undefined || raw === null ? Number.NaN : Number(raw);

    return clampDrawerWidth(Number.isFinite(value) ? value : DEFAULT_DRAWER_WIDTH, viewport);
  } catch {
    return clampDrawerWidth(DEFAULT_DRAWER_WIDTH, viewport);
  }
}

export function storeDrawerWidth(width: number): void {
  try {
    browserStorage()?.setItem(DRAWER_WIDTH_KEY, String(Math.round(width)));
  } catch {
    // A locked-down browser keeps the width for this page only.
  }
}

export function threadActivity(
  session: SessionSummary,
  status: SessionStatus | undefined,
): Activity | undefined {
  switch (status?.pendingInteraction?.kind) {
    case "approval":
      return { label: "Approval", tone: "warning" };
    case "plan-review":
      return { label: "Review", tone: "warning" };
    case "question":
      return { label: "Question", tone: "warning" };
  }

  if (status?.running === true || (status?.running === undefined && session.running === true))
    return { label: "Running", tone: "running" };

  if (status?.completionUnread === true) return { label: "Finished", tone: "finished" };

  return undefined;
}

export function recordedBranch(session: SessionSummary): string | undefined {
  return session.projectionValues?.worktree?.findLast(
    ({ worktree }) => worktree.path === session.cwd,
  )?.worktree.branch;
}

export function threadAge(updatedAt: number, now: number): string {
  const minutes = Math.max(0, Math.floor((now - updatedAt) / 60_000));

  if (minutes < 1) return "Now";
  if (minutes < 60) return `${minutes}m`;
  if (minutes < 1440) return `${Math.floor(minutes / 60)}h`;

  return `${Math.floor(minutes / 1440)}d`;
}

export function workspaceMark(title: string): { initials: string; tone: number } {
  const words = title.match(/[\p{L}\p{N}]+/gu) ?? [];

  const initials =
    words.length > 1
      ? words
          .slice(0, 2)
          .map((word) => Array.from(word)[0])
          .join("")
      : Array.from(words[0] ?? "–")
          .slice(0, 2)
          .join("");

  let tone = 0;

  for (const letter of title) tone = (tone * 31 + (letter.codePointAt(0) ?? 0)) % 4;

  return { initials: initials.toUpperCase(), tone };
}

function browserStorage(): Storage | undefined {
  try {
    return typeof window === "undefined" ? undefined : window.localStorage;
  } catch {
    return undefined;
  }
}

function searchTerms(query: string): string[] {
  return query.trim().toLowerCase().split(/\s+/u).filter(Boolean);
}
