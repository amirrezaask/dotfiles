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

export type BoardCard = {
  session: SessionSummary;
  status: SessionStatus | undefined;
  column: ColumnId;
  archived: boolean;
};

export type BoardColumn = ColumnDefinition & { cards: BoardCard[] };

export type Activity = {
  label: string;
  tone: "warning" | "running" | "finished";
};

const PROJECT_KEY = "amirreza-kanban.project";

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

export function buildBoard(
  workspace: WorkspaceView,
  sessions: SessionList,
  statuses: ReadonlyMap<string, SessionStatus>,
  archivedSessionIds: readonly string[],
  query: string,
): BoardColumn[] {
  const archived = new Set(archivedSessionIds);
  const terms = searchTerms(query);
  const cards: BoardCard[] = [];

  for (const id of workspace.sessionIds) {
    const session = sessions.byId[id];

    if (session === undefined || session.origin === "subagent") continue;
    if (session.blank && (session.retainedBy.mainView ?? 0) === 0) continue;

    const searchable = `${workspace.title} ${session.displayTitle} ${session.cwd ?? ""}`.toLowerCase();

    if (!terms.every((term) => searchable.includes(term))) continue;

    const status = statuses.get(id);
    const isArchived = archived.has(id);

    cards.push({
      session,
      status,
      column: columnOf(session, status, isArchived),
      archived: isArchived,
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

export function projectThreadCount(workspace: WorkspaceView, sessions: SessionList): number {
  return workspace.sessionIds.reduce((count, id) => {
    const session = sessions.byId[id];

    if (session === undefined || session.origin === "subagent") return count;
    if (session.blank && (session.retainedBy.mainView ?? 0) === 0) return count;

    return count + 1;
  }, 0);
}

export function activeWorkspaceId(
  workspaces: WorkspaceList,
  sessions: SessionList,
): string | undefined {
  const archived = new Set(workspaces.archivedSessionIds);

  for (const id of sessions.ids) {
    const session = sessions.byId[id];

    if (session === undefined || session.origin === "subagent" || archived.has(id)) continue;
    if ((session.retainedBy.mainView ?? 0) === 0) continue;

    const owner = workspaces.items.find((item) => item.sessionIds.includes(id));

    if (owner !== undefined) return owner.workspaceId;
  }

  return undefined;
}

export function chooseWorkspace(
  workspaces: WorkspaceList,
  stored: string | undefined,
  sessions: SessionList,
): string | undefined {
  if (workspaces.items.length === 0) return stored;

  if (stored !== undefined && workspaces.items.some((item) => item.workspaceId === stored))
    return stored;

  return activeWorkspaceId(workspaces, sessions) ?? workspaces.items[0]?.workspaceId;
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

export function readStoredProject(): string | undefined {
  try {
    return globalThis.localStorage?.getItem(PROJECT_KEY) ?? undefined;
  } catch {
    return undefined;
  }
}

export function storeProject(workspaceId: string | undefined): void {
  try {
    if (workspaceId === undefined) globalThis.localStorage?.removeItem(PROJECT_KEY);
    else globalThis.localStorage?.setItem(PROJECT_KEY, workspaceId);
  } catch {
    // A locked-down browser keeps the selection for this page only.
  }
}

function searchTerms(query: string): string[] {
  return query.trim().toLowerCase().split(/\s+/u).filter(Boolean);
}
