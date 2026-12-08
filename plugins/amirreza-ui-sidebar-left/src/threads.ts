/**
 * Pure data layer for the Threads sidebar.
 *
 * Nothing here touches React or the client services: the component feeds it
 * the Workspace and Session snapshots and renders the result, which keeps the
 * ordering and attention rules unit-testable.
 */

export type Session = {
  id: string;
  displayTitle: string;
  cwd?: string;
  origin?: string;
  blank: boolean;
  updatedAt: number;
  running?: boolean;
  projectionValues?: { worktree?: readonly { worktree: { path: string; branch: string } }[] };
  retainedBy: { mainView?: number };
};

export type SessionList = {
  phase: "pending" | "ready";
  ids: readonly string[];
  byId: Record<string, Session | undefined>;
};

export type WorkspaceList = {
  phase: "pending" | "ready";
  items: readonly {
    workspaceId: string;
    title: string;
    path?: string;
    sessionIds: readonly string[];
  }[];
  archivedSessionIds: readonly string[];
  pinnedSessionIds?: readonly string[];
};

export type SessionStatus = {
  running?: boolean;
  pendingInteraction?: { kind: string };
  completionUnread: boolean;
};

/** Priority of a row's state, highest first. Pinned is applied separately. */
export type Attention =
  | { rank: 0; tone: "awaiting"; label: string }
  | { rank: 1; tone: "running"; label: "Running" }
  | { rank: 2; tone: "done"; label: "Finished" };

/**
 * The state a row should advertise, or undefined for an idle, read thread.
 * Awaiting states win over running, which wins over an unread completion,
 * because they are the ones that block the user.
 */
export function attentionOf(
  session: Pick<Session, "running">,
  status: SessionStatus | undefined,
): Attention | undefined {
  switch (status?.pendingInteraction?.kind) {
    case "approval":
      return { rank: 0, tone: "awaiting", label: "Approval" };
    case "plan-review":
      return { rank: 0, tone: "awaiting", label: "Review" };
    case "question":
      return { rank: 0, tone: "awaiting", label: "Question" };
  }

  if (status?.running ?? session.running) return { rank: 1, tone: "running", label: "Running" };
  if (status?.completionUnread) return { rank: 2, tone: "done", label: "Finished" };

  return undefined;
}

/** The branch a thread's own checkout records, if the projection lists one. */
export function recordedBranch(session: Session) {
  return session.projectionValues?.worktree?.findLast(
    ({ worktree }) => worktree.path === session.cwd,
  )?.worktree.branch;
}

/** Compact age: Now, 4m, 3h, 2d, then a short date. */
export function threadAge(updatedAt: number, now: number) {
  const minutes = Math.floor((now - updatedAt) / 60_000);

  if (minutes < 1) return "Now";
  if (minutes < 60) return `${minutes}m`;
  if (minutes < 1_440) return `${Math.floor(minutes / 60)}h`;
  if (minutes < 20_160) return `${Math.floor(minutes / 1_440)}d`;

  return new Date(updatedAt).toLocaleDateString(undefined, { month: "short", day: "numeric" });
}

export type Group = {
  id: string;
  title: string;
  path?: string;
  workspaceId?: string;
  sessions: Session[];
};

export type RowState = {
  /** Highest attention rank in the group, or undefined when every row is idle. */
  attention?: Attention;
  running: number;
  awaiting: number;
  unread: number;
};

export type SortContext = {
  statuses: ReadonlyMap<string, SessionStatus>;
  pinned: readonly string[];
};

function attentionRank(session: Session, context: SortContext) {
  return attentionOf(session, context.statuses.get(session.id))?.rank ?? 3;
}

/**
 * Row order inside one group: pinned first (by pin order), then attention rank,
 * then most recently updated. Sorting is stable, so equal rows keep source order.
 */
export function compareSessions(a: Session, b: Session, context: SortContext) {
  const pinA = context.pinned.indexOf(a.id);
  const pinB = context.pinned.indexOf(b.id);
  const pinnedA = pinA === -1 ? Number.POSITIVE_INFINITY : pinA;
  const pinnedB = pinB === -1 ? Number.POSITIVE_INFINITY : pinB;

  if (pinnedA !== pinnedB) return pinnedA - pinnedB;

  const rank = attentionRank(a, context) - attentionRank(b, context);
  if (rank !== 0) return rank;

  return b.updatedAt - a.updatedAt;
}

/** Count the states a group header summarises. */
export function groupState(sessions: readonly Session[], context: SortContext): RowState {
  const state: RowState = { running: 0, awaiting: 0, unread: 0 };
  let best: Attention | undefined;
  const order = { awaiting: 0, running: 1, done: 2 } as const;

  for (const session of sessions) {
    const attention = attentionOf(session, context.statuses.get(session.id));
    if (attention === undefined) continue;

    if (attention.tone === "awaiting") state.awaiting += 1;
    else if (attention.tone === "running") state.running += 1;
    else state.unread += 1;

    if (best === undefined || order[attention.tone] < order[best.tone]) best = attention;
  }

  state.attention = best;
  return state;
}

export type ViewOptions = {
  query: string;
  /** Flat "recently updated" list instead of Workspace groups. */
  flat: boolean;
  /** Include archived threads in the result set. */
  showArchived: boolean;
  statuses: ReadonlyMap<string, SessionStatus>;
  pinned: readonly string[];
};

/** A thread matches when every whitespace-separated term appears in its title, project or path. */
function matches(session: Session, group: Group, terms: readonly string[]) {
  if (terms.length === 0) return true;
  const haystack = `${group.title} ${group.path ?? ""} ${session.displayTitle} ${recordedBranch(session) ?? ""}`
    .toLowerCase();
  return terms.every((term) => haystack.includes(term));
}

/**
 * Build the view: Workspace groups (or one flat list) of the visible threads,
 * each sorted by pin -> attention -> recency. Empty saved workspaces survive so
 * the first thread has a home; pseudo-groups are derived from thread cwd when a
 * thread is not a member of a saved workspace.
 */
export function buildView(workspaces: WorkspaceList, sessions: SessionList, options: ViewOptions) {
  const context: SortContext = { statuses: options.statuses, pinned: options.pinned };
  const archived = new Set(workspaces.archivedSessionIds);
  const terms = options.query.trim().toLowerCase().split(/\s+/u).filter(Boolean);
  const groups = new Map<string, Group>();
  const membership = new Map<string, Group>();

  for (const workspace of workspaces.items) {
    const group: Group = {
      id: `workspace:${workspace.workspaceId}`,
      workspaceId: workspace.workspaceId,
      title: workspace.title,
      path: workspace.path,
      sessions: [],
    };
    for (const id of workspace.sessionIds) membership.set(id, group);
    groups.set(group.id, group);
  }

  for (const id of sessions.ids) {
    const session = sessions.byId[id];
    if (!session || session.origin === "subagent") continue;

    const isArchived = archived.has(id);
    if (isArchived && !options.showArchived) continue;
    if (session.blank && !session.retainedBy.mainView && !isArchived) continue;

    const path = session.cwd;
    const fallbackKey = `folder:${path ?? ""}`;
    const group = membership.get(id) ?? groups.get(fallbackKey) ?? {
      id: fallbackKey,
      title: path?.split(/[/\\]/u).filter(Boolean).at(-1) ?? "Other threads",
      path,
      sessions: [],
    };

    if (!matches(session, group, terms)) continue;

    group.sessions.push(session);
    groups.set(group.id, group);
  }

  const result = [...groups.values()].flatMap((group) => {
    // Keep an empty saved Workspace only while browsing by Workspace without a query.
    if (group.sessions.length === 0 && (group.workspaceId === undefined || terms.length > 0 || options.flat)) {
      return [];
    }
    group.sessions.sort((a, b) => compareSessions(a, b, context));
    return [group];
  });

  if (options.flat) {
    // Flat view is one ordered list across every Workspace.
    const all = result.flatMap((group) => group.sessions);
    all.sort((a, b) => compareSessions(a, b, context));
    return [{ id: "flat", title: "Recently updated", sessions: all }];
  }

  return result;
}

/** The threads a group shows before "Show more", and whether more remain. */
export function windowGroup(sessions: readonly Session[], limit: number) {
  if (limit >= sessions.length) return { visible: sessions, hidden: 0 };
  return { visible: sessions.slice(0, limit), hidden: sessions.length - limit };
}

/** Total threads the given view places on screen. */
export function countThreads(groups: readonly Group[]) {
  return groups.reduce((total, group) => total + group.sessions.length, 0);
}
