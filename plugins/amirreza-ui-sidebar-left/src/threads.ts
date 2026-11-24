export type Session = {
  id: string;
  displayTitle: string;
  cwd?: string;
  origin?: string;
  blank: boolean;
  updatedAt: number;
  retainedBy: { mainView?: number };
};

export type SessionList = {
  phase: "pending" | "ready";
  ids: readonly string[];
  byId: Record<string, Session | undefined>;
};

export type WorkspaceList = {
  phase: "pending" | "ready";
  items: readonly { id: string; title: string; sessionIds: readonly string[] }[];
  archivedSessionIds: readonly string[];
};

type Group = { id: string; title: string; path?: string; sessions: Session[] };

function newestFirst(a: Session, b: Session) {
  return b.updatedAt - a.updatedAt;
}

export function recentlyUpdated(groups: readonly Group[]) {
  return groups.flatMap((group) => group.sessions).sort(newestFirst);
}

export function groupThreads(workspaces: WorkspaceList, sessions: SessionList, query: string) {
  const groups = new Map<string, Group>();
  const memberships = new Map<string, Group>();
  const archived = new Set(workspaces.archivedSessionIds);
  const terms = query.trim().toLowerCase().split(/\s+/u).filter(Boolean);

  for (const workspace of workspaces.items) {
    const group = { id: `workspace:${workspace.id}`, title: workspace.title, sessions: [] };

    for (const id of workspace.sessionIds) memberships.set(id, group);
    groups.set(group.id, group);
  }

  for (const id of sessions.ids) {
    const session = sessions.byId[id];

    if (!session || archived.has(id) || session.origin === "subagent") continue;

    if (session.blank && !session.retainedBy.mainView) continue;

    const path = session.cwd;
    const fallback = `folder:${path ?? ""}`;

    const group = memberships.get(id) ??
      groups.get(fallback) ?? {
        id: fallback,
        title: path?.split(/[/\\]/u).filter(Boolean).at(-1) ?? "Other threads",
        path,
        sessions: [],
      };

    const searchable = `${group.title} ${path ?? ""} ${session.displayTitle}`.toLowerCase();

    if (!terms.every((term) => searchable.includes(term))) continue;

    group.sessions.push(session);
    groups.set(group.id, group);
  }

  return [...groups.values()].flatMap((group) => {
    if (!group.sessions.length) return [];
    group.sessions.sort(newestFirst);

    return [group];
  });
}
