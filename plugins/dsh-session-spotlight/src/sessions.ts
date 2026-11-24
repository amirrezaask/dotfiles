export type Session = {
  id: string;
  displayTitle: string;
  cwd?: string;
  origin?: "subagent";
  blank: boolean;
  updatedAt: number;
  retainedBy: { mainView?: number };
};

export type SessionList = {
  ids: readonly string[];
  byId: Record<string, Session | undefined>;
  phase: "pending" | "ready";
};

export type WorkspaceList = {
  items: readonly { readonly title: string; readonly sessionIds: readonly string[] }[];
  archivedSessionIds: readonly string[];
  phase: "pending" | "ready";
};

export type SessionRow = { id: string; title: string; workspace: string; current: boolean };

export function recentSessions(sessions: SessionList, workspaces: WorkspaceList): SessionRow[] {
  const archived = new Set(workspaces.archivedSessionIds);
  const workspaceNames = new Map<string, string>();

  for (const workspace of workspaces.items) {
    for (const id of workspace.sessionIds) workspaceNames.set(id, workspace.title);
  }

  return sessions.ids
    .flatMap((id) => {
      const session = sessions.byId[id];

      if (!session || archived.has(id) || session.origin === "subagent") return [];
      const current = (session.retainedBy.mainView ?? 0) > 0;

      if (session.blank && !current) return [];

      return [
        {
          id,
          title: session.displayTitle,
          workspace:
            workspaceNames.get(id) || session.cwd?.split(/[/\\]/).filter(Boolean).at(-1) || "",
          updatedAt: session.updatedAt,
          current,
        },
      ];
    })
    .sort((a, b) => Number(a.current) - Number(b.current) || b.updatedAt - a.updatedAt);
}

export function searchSessions(rows: SessionRow[], query: string): SessionRow[] {
  const terms = query.trim().toLowerCase().split(/\s+/u).filter(Boolean);

  if (!terms.length) return rows;

  return rows.filter((row) => {
    const text = `${row.title} ${row.workspace}`.toLowerCase();

    return terms.every((term) => text.includes(term));
  });
}
