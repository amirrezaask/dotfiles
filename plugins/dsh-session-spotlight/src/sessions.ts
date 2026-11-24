export type Session = {
  id: string;
  displayTitle: string;
  cwd?: string;
  origin?: "subagent";
  blank: boolean;
  updatedAt: number;
  running?: boolean;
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

export type SessionStatus = {
  running?: boolean;
  pendingInteraction?: { kind: string };
  completionUnread: boolean;
};

export type ActivityKey = "approval" | "review" | "question" | "running" | "finished";

export type SessionRow = {
  id: string;
  title: string;
  workspace: string;
  current: boolean;
  updatedAt: number;
  badge: { initials: string; tone: number };
  activity?: { key: ActivityKey; tone: string };
};

export function threadActivity(session: Session, status: SessionStatus | undefined) {
  switch (status?.pendingInteraction?.kind) {
    case "approval":
      return { key: "approval" as const, tone: "warning" };
    case "plan-review":
      return { key: "review" as const, tone: "warning" };
    case "question":
      return { key: "question" as const, tone: "warning" };
  }

  if (status?.running ?? session.running) return { key: "running" as const, tone: "running" };

  if (status?.completionUnread) return { key: "finished" as const, tone: "finished" };

  return undefined;
}

export function threadAge(updatedAt: number, now: number) {
  const minutes = Math.floor((now - updatedAt) / 60_000);

  if (minutes < 1) return "Now";

  if (minutes < 60) return `${minutes}m`;

  if (minutes < 1440) return `${Math.floor(minutes / 60)}h`;

  return `${Math.floor(minutes / 1440)}d`;
}

export function workspaceMark(title: string) {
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

export function recentSessions(
  sessions: SessionList,
  workspaces: WorkspaceList,
  statuses: ReadonlyMap<string, SessionStatus>,
): SessionRow[] {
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

      const workspace =
        workspaceNames.get(id) || session.cwd?.split(/[/\\]/u).filter(Boolean).at(-1) || "";

      const activity = threadActivity(session, statuses.get(id));

      return [
        {
          id,
          title: session.displayTitle,
          workspace,
          updatedAt: session.updatedAt,
          current,
          badge: workspaceMark(workspace),
          activity,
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
