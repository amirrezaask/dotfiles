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
  items: readonly { workspaceId: string; title: string; sessionIds: readonly string[] }[];
  archivedSessionIds: readonly string[];
};

type Group = {
  id: string;
  title: string;
  path?: string;
  workspaceId?: string;
  sessions: Session[];
};

export type SessionStatus = {
  running?: boolean;
  pendingInteraction?: { kind: string };
  completionUnread: boolean;
};

export function threadActivity(session: Session, status: SessionStatus | undefined) {
  switch (status?.pendingInteraction?.kind) {
    case "approval":
      return { label: "Approval", tone: "warning" };
    case "plan-review":
      return { label: "Review", tone: "warning" };
    case "question":
      return { label: "Question", tone: "warning" };
  }

  if (status?.running ?? session.running) return { label: "Running", tone: "running" };

  if (status?.completionUnread) return { label: "Finished", tone: "finished" };

  return undefined;
}

export function recordedBranch(session: Session) {
  return session.projectionValues?.worktree?.findLast(
    ({ worktree }) => worktree.path === session.cwd,
  )?.worktree.branch;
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
    const group = {
      id: `workspace:${workspace.workspaceId}`,
      workspaceId: workspace.workspaceId,
      title: workspace.title,
      sessions: [],
    };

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
    if (!group.sessions.length && (group.workspaceId === undefined || terms.length)) return [];
    group.sessions.sort(newestFirst);

    return [group];
  });
}
