import assert from "node:assert/strict";
import { test } from "node:test";
import {
  attentionOf,
  buildView,
  compareSessions,
  countThreads,
  groupState,
  recordedBranch,
  threadAge,
  windowGroup,
  type Session,
  type SessionList,
  type SessionStatus,
  type WorkspaceList,
} from "./threads.ts";

const noStatus = new Map<string, SessionStatus>();

function session(id: string, updatedAt: number, extra: Partial<Session> = {}): Session {
  return {
    id,
    displayTitle: id,
    cwd: "/repo/" + id,
    blank: false,
    updatedAt,
    retainedBy: {},
    ...extra,
  };
}

function list(sessions: Session[]): SessionList {
  return {
    phase: "ready",
    ids: sessions.map((s) => s.id),
    byId: Object.fromEntries(sessions.map((s) => [s.id, s])),
  };
}

function workspaces(items: { id: string; title: string; ids: string[] }[]): WorkspaceList {
  return {
    phase: "ready",
    items: items.map((item) => ({
      workspaceId: item.id,
      title: item.title,
      path: "/repo/" + item.id,
      sessionIds: item.ids,
    })),
    archivedSessionIds: [],
    pinnedSessionIds: [],
  };
}

test("attention ranks awaiting above running above unread", () => {
  assert.equal(attentionOf({ running: true }, { pendingInteraction: { kind: "approval" }, completionUnread: true })?.tone, "awaiting");
  assert.equal(attentionOf({ running: true }, { running: true, completionUnread: true })?.tone, "running");
  assert.equal(attentionOf({}, { completionUnread: true })?.tone, "done");
  assert.equal(attentionOf({}, { completionUnread: false }), undefined);
});

test("sessions sort pinned first, then by attention, then recency", () => {
  const statuses = new Map<string, SessionStatus>([
    ["wait", { pendingInteraction: { kind: "question" }, completionUnread: false }],
    ["run", { running: true, completionUnread: false }],
  ]);
  const context = { statuses, pinned: ["pinned"] };
  const rows = [
    session("idle-new", 500),
    session("idle-old", 100),
    session("run", 50),
    session("wait", 10),
    session("pinned", 1),
  ];
  const sorted = [...rows].sort((a, b) => compareSessions(a, b, context)).map((s) => s.id);
  assert.deepEqual(sorted, ["pinned", "wait", "run", "idle-new", "idle-old"]);
});

test("buildView groups by workspace, keeps empty saved workspaces, files unknown folders as their own group", () => {
  const view = buildView(
    workspaces([
      { id: "a", title: "Alpha", ids: ["s1"] },
      { id: "b", title: "Empty", ids: [] },
    ]),
    list([session("s1", 10), session("orphan", 20)]),
    { query: "", flat: false, showArchived: false, statuses: noStatus, pinned: [] },
  );
  assert.deepEqual(view.map((group) => group.title), ["Alpha", "Empty", "orphan"]);
  assert.equal(view[0]?.sessions[0]?.id, "s1");
});

test("buildView filters by title, project and branch across every term", () => {
  const dataset = list([
    session("one", 10, { displayTitle: "Fix login", projectionValues: { worktree: [{ worktree: { path: "/repo/one", branch: "feat-auth" } }] } }),
    session("two", 20, { displayTitle: "Write docs" }),
  ]);
  const view = buildView(workspaces([{ id: "one", title: "Alpha", ids: ["one", "two"] }]), dataset, {
    query: "auth login",
    flat: false,
    showArchived: false,
    statuses: noStatus,
    pinned: [],
  });
  assert.deepEqual(view.flatMap((group) => group.sessions.map((s) => s.id)), ["one"]);
});

test("archived threads stay hidden unless asked for", () => {
  const base: WorkspaceList = {
    phase: "ready",
    items: [{ workspaceId: "a", title: "Alpha", path: "/repo/a", sessionIds: ["s1"] }],
    archivedSessionIds: ["s1"],
    pinnedSessionIds: [],
  };
  const hidden = buildView(base, list([session("s1", 10)]), {
    query: "", flat: false, showArchived: false, statuses: noStatus, pinned: [],
  });
  assert.equal(countThreads(hidden), 0);
  const shown = buildView(base, list([session("s1", 10)]), {
    query: "", flat: false, showArchived: true, statuses: noStatus, pinned: [],
  });
  assert.equal(countThreads(shown), 1);
});

test("flat view returns one list of every visible thread", () => {
  const view = buildView(
    workspaces([{ id: "a", title: "Alpha", ids: ["s1"] }, { id: "b", title: "Beta", ids: ["s2"] }]),
    list([session("s1", 10), session("s2", 20)]),
    { query: "", flat: true, showArchived: false, statuses: noStatus, pinned: [] },
  );
  assert.equal(view.length, 1);
  assert.deepEqual(view[0]?.sessions.map((s) => s.id), ["s2", "s1"]);
});

test("groupState counts waiting, running and unread with the highest tone", () => {
  const statuses = new Map<string, SessionStatus>([
    ["a", { pendingInteraction: { kind: "approval" }, completionUnread: false }],
    ["b", { running: true, completionUnread: false }],
    ["c", { completionUnread: true }],
  ]);
  const state = groupState([session("a", 1), session("b", 2), session("c", 3), session("d", 4)], { statuses, pinned: [] });
  assert.deepEqual({ awaiting: state.awaiting, running: state.running, unread: state.unread }, { awaiting: 1, running: 1, unread: 1 });
  assert.equal(state.attention?.tone, "awaiting");
});

test("windowGroup reveals a bounded first page", () => {
  const rows = [session("a", 1), session("b", 2), session("c", 3)];
  assert.deepEqual(windowGroup(rows, 2), { visible: rows.slice(0, 2), hidden: 1 });
  assert.deepEqual(windowGroup(rows, 5), { visible: rows, hidden: 0 });
});

test("threadAge formats compact ages and never goes negative", () => {
  const now = 10_000_000;
  assert.equal(threadAge(now, now), "Now");
  assert.equal(threadAge(now - 5 * 60_000, now), "5m");
  assert.equal(threadAge(now - 3 * 3_600_000, now), "3h");
  assert.equal(threadAge(now - 2 * 86_400_000, now), "2d");
  assert.equal(threadAge(now + 60_000, now), "Now");
});

test("recordedBranch only trusts the thread's own checkout", () => {
  const value = session("x", 1, {
    projectionValues: {
      worktree: [
        { worktree: { path: "/repo/other", branch: "wrong" } },
        { worktree: { path: "/repo/x", branch: "right" } },
      ],
    },
  });
  assert.equal(recordedBranch(value), "right");
});
