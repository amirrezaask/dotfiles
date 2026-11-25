import assert from "node:assert/strict";
import { test } from "node:test";
import {
  DEFAULT_COLUMN_ORDER,
  DEFAULT_DRAWER_WIDTH,
  applyColumnOrder,
  buildBoard,
  clampDrawerWidth,
  columnOf,
  normalizeColumnOrder,
  projectTitleForSession,
  projectTitleOf,
  readStoredColumnOrder,
  readStoredDrawerWidth,
  recordedBranch,
  reorderColumn,
  threadActivity,
  threadAge,
  workspaceMark,
  workspaceOwners,
  type SessionList,
  type SessionSummary,
  type WorkspaceList,
} from "./board.ts";

function session(id: string, updatedAt: number, cwd = "/dev/kanban"): SessionSummary {
  return { id, displayTitle: id, cwd, blank: false, updatedAt, retainedBy: {} };
}

const workspaces: WorkspaceList = {
  phase: "ready",
  items: [
    { workspaceId: "workbench", title: "Workbench", sessionIds: ["Build API", "Sidebar", "Archived"] },
    { workspaceId: "preview", title: "Preview", sessionIds: ["Docs"] },
  ],
  archivedSessionIds: ["Archived"],
};

const rows = [
  session("Build API", 1),
  session("Sidebar", 2),
  session("Archived", 3),
  session("Other project", 4),
  { ...session("Child", 5), origin: "subagent" },
  { ...session("Empty", 6), blank: true },
  { ...session("New thread", 7, "/dev/preview"), blank: true, retainedBy: { mainView: 1 } },
  { ...session("Docs", 8) },
];

const sessions: SessionList = {
  phase: "ready",
  ids: rows.map((row) => row.id),
  byId: Object.fromEntries(rows.map((row) => [row.id, row])),
};

test("puts archived and pending work in their own columns", () => {
  const idle = session("Idle", 1);

  assert.equal(columnOf(idle, undefined, false), "idle");
  assert.equal(columnOf({ ...idle, running: true }, undefined, false), "running");
  assert.equal(
    columnOf(idle, { running: true, completionUnread: false }, false),
    "running",
  );
  assert.equal(
    columnOf({ ...idle, running: true }, { running: true, pendingInteraction: { kind: "approval" }, completionUnread: false }, false),
    "input",
  );
  assert.equal(
    columnOf(idle, { running: true, pendingInteraction: { kind: "question" }, completionUnread: false }, true),
    "archived",
  );
});

test("builds every workspace's threads, including unfiled folders, in four ordered columns", () => {
  const board = buildBoard(workspaces, sessions, new Map(), "");

  assert.deepEqual(
    board.map((column) => [column.id, ...column.cards.map((card) => card.session.id)]),
    [
      ["input"],
      ["running"],
      ["idle", "Docs", "New thread", "Other project", "Sidebar", "Build API"],
      ["archived", "Archived"],
    ],
  );
  assert.deepEqual(
    board.flatMap((column) => column.cards.map((card) => [card.session.id, card.project])),
    [
      ["Docs", "Preview"],
      ["New thread", "preview"],
      ["Other project", "kanban"],
      ["Sidebar", "Workbench"],
      ["Build API", "Workbench"],
      ["Archived", "Workbench"],
    ],
  );
});

test("applies search across thread, project, and checkout path", () => {
  const board = buildBoard(workspaces, sessions, new Map(), "workbench api");

  assert.deepEqual(
    board.flatMap((column) => column.cards.map((card) => card.session.id)),
    ["Build API"],
  );
  assert.deepEqual(
    buildBoard(workspaces, sessions, new Map(), "preview").flatMap((column) =>
      column.cards.map((card) => card.session.id),
    ),
    ["Docs", "New thread"],
  );
  assert.deepEqual(
    buildBoard(workspaces, sessions, new Map(), "no match"),
    [
      { id: "input", title: "Needs input", empty: "Nothing waiting", cards: [] },
      { id: "running", title: "Running", empty: "Nothing running", cards: [] },
      { id: "idle", title: "Idle", empty: "No idle threads", cards: [] },
      { id: "archived", title: "Archived", empty: "No archived threads", cards: [] },
    ],
  );
});

test("sorts cards newest first inside a column", () => {
  const older = { ...session("Older", 10), running: true };
  const newer = { ...session("Newer", 20), running: true };
  const list: SessionList = {
    phase: "ready",
    ids: ["Older", "Newer"],
    byId: { Older: older, Newer: newer },
  };
  const running = buildBoard(
    { phase: "ready", items: [], archivedSessionIds: [] },
    list,
    new Map(),
    "",
  ).find((column) => column.id === "running");

  assert.deepEqual(
    running?.cards.map((card) => card.session.id),
    ["Newer", "Older"],
  );
});

test("names a thread by its workspace, then by its folder", () => {
  const owners = workspaceOwners(workspaces);
  const filed = sessions.byId["Build API"]!;
  const unfiled = sessions.byId["Other project"]!;
  const noPath = { ...session("Nowhere", 1), cwd: undefined };

  assert.equal(projectTitleOf(filed, owners), "Workbench");
  assert.equal(projectTitleOf(unfiled, owners), "kanban");
  assert.equal(projectTitleOf(noPath, owners), "Other threads");
  assert.equal(projectTitleForSession(workspaces, sessions, "Docs"), "Preview");
  assert.equal(projectTitleForSession(workspaces, sessions, "missing"), "Thread");
});

test("normalizes and reorders the column order", () => {
  assert.deepEqual(normalizeColumnOrder(undefined), [...DEFAULT_COLUMN_ORDER]);
  assert.deepEqual(normalizeColumnOrder(["idle", "input", "running", "archived"]), [
    "idle",
    "input",
    "running",
    "archived",
  ]);
  assert.deepEqual(normalizeColumnOrder(["idle", "input"]), [...DEFAULT_COLUMN_ORDER]);
  assert.deepEqual(normalizeColumnOrder(["idle", "input", "running", "running"]), [
    ...DEFAULT_COLUMN_ORDER,
  ]);

  assert.deepEqual(reorderColumn(DEFAULT_COLUMN_ORDER, "input", "archived"), [
    "running",
    "idle",
    "input",
    "archived",
  ]);
  assert.deepEqual(reorderColumn(DEFAULT_COLUMN_ORDER, "archived", "running"), [
    "input",
    "archived",
    "running",
    "idle",
  ]);
  assert.deepEqual(reorderColumn(DEFAULT_COLUMN_ORDER, "input", "input"), [
    ...DEFAULT_COLUMN_ORDER,
  ]);
});

test("applies the saved column order to the board", () => {
  const board = buildBoard(workspaces, sessions, new Map(), "");
  const ordered = applyColumnOrder(board, ["archived", "idle", "running", "input"]);

  assert.deepEqual(
    ordered.map((column) => column.id),
    ["archived", "idle", "running", "input"],
  );
});

test("clamps the drawer width to the viewport and remembers the default", () => {
  assert.equal(clampDrawerWidth(200, 1400), 360);
  assert.equal(clampDrawerWidth(760, 1400), 760);
  assert.equal(clampDrawerWidth(1200, 1400), 1100);
  assert.equal(clampDrawerWidth(1000, 800), 768);
  assert.equal(readStoredDrawerWidth(1400), DEFAULT_DRAWER_WIDTH);
  assert.deepEqual(readStoredColumnOrder(), [...DEFAULT_COLUMN_ORDER]);
});

test("prefers pending activity to running or unread completion", () => {
  const row = { ...session("Active", 1), running: true };

  assert.equal(
    threadActivity(row, {
      running: true,
      pendingInteraction: { kind: "plan-review" },
      completionUnread: true,
    })?.label,
    "Review",
  );
  assert.equal(threadActivity(row, undefined)?.label, "Running");
  assert.equal(threadActivity(session("Idle", 1), { running: false, completionUnread: true })?.label, "Finished");
  assert.equal(threadActivity(session("Idle", 1), { running: false, completionUnread: false }), undefined);
});

test("formats ages and workspace marks the same way the sidebar does", () => {
  const now = 4 * 1440 * 60_000;

  assert.equal(threadAge(now + 4_000, now), "Now");
  assert.equal(threadAge(now - 24 * 60_000, now), "24m");
  assert.equal(threadAge(now - 120 * 60_000, now), "2h");
  assert.equal(threadAge(now - 1440 * 60_000, now), "1d");

  const mark = workspaceMark("harbor-api");

  assert.equal(mark.initials, "HA");
  assert.equal(workspaceMark("harbor-api").tone, mark.tone);
  assert.equal(workspaceMark("harbor").initials, "HA");
});

test("only shows a recorded branch for the thread's own checkout", () => {
  const row = session("Sidebar", 1);
  const worktree = [
    { worktree: { path: "/other", branch: "feat-other" } },
    { worktree: { path: "/dev/kanban", branch: "feat-kanban" } },
  ];

  assert.equal(recordedBranch(row), undefined);
  assert.equal(recordedBranch({ ...row, projectionValues: { worktree } }), "feat-kanban");
});
