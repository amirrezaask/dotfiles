import assert from "node:assert/strict";
import { test } from "node:test";
import {
  activeWorkspaceId,
  buildBoard,
  chooseWorkspace,
  columnOf,
  projectThreadCount,
  recordedBranch,
  threadActivity,
  threadAge,
  workspaceMark,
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

test("builds four ordered columns from one project's visible threads", () => {
  const board = buildBoard(workspaces.items[0]!, sessions, new Map(), ["Archived"], "");

  assert.deepEqual(
    board.map((column) => [column.id, ...column.cards.map((card) => card.session.id)]),
    [
      ["input"],
      ["running"],
      ["idle", "Sidebar", "Build API"],
      ["archived", "Archived"],
    ],
  );
});

test("applies search across thread, project, and checkout path without dropping columns", () => {
  const board = buildBoard(workspaces.items[0]!, sessions, new Map(), ["Archived"], "workbench api");

  assert.deepEqual(
    board.map((column) => [column.id, column.cards.length]),
    [
      ["input", 0],
      ["running", 0],
      ["idle", 1],
      ["archived", 0],
    ],
  );
  assert.deepEqual(
    board.flatMap((column) => column.cards.map((card) => card.session.id)),
    ["Build API"],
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
  const project = { workspaceId: "p", title: "P", sessionIds: ["Older", "Newer"] };
  const running = buildBoard(project, list, new Map(), [], "").find(
    (column) => column.id === "running",
  );

  assert.deepEqual(
    running?.cards.map((card) => card.session.id),
    ["Newer", "Older"],
  );
});

test("picks the stored project, then the active project, then the first", () => {
  assert.equal(chooseWorkspace(workspaces, "preview", sessions), "preview");
  assert.equal(
    activeWorkspaceId(
      workspaces,
      {
        phase: "ready",
        ids: ["Unfiled", "Docs", "Build API"],
        byId: {
          Unfiled: session("Unfiled", 10),
          Docs: session("Docs", 11),
          "Build API": { ...session("Build API", 12), retainedBy: { mainView: 1 } },
        },
      },
    ),
    "workbench",
  );
  assert.equal(chooseWorkspace(workspaces, "missing", sessions), "workbench");
  assert.equal(chooseWorkspace({ ...workspaces, items: [] }, "preview", sessions), "preview");
  assert.equal(chooseWorkspace({ ...workspaces, items: [] }, undefined, sessions), undefined);
});

test("counts the threads a project actually shows", () => {
  assert.equal(projectThreadCount(workspaces.items[0]!, sessions), 3);

  const drafts: SessionList = {
    phase: "ready",
    ids: ["Draft"],
    byId: { Draft: { ...session("Draft", 1), blank: true } },
  };

  assert.equal(
    projectThreadCount({ workspaceId: "p", title: "P", sessionIds: ["Draft"] }, drafts),
    0,
  );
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
