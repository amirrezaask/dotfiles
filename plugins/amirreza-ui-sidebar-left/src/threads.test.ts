import assert from "node:assert/strict";
import { test } from "node:test";
import {
  groupThreads,
  recentlyUpdated,
  recordedBranch,
  threadActivity,
  threadAge,
  workspaceMark,
  type Session,
  type SessionList,
  type WorkspaceList,
} from "./threads.ts";

function session(id: string, updatedAt: number, cwd = "/dev/sidecar"): Session {
  return { id, displayTitle: id, cwd, blank: false, updatedAt, retainedBy: {} };
}

const workspaces: WorkspaceList = {
  phase: "ready",
  items: [{ workspaceId: "dev", title: "Workbench", sessionIds: ["Build API", "Sidebar"] }],
  archivedSessionIds: ["Archived"],
};

const rows = [
  session("Build API", 1),
  session("Sidebar", 2),
  session("Other project", 3),
  session("Archived", 4),
  { ...session("Child", 5), origin: "subagent" },
  { ...session("Empty", 6), blank: true },
  { ...session("New thread", 7, "/dev/preview"), blank: true, retainedBy: { mainView: 1 } },
];

const sessions: SessionList = {
  phase: "ready",
  ids: rows.map((row) => row.id),
  byId: Object.fromEntries(rows.map((row) => [row.id, row])),
};

test("groups workspaces and unfiled folders, showing visible drafts and newest threads first", () => {
  const groups = groupThreads(workspaces, sessions, "");

  assert.deepEqual(
    groups.map((group) => [group.title, ...group.sessions.map((item) => item.id)]),
    [
      ["Workbench", "Sidebar", "Build API"],
      ["sidecar", "Other project"],
      ["preview", "New thread"],
    ],
  );
});

test("keeps empty saved workspaces available for their first thread", () => {
  const empty: SessionList = { phase: "ready", ids: [], byId: {} };
  const groups = groupThreads(workspaces, empty, "");

  assert.equal(groups[0]?.workspaceId, "dev");
  assert.deepEqual(recentlyUpdated(groups), []);
  assert.deepEqual(groupThreads(workspaces, empty, "not a match"), []);
});

test("filters across title and workspace without losing the group", () => {
  assert.deepEqual(
    groupThreads(workspaces, sessions, "WORKBENCH api").flatMap((group) =>
      group.sessions.map((item) => item.id),
    ),
    ["Build API"],
  );
  assert.deepEqual(groupThreads(workspaces, sessions, "no match"), []);
});

test("shows one globally sorted list of the same visible threads, newest first", () => {
  const groups = groupThreads(workspaces, sessions, "");

  assert.deepEqual(
    recentlyUpdated(groups).map((item) => item.id),
    ["New thread", "Other project", "Sidebar", "Build API"],
  );
  assert.deepEqual(
    groups[0]?.sessions.map((item) => item.id),
    ["Sidebar", "Build API"],
  );
  assert.deepEqual(
    recentlyUpdated(groupThreads(workspaces, sessions, "workbench api")).map((item) => item.id),
    ["Build API"],
  );
});

test("formats compact thread ages without showing negative elapsed time", () => {
  const now = 4 * 1440 * 60_000;

  assert.equal(threadAge(now + 4000, now), "Now");
  assert.equal(threadAge(now - 24 * 60_000, now), "24m");
  assert.equal(threadAge(now - 120 * 60_000, now), "2h");
  assert.equal(threadAge(now - 1440 * 60_000, now), "1d");
});

test("makes a short, stable workspace badge", () => {
  const mark = workspaceMark("harbor-api");

  assert.equal(mark.initials, "HA");
  assert.equal(workspaceMark("harbor-api").tone, mark.tone);
  assert.equal(workspaceMark("harbor").initials, "HA");
});

test("prefers pending activity to running or unread completion", () => {
  const row = { ...session("Active", 1), running: true };

  assert.equal(
    threadActivity(row, {
      running: true,
      pendingInteraction: { kind: "approval" },
      completionUnread: true,
    })?.label,
    "Approval",
  );
  assert.equal(threadActivity(row, undefined)?.label, "Running");
  assert.equal(threadActivity(row, { running: false, completionUnread: true })?.label, "Finished");
});

test("only shows a recorded branch for the thread’s own checkout", () => {
  const row = session("Sidebar", 1);

  const worktree = [
    { worktree: { path: "/other", branch: "feat-other" } },
    { worktree: { path: "/dev/sidecar", branch: "feat-sidebar" } },
  ];

  assert.equal(recordedBranch(row), undefined);
  assert.equal(recordedBranch({ ...row, projectionValues: { worktree } }), "feat-sidebar");
});
