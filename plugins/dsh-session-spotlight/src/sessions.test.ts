import assert from "node:assert/strict";
import { test } from "node:test";
import type { Session, SessionStatus } from "./sessions.ts";
import {
  recentSessions,
  searchSessions,
  threadActivity,
  threadAge,
  workspaceMark,
} from "./sessions.ts";

const current = {
  id: "current",
  displayTitle: "Draft",
  blank: true,
  updatedAt: 90,
  retainedBy: { mainView: 1 },
} satisfies Session;

const old = {
  id: "old",
  displayTitle: "Triage notes",
  blank: false,
  updatedAt: 20,
  retainedBy: {},
  cwd: "C:\\dev\\triage",
} satisfies Session;

const last = {
  id: "last",
  displayTitle: "Fix login",
  blank: false,
  updatedAt: 40,
  retainedBy: {},
} satisfies Session;

const blank = { ...current, id: "blank", retainedBy: {} };
const archived = { ...last, id: "archived" };
const subagent = { ...last, id: "subagent", origin: "subagent" } satisfies Session;

const running: ReadonlyMap<string, SessionStatus> = new Map([
  [last.id, { running: true, completionUnread: false }],
]);

function rows(statuses: ReadonlyMap<string, SessionStatus> = new Map()) {
  return recentSessions(
    {
      phase: "ready",
      ids: [old.id, current.id, last.id, archived.id, blank.id, subagent.id],
      byId: { old, current, last, archived, blank, subagent },
    },
    {
      phase: "ready",
      items: [{ title: "Payments", sessionIds: [last.id] }],
      archivedSessionIds: [archived.id],
    },
    statuses,
  );
}

test("orders eligible sessions by recency, leaving the current session last", () => {
  const results = rows();
  assert.deepEqual(
    results.map((row) => row.id),
    [last.id, old.id, current.id],
  );
  assert.deepEqual(
    results.map((row) => row.current),
    [false, false, true],
  );
});

test("matches every term across the title and workspace, ignoring case", () => {
  const results = rows();
  assert.deepEqual(
    searchSessions(results, "  PayMents LOGIN ").map((row) => row.id),
    [last.id],
  );
  assert.deepEqual(
    searchSessions(results, "triage").map((row) => row.workspace),
    ["triage"],
  );
  assert.deepEqual(searchSessions(results, "payments missing"), []);
  assert.equal(searchSessions(results, "  "), results);
});

test("shows the project mark and live status on each card row", () => {
  const results = rows(running);

  assert.deepEqual(results.find((row) => row.id === last.id)?.badge, workspaceMark("Payments"));
  assert.deepEqual(results.find((row) => row.id === last.id)?.activity, {
    key: "running",
    tone: "running",
  });
  assert.equal(results.find((row) => row.id === old.id)?.activity, undefined);
});

test("prefers a pending interaction to running or unread completion", () => {
  assert.deepEqual(
    threadActivity(last, {
      running: true,
      pendingInteraction: { kind: "approval" },
      completionUnread: true,
    }),
    { key: "approval", tone: "warning" },
  );
  assert.deepEqual(threadActivity(last, undefined), undefined);
  assert.deepEqual(threadActivity({ ...last, running: true }, undefined), {
    key: "running",
    tone: "running",
  });
  assert.deepEqual(threadActivity(last, { running: false, completionUnread: true }), {
    key: "finished",
    tone: "finished",
  });
});

test("formats compact ages and project initials", () => {
  const now = 4 * 1440 * 60_000;

  assert.equal(threadAge(now + 4000, now), "Now");
  assert.equal(threadAge(now - 24 * 60_000, now), "24m");
  assert.equal(threadAge(now - 120 * 60_000, now), "2h");
  assert.equal(threadAge(now - 1440 * 60_000, now), "1d");
  assert.equal(workspaceMark("harbor-api").initials, "HA");
  assert.equal(workspaceMark("harbor").initials, "HA");
});
