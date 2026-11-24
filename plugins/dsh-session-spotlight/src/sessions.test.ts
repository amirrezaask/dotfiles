import assert from "node:assert/strict";
import { test } from "node:test";
import type { Session } from "./sessions.ts";
import { recentSessions, searchSessions } from "./sessions.ts";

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

function rows() {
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
