import assert from "node:assert/strict";
import { test } from "node:test";
import { fileAddress, isInside, languageFor, parseFileAddress } from "./client/paths.ts";

test("maps common extensions to Monaco languages", () => {
  assert.deepEqual(languageFor("/a/b.ts"), { id: "typescript", server: "typescript" });
  assert.deepEqual(languageFor("/a/b.tsx"), { id: "typescript", server: "typescript" });
  assert.deepEqual(languageFor("/a/b.js"), { id: "javascript", server: "typescript" });
  assert.deepEqual(languageFor("/a/b.md"), { id: "markdown" });
  assert.deepEqual(languageFor("/a/Dockerfile"), { id: "dockerfile" });
  assert.deepEqual(languageFor("/a/unknown.xyz"), { id: "plaintext" });
});

test("round-trips a session file address", () => {
  const address = fileAddress("s 1", "/Users/me/a b.ts");
  assert.equal(address, "dsh-resource://file/session/s%201//Users/me/a%20b.ts");
  assert.deepEqual(parseFileAddress(address), { sessionId: "s 1", path: "/Users/me/a b.ts" });
  assert.equal(parseFileAddress("dsh-resource://file/absolute/etc/hosts"), undefined);
});

test("compares paths by segment", () => {
  assert.equal(isInside("/a/b", "/a/b/c"), true);
  assert.equal(isInside("/a/b", "/a/bc"), false);
});
