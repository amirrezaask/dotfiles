import assert from "node:assert/strict";
import { test } from "node:test";
import { isGptTarget, rewriteSections } from "../plugins/amirreza-codex-system-prompt/index.js";

const sections = [
  { name: "harness:identity", text: "identity" },
  { name: "deployment:persona-prefix", text: "persona" },
  { name: "tools:ptc-only", text: "ptc" },
  { name: "tools:sdk", text: "sdk" },
];

test("selects the Codex prompt for GPT routes only", () => {
  assert.equal(isGptTarget("openai-codex", "gpt-6.2-sol"), true);
  assert.equal(isGptTarget("custom", "openai/gpt-5.2"), true);
  assert.equal(isGptTarget("hormoz", "~deepseek/deepseek-flash-latest"), false);
  assert.equal(isGptTarget(undefined, undefined), false);
});

test("replaces only the harness identity and persona", () => {
  const rewritten = rewriteSections(sections, "openai-codex", "gpt-6.2-sol", "You are {{model}}.");

  assert.equal(rewritten.length, 3);
  assert.deepEqual(rewritten[0], {
    name: "codex:persona",
    text: "You are gpt-6.2-sol.",
    interpolate: false,
  });
  assert.deepEqual(
    rewritten.slice(1).map((section) => section.name),
    ["tools:ptc-only", "tools:sdk"],
  );
});

test("leaves non-GPT routes untouched", () => {
  assert.deepEqual(
    rewriteSections(sections, "hormoz", "~deepseek/deepseek-flash-latest", "unused"),
    sections,
  );
});
