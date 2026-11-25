import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtemp, mkdir, realpath, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { isInside, readTextFile, resolveTarget, worktreeInfo, writeTextFile } from "./host/workspace.ts";

async function fixture() {
  const root = await mkdtemp(join(tmpdir(), "amirreza-editor-"));
  await mkdir(join(root, "src"));
  await writeFile(join(root, "src", "a.ts"), "export const a = 1;\n");
  return root;
}

test("isInside accepts the root and descendants only", () => {
  assert.equal(isInside("/a/b", "/a/b"), true);
  assert.equal(isInside("/a/b", "/a/b/c"), true);
  assert.equal(isInside("/a/b", "/a/bc"), false);
  assert.equal(isInside("/a/b", "/a"), false);
});

test("reads and writes a file inside the root", async () => {
  const root = await fixture();
  const read = await readTextFile(root, "src/a.ts");
  assert.equal(read.content, "export const a = 1;\n");
  const written = await writeTextFile(root, "src/a.ts", "export const a = 2;\n", read.mtimeMs);
  assert.ok(written.mtimeMs >= read.mtimeMs);
  const again = await readTextFile(root, join(root, "src", "a.ts"));
  assert.equal(again.content, "export const a = 2;\n");
});

test("refuses a path outside the root", async () => {
  const root = await fixture();
  await assert.rejects(() => readTextFile(root, "../escape.ts"), /outside/);
  await assert.rejects(() => resolveTarget(root, "/etc/passwd"), /outside/);
});

test("refuses an overwrite when the file changed", async () => {
  const root = await fixture();
  const read = await readTextFile(root, "src/a.ts");
  await new Promise((resolve) => { setTimeout(resolve, 20); });
  await writeFile(join(root, "src", "a.ts"), "changed\n");
  await assert.rejects(() => writeTextFile(root, "src/a.ts", "mine\n", read.mtimeMs), /changed/);
});
test("reports a linked worktree's branch and repository root", async () => {
  const repo = await realpath(await mkdtemp(join(tmpdir(), "amirreza-git-")));
  const run = (...args: string[]): void => {
    execFileSync("git", ["-C", repo, ...args], { stdio: "ignore" });
  };
  run("init", "-q");
  run("config", "user.email", "test@example.com");
  run("config", "user.name", "Test");
  await writeFile(join(repo, "a.txt"), "hi\n");
  run("add", ".");
  run("commit", "-qm", "init");
  const tree = join(repo, ".worktrees", "feature");
  run("worktree", "add", "-q", "-b", "feature-branch", tree);
  const info = await worktreeInfo(tree);
  assert.equal(info.repositoryRoot, tree);
  assert.equal(info.branch, "feature-branch");
  assert.equal(info.isWorktree, true);
  await mkdir(join(tree, "sub"));
  const nested = await worktreeInfo(join(tree, "sub"));
  assert.equal(nested.repositoryRoot, tree);
  assert.equal(nested.branch, "feature-branch");
  assert.equal(nested.isWorktree, true);
});
