import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempDisposableSync,
  readFileSync,
  readdirSync,
  realpathSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { test } from "node:test";

const root = resolve(import.meta.dirname, "..");
const saved = "web";
const patch = "cordis.patch.yml";
const savedPatch = readFileSync(join(root, "profiles", saved, patch), "utf8");

// SAFETY: this repository file has the descriptor shape restore.ts validates before reading it.
const savedPlugins = (
  JSON.parse(readFileSync(join(root, "profiles", saved, "profile.json"), "utf8")) as {
    plugins: string[];
  }
).plugins;

function run(home: string, ...args: string[]) {
  const result = spawnSync(process.execPath, [join(root, "tools/restore.ts"), ...args], {
    encoding: "utf8",
    env: { ...process.env, DSH_HOME: home },
  });

  if (result.error) throw result.error;

  return result;
}

function assertSuccess(result: ReturnType<typeof run>): void {
  assert.equal(result.status, 0, `${result.stdout}\n${result.stderr}`);
}

test("restores an experiment under a custom name without touching Desktop", () => {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-"));

  assertSuccess(run(home.path, saved, "--target", "try-ui"));

  const profiles = join(home.path, "profiles");

  assert.equal(readFileSync(join(profiles, "try-ui", patch), "utf8"), savedPatch);
  assert.equal(existsSync(join(profiles, "desktop")), false);
  assert.match(run(home.path, saved, "--target", "try-ui").stderr, /pass --override/);
});

test("installs the personal setup as an independent named profile", () => {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-"));

  assertSuccess(run(home.path, saved, "--override"));

  const profiles = join(home.path, "profiles");

  assert.equal(existsSync(join(profiles, "desktop")), false);
  assert.equal(readFileSync(join(profiles, saved, patch), "utf8"), savedPatch);
});

test("protects and replaces built-in profiles only with --override", () => {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-"));

  assert.match(run(home.path, saved, "--target", "web").stderr, /pass --override/);
  assertSuccess(run(home.path, saved, "--target", "web", "--override"));
  assert.equal(readFileSync(join(home.path, "profiles", "web", patch), "utf8"), savedPatch);
});

test("restores Desktop and all live bundle links, retaining its previous profile", () => {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-"));
  const profiles = join(home.path, "profiles");
  const target = join(profiles, "desktop");
  const sentinel = "previous-profile";

  mkdirSync(target, { recursive: true });
  writeFileSync(join(target, sentinel), "preserve");

  const denied = run(home.path, saved, "--target", "desktop");

  assert.equal(denied.status, 1);
  assert.match(denied.stderr, /pass --override/);
  assertSuccess(run(home.path, saved, "--target", "desktop", "--override"));
  assert.equal(readFileSync(join(target, patch), "utf8"), savedPatch);

  // SAFETY: the restore tool writes this manifest and validates its shape.
  const installed = JSON.parse(readFileSync(join(target, "package.json"), "utf8")) as {
    dsh: { profile: { bundles: string[] } };
  };

  for (const plugin of savedPlugins) {
    assert.ok(
      installed.dsh.profile.bundles.includes("@local/" + plugin),
      plugin + " is a live bundle",
    );
    assert.equal(
      realpathSync(join(target, "node_modules/@local", plugin)),
      realpathSync(join(root, "plugins", plugin)),
    );
  }

  const backup = readdirSync(profiles).find((name) => name.startsWith(".restore-desktop-"));

  assert.ok(backup);
  assert.equal(readFileSync(join(profiles, backup, "previous", sentinel), "utf8"), "preserve");
});

test("puts the old profile back when DSH rejects the restored configuration", () => {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-"));
  const target = join(home.path, "profiles/try-ui");

  mkdirSync(target, { recursive: true });
  writeFileSync(join(target, "sentinel"), "preserve");
  writeFileSync(join(home.path, "cordis.patch.yml"), "not a patch list\n");

  const result = run(home.path, saved, "--target", "try-ui", "--override");

  assert.equal(result.status, 1, result.stdout);
  assert.match(result.stderr, /Restore failed/);
  assert.equal(readFileSync(join(target, "sentinel"), "utf8"), "preserve");
});

test("restores the terminal app from its local template", () => {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-"));

  assertSuccess(run(home.path, "tui", "--target", "tui"));

  const profiles = join(home.path, "profiles");

  // SAFETY: the restore tool writes this manifest and validates its shape.
  const installed = JSON.parse(readFileSync(join(profiles, "tui", "package.json"), "utf8")) as {
    dsh: { profile: { bundles: string[] } };
  };

  assert.deepEqual(installed.dsh.profile.bundles, [
    "@deepseek-ai/dsh-base",
    "@local/amirreza-dsh-tui",
  ]);
  assert.equal(
    readFileSync(join(profiles, "tui", patch), "utf8"),
    readFileSync(join(root, "profiles", "tui", patch), "utf8"),
  );
  assert.equal(
    realpathSync(join(profiles, "tui", "node_modules/@local/amirreza-dsh-tui")),
    realpathSync(join(root, "plugins", "amirreza-dsh-tui")),
  );
});
