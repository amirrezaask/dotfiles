import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  readlinkSync,
  rmSync,
  symlinkSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve, relative } from "node:path";
import { test } from "node:test";

test("moves only legacy plugin paths, skips backups and supports read-only checks", () => {
  const home = mkdtempSync(join(tmpdir(), "relink-"));

  try {
    const profiles = join(home, ".dsh/profiles");
    const profile = join(profiles, "desktop");
    const local = join(profile, "node_modules/@local");
    const name = "amirreza-ui-core";
    const old = join(home, "dev/amirreza-dsh/plugins", name);
    const dest = resolve(import.meta.dirname, "../plugins", name);
    const file = join(profile, "package.json");
    const backup = join(profiles, ".restore-test", "package.json");

    const source = JSON.stringify({
      dependencies: { [name]: "link:" + old, other: "link:../other" },
    });

    const run = (...args: string[]) =>
      spawnSync(process.execPath, [join(import.meta.dirname, "relink.ts"), ...args], {
        env: { HOME: home, DSH_HOME: join(home, ".dsh") },
      });

    mkdirSync(local, { recursive: true });
    mkdirSync(join(profiles, ".restore-test"));
    writeFileSync(file, source);
    writeFileSync(backup, source);
    writeFileSync(join(profile, "pnpm-lock.yaml"), "version: link:" + relative(profile, old));
    symlinkSync(old, join(local, name));
    assert.equal(run("--check").status, 1);
    assert.equal(readFileSync(file, "utf8"), source);
    assert.equal(readlinkSync(join(local, name)), old);
    assert.equal(run().status, 0);
    assert.equal(run("--check").status, 0);
    assert.equal(resolve(local, readlinkSync(join(local, name))), dest);
    assert.equal(readFileSync(file, "utf8"), source.replace(old, dest));
    assert.equal(readFileSync(backup, "utf8"), source);
    assert.equal(
      readFileSync(join(profile, "pnpm-lock.yaml"), "utf8"),
      "version: link:" + relative(profile, dest),
    );
  } finally {
    rmSync(home, { recursive: true, force: true });
  }
});
