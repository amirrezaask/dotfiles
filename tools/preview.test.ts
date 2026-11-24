import assert from "node:assert/strict";
import { spawn, spawnSync } from "node:child_process";
import { once } from "node:events";
import {
  mkdirSync,
  mkdtempDisposableSync,
  readFileSync,
  readdirSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { test } from "node:test";

const command = join(import.meta.dirname, "preview.ts");
const prefix = "amirreza-dsh-preview-";

function isolatedEnv(parent: string, home: string): NodeJS.ProcessEnv {
  return { ...process.env, TMPDIR: parent, TMP: parent, TEMP: parent, DSH_HOME: home };
}

test("serves the temporary profile on loopback and deletes it after Ctrl+C", async () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-preview-test-"));
  const live = join(workspace.path, "live");
  const sentinel = join(live, "keep");

  mkdirSync(live);
  writeFileSync(sentinel, "untouched");

  const child = spawn(process.execPath, [command, "amirreza-desktop", "--no-open"], {
    env: isolatedEnv(workspace.path, live),
    stdio: ["ignore", "pipe", "pipe"],
  });

  const exited = once(child, "close");
  const lines = createInterface({ input: child.stdout });
  const timeout = setTimeout(() => child.kill("SIGTERM"), 20_000);
  let diagnostics = "";

  child.stderr.on("data", (chunk: Buffer) => {
    diagnostics += chunk.toString();
  });

  try {
    let url: URL | undefined;

    for await (const line of lines) {
      const value = /^dsh web:\s+(https?:\/\/\S+)/.exec(line)?.[1];

      if (value) {
        url = new URL(value);
        break;
      }
    }

    assert.ok(url, `Preview did not report a launch URL. ${diagnostics}`);
    assert.equal(url.hostname, "127.0.0.1");
    assert.ok(Number(url.port) > 0);

    const temp = readdirSync(workspace.path).find((entry) => entry.startsWith(prefix));

    assert.ok(temp);
    assert.match(
      readFileSync(join(workspace.path, temp, "profiles/web/package.json"), "utf8"),
      /@local\/dsh-session-spotlight/,
    );

    const response = await fetch(url, { redirect: "manual", signal: AbortSignal.timeout(5_000) });

    assert.equal(response.status, 303);
    assert.ok(response.headers.has("set-cookie"));
    await response.body?.cancel();
    child.kill("SIGINT");

    const [code] = await exited;

    assert.equal(code, 130);
    assert.equal(readdirSync(workspace.path).includes(temp), false);
    assert.equal(readFileSync(sentinel, "utf8"), "untouched");
  } finally {
    lines.close();
    clearTimeout(timeout);

    if (child.exitCode === null && child.signalCode === null) child.kill("SIGTERM");
    await exited;
  }
});

test("removes the temporary directory when restore fails", () => {
  using workspace = mkdtempDisposableSync(join(tmpdir(), "dsh-preview-test-"));

  const result = spawnSync(process.execPath, [command, "not-a-saved-profile", "--no-open"], {
    env: isolatedEnv(workspace.path, join(workspace.path, "live")),
    encoding: "utf8",
    timeout: 10_000,
  });

  assert.equal(result.status, 1, result.stderr);
  assert.match(result.stderr, /not-a-saved-profile/);
  assert.equal(
    readdirSync(workspace.path).some((entry) => entry.startsWith(prefix)),
    false,
  );
});
