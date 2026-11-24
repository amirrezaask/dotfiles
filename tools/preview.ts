import { spawn, type ChildProcess } from "node:child_process";
import { mkdtempDisposableSync } from "node:fs";
import { constants, tmpdir } from "node:os";
import { join } from "node:path";
import { parseArgs } from "node:util";
import { dshCommand } from "./dsh-command.ts";

const usage = "npm run preview -- <saved-profile> [--no-open]";
const stopSignals = ["SIGINT", "SIGTERM", "SIGHUP"] as const;

function signalStatus(signal: NodeJS.Signals): number {
  return 128 + constants.signals[signal];
}

async function preview(source: string, noOpen: boolean): Promise<number> {
  using home = mkdtempDisposableSync(join(tmpdir(), "amirreza-dsh-preview-"));
  const env = { ...process.env, DSH_HOME: home.path };
  const detached = process.platform !== "win32";
  let active: ChildProcess | undefined;
  let interrupted: NodeJS.Signals | undefined;

  function stop(signal: NodeJS.Signals): void {
    if (interrupted) return;
    interrupted = signal;

    const pid = active?.pid;

    if (pid === undefined) return;

    const childSignal = signal === "SIGHUP" ? "SIGTERM" : signal;

    try {
      // Stop the CLI and any package manager it started before removing the temporary home.
      if (detached) process.kill(-pid, childSignal);
      else active?.kill(childSignal);
    } catch (error) {
      if (!(error instanceof Error && "code" in error && error.code === "ESRCH")) {
        console.error(error);
      }
    }
  }

  async function run(command: string, args: string[]): Promise<number> {
    const child = spawn(command, args, { env, detached, stdio: ["ignore", "inherit", "inherit"] });

    active = child;

    try {
      return await new Promise<number>((resolve, reject) => {
        child.once("error", reject);
        child.once("close", (code, signal) => resolve(code ?? (signal ? signalStatus(signal) : 1)));
      });
    } finally {
      active = undefined;
    }
  }

  for (const signal of stopSignals) process.on(signal, stop);

  try {
    // The target is a fresh, isolated Web profile. Restore rejects non-Web templates here.
    const result = await run(process.execPath, [
      join(import.meta.dirname, "restore.ts"),
      source,
      "--target",
      "web",
      "--override",
    ]);

    if (interrupted) return signalStatus(interrupted);

    if (result !== 0) return result;

    console.log("Preview is temporary. Press Ctrl+C here to stop it and remove its DSH home.");

    const args = ["--profile", "web", "--host", "127.0.0.1", "--port", "0"];

    if (noOpen) args.push("--no-open");

    const status = await run(dshCommand, args);

    return interrupted ? signalStatus(interrupted) : status;
  } finally {
    for (const signal of stopSignals) process.off(signal, stop);
  }
}

try {
  const { positionals, values } = parseArgs({
    allowPositionals: true,
    options: { help: { type: "boolean", short: "h" }, "no-open": { type: "boolean" } },
  });

  if (values.help) console.log(usage);
  else {
    const [source, extra] = positionals;

    if (!source || extra !== undefined) throw new Error(usage);

    process.exitCode = await preview(source, values["no-open"] ?? false);
  }
} catch (error) {
  console.error(error instanceof Error ? error.message : String(error));
  process.exitCode = 1;
}
