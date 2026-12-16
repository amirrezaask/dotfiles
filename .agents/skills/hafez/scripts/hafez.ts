#!/usr/bin/env node
import { execFileSync } from "node:child_process";
import {
  constants,
  copyFileSync,
  lstatSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  realpathSync,
  renameSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { recall } from "./recall.ts";
import { tasksIndex } from "./tasks-index.ts";
import { basename, dirname, join } from "node:path";
import { catalog, directory, indexName, parseNote, read, render } from "./memories.ts";
import { vault, projectOf } from "./vault.ts";

function git(...args: string[]) {
  return execFileSync("git", ["-C", vault, ...args], { encoding: "utf8" }).trim();
}

function verifyVault() {
  if (realpathSync(git("rev-parse", "--show-toplevel")) !== realpathSync(vault))
    throw new Error("Run hafez init to initialize the vault");
}

function initialize(dryRun: boolean) {
  const seed = join(import.meta.dirname, "../assets/vault");

  const entries = [
    ["gitignore", ".gitignore"],
    ["obsidian.json", ".obsidian/app.json"],
    ["memory/MEMORY.md", "memory/MEMORY.md"],
  ] as const;

  for (const path of [vault, join(vault, "memory"), join(vault, ".obsidian")]) {
    const info = lstatSync(path, { throwIfNoEntry: false });

    if (info && !info.isDirectory()) throw new Error("Expected a local directory: " + path);
  }

  for (const [entry] of entries) {
    if (!lstatSync(join(seed, entry)).isFile()) throw new Error("Missing vault asset: " + entry);
  }

  if (lstatSync(join(vault, ".git"), { throwIfNoEntry: false })) verifyVault();
  else {
    console.log("initialize local Git history in " + vault);

    if (!dryRun) {
      execFileSync("git", ["init", "-q", "-b", "main", vault]);
      verifyVault();
    }
  }

  for (const [entry, target] of entries) {
    const destination = join(vault, target);

    if (lstatSync(destination, { throwIfNoEntry: false })) continue;
    console.log("seed " + destination);

    if (!dryRun) {
      mkdirSync(dirname(destination), { recursive: true });
      copyFileSync(join(seed, entry), destination, constants.COPYFILE_EXCL);
    }
  }
}

function locked(run: () => void) {
  const lock = git("rev-parse", "--absolute-git-dir") + "/hafez.lock";
  const deadline = Date.now() + 10000;

  while (true) {
    try {
      mkdirSync(lock);
      break;
    } catch (error) {
      if (!(error instanceof Error && "code" in error && error.code === "EEXIST")) throw error;

      if (Date.now() > deadline)
        throw new Error("Vault busy. Check for an interrupted Hafez process at " + lock);
      Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 50);
    }
  }

  try {
    run();
  } finally {
    rmSync(lock, { recursive: true });
  }
}

function write(file: string, text: string) {
  const temp = mkdtempSync(join(directory, ".hafez-"));

  try {
    writeFileSync(join(temp, file), text, { mode: 0o600 });
    renameSync(join(temp, file), join(directory, file));
  } finally {
    rmSync(temp, { recursive: true });
  }
}

function readFileIfPresent(file: string) {
  return lstatSync(join(directory, file), { throwIfNoEntry: false }) ? read(file) : undefined;
}

function restore(file: string, previous?: string) {
  if (previous === undefined) rmSync(join(directory, file), { force: true });
  else write(file, previous);
}

function save(source?: string, base?: string) {
  const file = source ? basename(source) : undefined;
  const text = source ? readFileSync(source, "utf8") : "";
  const draft = file ? parseNote(file, text) : undefined;
  const notes = catalog(draft);
  const index = render(notes);
  const paths = ["memory/" + indexName];
  const pending = git("status", "--porcelain", "--untracked-files=all", "--", "memory");

  if (file) {
    const path = "memory/" + file;

    if (pending && pending !== "?? memory/MEMORY.md")
      throw new Error("Uncommitted memory edits. Reconcile them before saving.\n" + pending);

    if (lstatSync(join(directory, file), { throwIfNoEntry: false })) {
      const revision = git("hash-object", "--", path);

      if (base !== revision)
        throw new Error(
          "Review existing " + file + " before replacing it. Retry with --base " + revision,
        );
    } else if (base) throw new Error("Original note disappeared");
    paths.push(path);
  }

  const current = readFileIfPresent(indexName);

  if (!file && git("diff", "--cached", "--name-only", "--", ...paths))
    throw new Error("Index has staged edits. Reconcile them before regenerating.");

  if (file && current === index && readFileIfPresent(file) === text) return;

  if (!file && current === index && !git("status", "--porcelain", "--", ...paths)) return;
  git("var", "GIT_AUTHOR_IDENT");
  git("var", "GIT_COMMITTER_IDENT");
  const previous = file ? readFileIfPresent(file) : undefined;

  try {
    if (file) write(file, text);

    if (current !== index) write(indexName, index);

    if (!git("status", "--porcelain", "--", ...paths)) return;
    git("add", "--", ...paths);
    git(
      "commit",
      "--only",
      "-qm",
      file ? "Save " + file : "Regenerate Hafez index",
      "--",
      ...paths,
    );
  } catch (error) {
    // Restore only files still containing our output. Never undo an outside edit.
    if (file && readFileIfPresent(file) === text) restore(file, previous);

    if (readFileIfPresent(indexName) === index) restore(indexName, current);
    git("reset", "-q", "--", ...paths);
    throw error;
  }

  console.log("Committed " + paths.join(", "));
}

function main() {
  const [command, ...args] = process.argv.slice(2);

  const usage = `Usage: hafez <command>
  init [--dry-run]             Initialize the local vault without replacing existing files
  context                      Show global and current project guidance
  recall [--all] <keywords...> Search notes and task indexes
  save <draft.md> [--base <hash>]  Validate and commit a note
  check                        Validate notes and generated index
  index                        Rebuild and commit the memory index
  tasks-index [project]        Regenerate the project task index`;

  if (!command || command === "--help" || command === "-h" || command === "help") {
    console.log(usage);

    return;
  }

  if (command === "init" && (!args.length || (args.length === 1 && args[0] === "--dry-run")))
    return initialize(args.length > 0);

  if (command === "recall") return recall(args);

  if (command === "tasks-index" && args.length <= 1) return tasksIndex(args[0]);

  if (command === "context" && !args.length) {
    const project = projectOf(process.cwd());
    let visible = true;

    for (const line of read(indexName).split("\n")) {
      if (line.startsWith("## ")) visible = line.slice(3) === project;

      if (visible && line.startsWith("- ")) console.log(line);
    }

    return;
  }

  if (command === "check" && !args.length) {
    verifyVault();
    const notes = catalog();

    if (read(indexName) !== render(notes)) throw new Error("Stale index. Run hafez index");
    console.log("Validated " + notes.length + " memories and index");

    return;
  }

  if (
    (command === "index" && !args.length) ||
    (command === "save" && (args.length === 1 || (args.length === 3 && args[1] === "--base")))
  ) {
    verifyVault();
    locked(() => save(args[0], args[2]));

    return;
  }

  throw new Error(usage);
}

try {
  main();
} catch (error) {
  console.error(error instanceof Error ? error.message : String(error));
  process.exitCode = 1;
}
