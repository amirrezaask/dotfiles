#!/usr/bin/env node
import { files, read, parseNote } from "../scripts/memories.ts";
import { existsSync, readFileSync, readdirSync } from "node:fs";
import { join, relative } from "node:path";
import { projectOf, projectsRoot, vault } from "../scripts/vault.ts";

const limit = 5;

interface Chunk {
  source: string;
  owner: string;
  line: number;
  headings: string;
  text: string;
}

// Every project's TASKS.md, without descending into task folders.
function taskIndexes(directory: string): string[] {
  if (!existsSync(directory)) return [];

  return readdirSync(directory, { withFileTypes: true }).flatMap((entry) => {
    const path = join(directory, entry.name);

    if (entry.isDirectory()) return entry.name === "tasks" ? [] : taskIndexes(path);

    return entry.name === "TASKS.md" ? [path] : [];
  });
}

// A chunk is one top-level bullet (with its continuation lines) or one paragraph. A
// memory's frontmatter is not a chunk: its name and description head the file's chunks.
function chunks(path: string, text: string, owner: string, heading = "", start = 0): Chunk[] {
  const found: Chunk[] = [];
  const headings: string[] = heading ? [heading] : [];
  let current: { line: number; lines: string[] } | undefined;
  let fenced = false;

  const flush = () => {
    if (current && !current.lines[0]?.trimStart().startsWith("<!--"))
      found.push({
        source: relative(vault, path),
        owner,
        line: current.line,
        headings: headings.filter(Boolean).join(" › "),
        text: current.lines.join("\n").trimEnd(),
      });
    current = undefined;
  };

  const lines = text.split(/\r?\n/);

  for (const [index, line] of lines.entries()) {
    if (index < start) continue;
    const fence = /^\s*```/.test(line);

    if (fenced || fence) {
      current ??= { line: index + 1, lines: [] };
      current.lines.push(line);

      if (fence) fenced = !fenced;
      continue;
    }

    const heading = line.match(/^(#{1,6})\s+(.*)/);

    if (heading) {
      flush();
      const level = heading[1]!.length + (start ? 1 : 0);
      headings.length = level - 1;
      headings[level - 1] = heading[2]!.trim();
    } else if (!line.trim()) flush();
    else {
      if (/^(?:[-*+]|\d+\.)\s/.test(line)) flush();
      current ??= { line: index + 1, lines: [] };
      current.lines.push(line);
    }
  }

  flush();

  return found;
}

function main() {
  const args = process.argv.slice(2);
  const all = args.includes("--all");

  const keywords = [
    ...new Set(
      args.flatMap((arg) => (arg === "--all" ? [] : [arg.toLowerCase().trim()])).filter(Boolean),
    ),
  ];

  if (!keywords.length || keywords.some((word) => word.startsWith("--")))
    throw new Error("Usage: recall <keyword...> [--all]");
  const project = projectOf(process.cwd());

  const tasks = all
    ? taskIndexes(projectsRoot)
    : project
      ? [join(projectsRoot, project, "TASKS.md")].filter(existsSync)
      : [];

  const candidates = files().flatMap((file) => {
    const path = join(vault, "memory", file);
    const text = read(file);

    try {
      const note = parseNote(file, text);

      return chunks(path, text, note.project, note.name + ": " + note.description, note.start);
    } catch {
      console.error("Check metadata in " + file + " with hafez check");

      return chunks(path, text, "");
    }
  });

  for (const path of tasks) {
    candidates.push(
      ...chunks(
        path,
        readFileSync(path, "utf8"),
        relative(projectsRoot, path).slice(0, -"/TASKS.md".length),
      ),
    );
  }

  const phrase = keywords.join(" ");

  const matches = candidates
    .flatMap((chunk) => {
      const body = chunk.text.toLowerCase().replace(/\[\[[^\]]+\]\]/g, "");
      const title = chunk.headings.split(": ")[0]!.toLowerCase().replaceAll("-", " ");
      const named = Number(title.includes(phrase.replaceAll("-", " ")));
      const haystack = [chunk.headings, chunk.owner, body].join("\n").toLowerCase();
      const hits = keywords.filter((word) => haystack.includes(word)).length;
      const direct = keywords.filter((word) => body.includes(word)).length;
      const priority = chunk.owner === project ? 2 : chunk.owner ? 0 : 1;

      return hits
        ? [{ chunk, hits, direct, priority, named, exact: Number(haystack.includes(phrase)) }]
        : [];
    })
    .sort(
      (a, b) =>
        b.hits - a.hits ||
        b.exact - a.exact ||
        b.priority - a.priority ||
        b.named - a.named ||
        b.direct - a.direct,
    );

  const seen = new Set<string>();

  for (const { chunk, hits } of matches) {
    if (!all && hits < matches[0]!.hits) break;

    if (seen.has(chunk.source)) continue;
    seen.add(chunk.source);
    const hit = chunk.text.toLowerCase().indexOf(phrase);

    const offset =
      chunk.text.length <= 320
        ? 0
        : Math.max(
            0,
            (hit >= 0
              ? hit
              : Math.max(0, ...keywords.map((word) => chunk.text.toLowerCase().indexOf(word)))) -
              90,
          );

    const excerpt =
      (offset ? "…" : "") +
      chunk.text.slice(offset, offset + 320) +
      (chunk.text.length > offset + 320 ? "…" : "");

    console.log(`${chunk.source}:${chunk.line} › ${chunk.headings.slice(0, 180)}\n${excerpt}\n`);

    if (!all && seen.size === limit) break;
  }

  if (!seen.size) console.log("No matches in memory/ or selected task indexes");
}

try {
  main();
} catch (error) {
  console.error(error instanceof Error ? error.message : String(error));
  process.exitCode = 1;
}
