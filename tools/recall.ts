#!/usr/bin/env node
import { files, read, parseNote } from "./memories.ts";
import { existsSync, readFileSync, readdirSync } from "node:fs";
import { join, relative } from "node:path";
import { projectOf, projectsRoot, vault } from "./vault.ts";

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

// Exclude conversational filler from questions, retaining short technical terms.
const filler = new Set(
  "a an and are as at be been but by can could did do does for from had has have he her him his how i if in is it its me my of on or our she should than that the their them there they this to was were what when where which who with would you your".split(
    " ",
  ),
);

function words(value: string) {
  return value.toLowerCase().match(/[\p{L}\p{M}\p{N}]+/gu) ?? [];
}

export function rank(candidates: Chunk[], phrase: string, project?: string) {
  const tokens = [...new Set(words(phrase))];
  const useful = tokens.filter((word) => !filler.has(word));
  const terms = useful.length ? useful : tokens;
  const frequency = new Map(terms.map((term) => [term, 0]));
  let total = 0;

  const index = candidates.map((chunk) => {
    const body = chunk.text.toLowerCase().replace(/\[\[[^\]]+\]\]/g, " ");
    const counts = new Map<string, number>();
    const content = words(body);
    const length = content.length;
    total += length;

    for (const word of content) {
      if (frequency.has(word)) counts.set(word, (counts.get(word) ?? 0) + 1);
    }

    const fields = new Set(words(chunk.headings + " " + chunk.owner));

    for (const term of terms) {
      if (fields.has(term) || counts.has(term)) frequency.set(term, frequency.get(term)! + 1);
    }

    return { chunk, body, length, counts, fields };
  });

  const average = total / index.length || 1;

  const weights = new Map(
    terms.map((term) => {
      const df = frequency.get(term)!;

      return [term, Math.log(1 + (index.length - df + 0.5) / (df + 0.5))];
    }),
  );

  // BM25 saturation prevents long notes from winning on repetition alone.
  return index
    .flatMap(({ chunk, body, length, counts, fields }) => {
      const title = chunk.headings.split(": ")[0]!.toLowerCase().replaceAll("-", " ");
      const named = Number(title.includes(phrase.replaceAll("-", " ")));
      const exact = Number(body.includes(phrase) || chunk.headings.toLowerCase().includes(phrase));
      const local = Number(chunk.owner === project);

      let score = 0,
        hits = 0,
        anchor = "",
        best = 0;

      for (const term of terms) {
        const tf = counts.get(term) ?? 0;
        const weight = weights.get(term)!;

        if (!tf && !fields.has(term)) continue;
        hits++;
        const part = (weight * tf * 2.5) / (tf + 1.5 * (0.25 + (0.75 * length) / average));
        score += part + (fields.has(term) ? weight : 0);

        if (part > best) {
          best = part;
          anchor = term;
        }
      }

      if (!hits) return [];
      score *= 1 + 0.25 * local + 0.15 * named + 0.15 * exact;

      // A standalone open question often echoes the query without giving evidence.
      if (/^[^.!?؟]+[?؟]$/u.test(body.trim())) score *= 0.5;

      return [{ chunk, score, hits, local, exact, named, anchor }];
    })
    .sort((a, b) => {
      if (tokens.length <= 2) {
        const order =
          b.hits - a.hits || b.exact - a.exact || b.local - a.local || b.named - a.named;

        if (order) return order;
      }

      return b.score - a.score;
    });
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

  const matches = rank(candidates, phrase, project);
  const strict = words(phrase).length <= 2;

  const seen = new Set<string>();

  for (const { chunk, hits, anchor } of matches) {
    if (!all && strict && hits < matches[0]!.hits) break;

    if (seen.has(chunk.source)) continue;
    seen.add(chunk.source);
    const hit = chunk.text.toLowerCase().indexOf(phrase);

    const offset =
      chunk.text.length <= 320
        ? 0
        : Math.max(0, (hit >= 0 ? hit : chunk.text.toLowerCase().indexOf(anchor)) - 90);

    const excerpt =
      (offset ? "…" : "") +
      chunk.text.slice(offset, offset + 320) +
      (chunk.text.length > offset + 320 ? "…" : "");

    console.log(`${chunk.source}:${chunk.line} › ${chunk.headings.slice(0, 180)}\n${excerpt}\n`);

    if (!all && seen.size === limit) break;
  }

  if (!seen.size) console.log("No matches in memory/ or selected task indexes");
}

if (import.meta.main)
  try {
    main();
  } catch (error) {
    console.error(error instanceof Error ? error.message : String(error));
    process.exitCode = 1;
  }
