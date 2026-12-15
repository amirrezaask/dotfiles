import { rank } from "../../tools/recall.ts";
import { readFileSync } from "node:fs";
const { docs, queries } = JSON.parse(readFileSync(0, "utf8"));
const candidates = docs.map((text, i) => ({
  text,
  source: String(i),
  owner: "",
  line: 8,
  headings: "n-" + String(i).padStart(4, "0") + ": Session",
}));
const rows = queries.map((q) => {
  const start = performance.now();
  const phrase = [...new Set(q.toLowerCase().trim().split(/\s+/))].join(" ");
  const hits = rank(candidates, phrase, undefined);
  const strict = (phrase.match(/[\p{L}\p{M}\p{N}]+/gu) ?? []).length <= 2;
  const ids = hits
    .filter((hit) => !strict || hit.hits === hits[0].hits)
    .slice(0, 5)
    .map((hit) => Number(hit.chunk.source));
  return [ids, performance.now() - start, null];
});
console.log(JSON.stringify(rows));
