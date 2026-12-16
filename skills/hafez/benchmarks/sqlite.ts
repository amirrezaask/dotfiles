import { Database } from "bun:sqlite";
import { resolve } from "node:path";
const { docs, queries } = await Bun.stdin.json();
let lookup;
if (process.argv[2] === "mem0") {
  const { MemoryVectorStore } = await import(
    resolve("mem0/mem0-ts/src/oss/src/vector_stores/memory.ts")
  );
  const store = new MemoryVectorStore({ dbPath: ":memory:", dimension: 1 });
  await store.insert(
    docs.map(() => [0]),
    docs.map((_: string, i: number) => String(i)),
    docs.map((data: string) => ({ data })),
  );
  lookup = async (q: string) =>
    (await store.keywordSearch(q, 5)).map((r: { id: string }) => Number(r.id));
} else {
  const { SessionSearch } = await import(
    resolve("claude-mem/src/services/sqlite/SessionSearch.ts")
  );
  const db = new Database(":memory:");
  db.exec(`CREATE TABLE observations(id INTEGER PRIMARY KEY,title,subtitle,narrative,text,facts,concepts,discovery_tokens,created_at_epoch,project,type);
 CREATE VIRTUAL TABLE observations_fts USING fts5(title,subtitle,narrative,text,facts,concepts,content='observations',content_rowid='id',tokenize='unicode61');`);
  const insert = db.prepare("INSERT INTO observations(id,text) VALUES (?,?)");
  docs.forEach((text: string, i: number) => insert.run(i + 1, text));
  db.exec("INSERT INTO observations_fts(observations_fts) VALUES('rebuild')");
  const search = new SessionSearch(db, { readOnly: true });
  lookup = async (q: string) =>
    search.searchObservations(q, { limit: 5 }).map((r: { id: number }) => r.id - 1);
}
const rows = [];
for (const q of queries) {
  const t = performance.now();
  const found = await lookup(q);
  rows.push([found, performance.now() - t, null]);
}
console.log(JSON.stringify(rows));
