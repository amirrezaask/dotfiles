import { PGlite } from "@electric-sql/pglite";
import { readFileSync } from "node:fs";
const { docs, queries, sql } = JSON.parse(readFileSync(0, "utf8"));
const db = new PGlite();
await db.exec("create table units(id int,bank_id int,fact_type text,search_vector tsvector)");
await db.query(
  "insert into units select ordinality-1,1,'world',to_tsvector('english',value) from json_array_elements_text($1::json) with ordinality",
  [JSON.stringify(docs)],
);
const rows = [];
for (const query of queries) {
  const t = performance.now();
  const result = await db.query(sql, [query]);
  rows.push([result.rows.map((row) => row.id), performance.now() - t, null]);
}
console.log(JSON.stringify(rows));
await db.close();
