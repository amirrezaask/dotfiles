# Hafez offline retrieval benchmark

[Open the interactive report](report.html) to switch metrics, question types and splits.
The December 16, 2026 run compares local lexical retrieval components. Each system
gets the same session texts, question, single CPU process per adapter, five results,
and no external inference, embeddings, graph traversal or network requests for search.
Setup requires downloads. The five projects lead the [December 15 snapshot, table 1j](https://aiagentmemory.org/articles/agent-memory-statistics/)
of 23 tracked memory repositories by GitHub stars. Popularity determined inclusion.
The best measured peer on each metric determines the target.

## Result on 378 unseen questions

| Retriever | First result | Recall@5 | All evidence@5 | Warm median / p95 (ms) |
| --- | ---: | ---: | ---: | ---: |
| Hafez before, eff0b2a | 49.21% | 40.78% | 23.02% | — |
| Hafez revised | 80.69% | 86.65% | 76.98% | 12.70 / 16.63 |
| Cognee | 80.16% | 86.74% | 77.51% | 3.70 / 4.18 |
| MemPalace | 78.84% | 86.24% | 76.98% | 55.11 / 61.92 |
| Claude-Mem | 78.31% | 82.77% | 73.81% | 1.43 / 1.98 |
| Mem0 | 70.37% | 80.17% | 70.63% | 19.31 / 33.80 |
| Hindsight | 57.14% | 71.69% | 60.32% | 0.89 / 1.87 |

The target is within five percentage points on each of first-result accuracy
and recall at five. Hafez passed both. Only two first-hit outcomes differed
between Cognee and Hafez. Treat this as a near tie. Preference questions
remain difficult with 8 of 22 first hits for each. Across 99 multi-session
questions, Hafez recovered 76.1% of supporting sessions on average.

The initial development run found very low evidence coverage. Requiring maximal
substring coverage excluded useful partial matches and counted common words.
Hafez now scores Unicode word tokens with BM25, boosts local project evidence,
preserves strict short searches, and centers snippets on discriminative terms.
After scoring the test split, an independent coding fixture prompted a small
penalty for standalone unanswered questions. A rerun changed zero test rankings.

Median fresh CLI time went from 92.74 to 109.93 ms on this Mac, including Node
startup, Git project lookup, YAML, file I/O and printing. Mean output grew from
753 to 1,828 bytes. Warm timings exclude process and store setup. Some engines
precompute indexes, others tokenize documents on every call. Hafez's warm
adapter reuses parsed chunks and includes tokenization. Its predictions must
match the actual CLI. Timings are local observations from sequential queries,
without CPU pinning. They cannot establish production service latency.

## Protocol

This is a custom test derived from the [LongMemEval cleaned oracle data](https://huggingface.co/datasets/xiaowu0162/longmemeval-cleaned)
and [supporting-session labels](https://github.com/xiaowu0162/LongMemEval).
It is easier than searching the original long histories. It measures the
retrieval step after evidence has been stored. It does not evaluate ingestion,
forgetting, semantic search, excerpt sufficiency, privacy, reasoning or final
answer quality. Even the knowledge-update slice tests retrieval of relevant
sessions, including historical ones. Never compare these numbers with published
end-to-end LongMemEval scores.

- Exclude 30 abstention cases. Sort 470 questions by SHA-256 of their IDs,
  assign round-robin to ten banks, and keep shared session IDs in the same bank.
  Use banks 0–1 for development (92 questions) and 2–9 for evaluation (378).
- Within each bank pool and deduplicate supporting sessions, giving 83–93
  documents and unrelated distractors. Order by hashed session ID. Flatten
  all turns to whitespace-normalized text, removing roles, dates in metadata,
  IDs, labels and answer annotations. Hafez gets opaque filenames and the
  same neutral description per note. The other engines receive anonymous IDs.
- The first result counts if it belongs to the gold set. Recall@5 is the
  mean fraction of each question's gold sessions retrieved. All evidence@5
  requires the full set. MRR@5 credits the reciprocal rank of the first hit.
  A miss scores zero. Some questions have six supporting sessions.
- The HTML embeds per-question ID, type, bank, gold ordinals and predicted
  ordinals in display order before sorting. IDs and ordinals reproduce scores
  without redistributing conversations. The private Hafez vault is excluded.

## Exact components

- [Claude-Mem](https://github.com/thedotmack/claude-mem/blob/6b29389f5c6bf09f21c5936f7d3294327913c278/src/services/sqlite/SessionSearch.ts) uses SessionSearch.searchObservations with its SQLite FTS5 schema and text column.
- [Hindsight](https://github.com/hindsightai/hindsight/blob/39803fb540f41e2ce3d6dde674acdf6329b504eb/hindsight-api-slim/hindsight_api/engine/sql/postgresql.py) uses the upstream tokenizer, query preparation and native English PostgreSQL arm in PGlite. This arm uses ts_rank_cd.
- [Mem0](https://github.com/mem0ai/mem0/blob/50d6f4435b39a94fcc410fc25b45e237849d3bc5/mem0-ts/src/oss/src/vector_stores/memory.ts) uses MemoryVectorStore.keywordSearch over raw data, Bun SQLite in place of better-sqlite3 and unused zero vectors.
- [MemPalace](https://github.com/MemPalace/mempalace/blob/bcfca4e6cfe6f060912d5cd87ca771d5e7babe7a/mempalace/lexical.py) uses bm25_scores with default arguments over all documents.
- [Cognee](https://github.com/topoteretes/cognee/blob/7b4d03450ac09b0fbeafca5c0b58eef668a3b3c4/cognee/modules/retrieval/bm25_retriever.py) uses BM25ChunksRetriever's tokenizer, stop words, statistics and scoring with preloaded chunks. Python adapters load the pinned scoring definitions separately from server and graph dependencies. Zero-score hits are excluded.

## Reproduce from the repository root

Use Git history containing eff0b2a, Node 26, Bun 1.4, Python 3.12, curl and npm.
Setup fetches pinned upstream code and public data into `.work/hafez-bench/`.
Run only in a trusted checkout. The next commands execute upstream code locally.
Run `npm ci` if project dependencies are missing.

```sh
python3.12 benchmarks/hafez/setup.py
for split in dev test; do
  python3.12 benchmarks/hafez/bench.py "$split" before hafez warm claude-mem mem0 mempalace cognee hindsight
done
python3.12 -B benchmarks/hafez/report.py
```

The report command updates report.html. Runtime measurements will vary.
Use `node --test tools/memory.test.ts` separately for project selection,
concurrent writes, rollback, index consistency, title and phrase matching,
Persian punctuation, partial evidence and lexical false positives.
