"""Load only pinned upstream retrieval definitions, without agent/server startup."""

import ast, hashlib, json, math, re, subprocess, sys, time
from collections import Counter
from pathlib import Path


def source(file, sha):
    raw = Path(file).read_bytes()
    assert hashlib.sha256(raw).hexdigest() == sha
    return raw.decode()


def definitions(text, names, namespace):
    tree = ast.parse(text)
    nodes = [
        n
        for n in ast.walk(tree)
        if isinstance(n, (ast.ClassDef, ast.FunctionDef)) and n.name in names
    ]
    assert len(nodes) == len(names)
    exec(
        compile(ast.Module(body=nodes, type_ignores=[]), "upstream", "exec"), namespace
    )


data = json.load(sys.stdin)
docs = data["docs"]
name = sys.argv[1]
env = dict(Counter=Counter, math=math, re=re)
if name == "mempalace":
    exec(
        source(
            "lexical.py",
            "d9f9599d9016f8673c9ba14c164120921a013abc41f7c0ee8378500b1890eef2",
        ),
        env,
    )

    def scores(q):
        return env["bm25_scores"](q, docs)
elif name == "cognee":
    exec(
        source(
            "stop_words.py",
            "1cff25da57a82dfeaeeed9d61eb621815318fd35fac9eb4621a7bc0d3b13107e",
        ),
        env,
    )
    definitions(
        source(
            "lexical_retriever.py",
            "e4027b7b1b9684fbb97eed0773836f8b864f732c717d10bf641fc4b6c5591def",
        ),
        ["tokenize_words"],
        env,
    )

    # Supply the preloaded chunks instead of opening a graph connection.
    class Chunks:
        def __init__(self, **kwargs):
            self.chunks = {i: self._tokenizer(t) for i, t in enumerate(docs)}

    env["LexicalRetriever"] = Chunks
    definitions(
        source(
            "cognee.py",
            "2211743aebbadca0546417c02b29307387ab38f43d0b52479a77006521aa652c",
        ),
        ["BM25ChunksRetriever"],
        env,
    )
    ranker = env["BM25ChunksRetriever"]()
    ranker._build_corpus_stats()

    def scores(q):
        tokens = ranker._tokenizer(q)
        return [ranker._scorer(tokens, t) for t in ranker.chunks.values()]
elif name == "hindsight":
    definitions(
        source(
            "retrieval.py",
            "720d7ee7573ee75a48efd634f846fb8876cdb180ef6a2819ff9c354a274b222c",
        ),
        ["tokenize_query"],
        env,
    )
    definitions(
        source(
            "postgresql.py",
            "527a58b30515ed6dc7bec2c2e88f0d3eb1f9a35a0687477df29a400688cbe5bf",
        ),
        ["build_bm25_arm", "prepare_bm25_text"],
        env,
    )
    data["sql"] = env["build_bm25_arm"](
        None,
        table="units",
        cols="id",
        fact_type="world",
        bank_id_param="1",
        limit_param="5",
        text_param="$1",
    )
    data["queries"] = [
        env["prepare_bm25_text"](None, env["tokenize_query"](q), q)
        for q in data["queries"]
    ]
    subprocess.run(
        [
            "node",
            "--input-type=module",
            "-e",
            Path(__file__).with_name("postgres.mjs").read_text(),
        ],
        input=json.dumps(data),
        text=True,
        check=True,
    )
    sys.exit(0)
else:
    raise ValueError(name)
rows = []
for q in data["queries"]:
    start = time.perf_counter()
    values = scores(q)
    ranking = sorted(
        (i for i, v in enumerate(values) if v > 0), key=values.__getitem__, reverse=True
    )
    rows.append([ranking[:5], (time.perf_counter() - start) * 1000, None])
print(json.dumps(rows))
