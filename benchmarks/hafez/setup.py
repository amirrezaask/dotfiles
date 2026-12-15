"""Fetch pinned public artifacts into ignored scratch space. No live vault access."""

import subprocess
from pathlib import Path

work = Path(".work/hafez-bench").resolve()
work.mkdir(parents=True, exist_ok=True)
(work / "tmp-home").mkdir(exist_ok=True)
(work / "before").mkdir(exist_ok=True)


def fetch(file, url):
    target = work / file
    if not target.exists():
        tmp = target.with_suffix(".part")
        subprocess.run(
            ["curl", "-fsSL", "--retry", "2", "--max-time", "240", url, "-o", tmp],
            check=True,
        )
        tmp.rename(target)


def source(file, repo, rev, path):
    fetch(file, f"https://raw.githubusercontent.com/{repo}/{rev}/{path}")


def checkout(name, repo, rev):
    directory = work / name
    if not directory.exists():
        subprocess.run(["git", "init", "-q", directory], check=True)
        subprocess.run(
            ["git", "fetch", "-q", "--depth=1", f"https://github.com/{repo}.git", rev],
            cwd=directory,
            check=True,
        )
        subprocess.run(
            ["git", "checkout", "-q", "--detach", rev], cwd=directory, check=True
        )
    assert (
        subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=directory, text=True
        ).strip()
        == rev
    )
    assert not subprocess.check_output(["git", "status", "--porcelain"], cwd=directory)


for f in ("recall", "memories", "vault"):
    (work / "before" / (f + ".ts")).write_bytes(
        subprocess.check_output(["git", "show", f"eff0b2a:tools/{f}.ts"])
    )
fetch(
    "oracle.json",
    "https://huggingface.co/datasets/xiaowu0162/longmemeval-cleaned/resolve/98d7416c24c778c2fee6e6f3006e7a073259d48f/longmemeval_oracle.json",
)
checkout(
    "claude-mem", "thedotmack/claude-mem", "6b29389f5c6bf09f21c5936f7d3294327913c278"
)
checkout("mem0", "mem0ai/mem0", "50d6f4435b39a94fcc410fc25b45e237849d3bc5")
source(
    "lexical.py",
    "MemPalace/mempalace",
    "bcfca4e6cfe6f060912d5cd87ca771d5e7babe7a",
    "mempalace/lexical.py",
)
for file, path in [
    ("cognee", "bm25_retriever"),
    ("stop_words", "utils/stop_words"),
    ("lexical_retriever", "lexical_retriever"),
]:
    source(
        file + ".py",
        "topoteretes/cognee",
        "7b4d03450ac09b0fbeafca5c0b58eef668a3b3c4",
        "cognee/modules/retrieval/" + path + ".py",
    )
for file, path in [("postgresql", "sql/postgresql"), ("retrieval", "search/retrieval")]:
    source(
        file + ".py",
        "hindsightai/hindsight",
        "39803fb540f41e2ce3d6dde674acdf6329b504eb",
        "hindsight-api-slim/hindsight_api/engine/" + path + ".py",
    )
subprocess.run(
    [
        "npm",
        "install",
        "--prefix",
        work,
        "--no-save",
        "--ignore-scripts",
        "--no-audit",
        "--no-fund",
        "@electric-sql/pglite@0.6.3",
    ],
    check=True,
)
shim = work / "node_modules/better-sqlite3"
shim.mkdir(exist_ok=True)
(shim / "index.js").write_text('export {Database as default} from "bun:sqlite"\n')
