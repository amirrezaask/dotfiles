"""Only public, isolated fixtures enter the adapters."""

import hashlib, json, os, re, statistics, subprocess, sys, tempfile, time
from pathlib import Path

root = Path(__file__).resolve().parents[1]
work = root / ".work/hafez-bench"
here = Path(__file__).parent.resolve()
digest = lambda s: hashlib.sha256(s.encode()).hexdigest()
raw = (work / "oracle.json").read_bytes()
assert (
    hashlib.sha256(raw).hexdigest()
    == "821a2034d219ab45846873dd14c14f12cfe7776e73527a483f9dac095d38620c"
)
items = [x for x in json.loads(raw) if not x["question_id"].endswith("_abs")]
# Keep questions sharing a source session together across splits.
banks = [[] for _ in range(10)]
seen = {}
for i, item in enumerate(sorted(items, key=lambda x: digest(x["question_id"]))):
    ids = item["haystack_session_ids"]
    group = next((seen[k] for k in ids if k in seen), i % len(banks))
    for k in ids:
        assert seen.setdefault(k, group) == group
    banks[group].append(item)


def prepare(bank):
    texts = {}
    for q in bank:
        for k, turns in zip(q["haystack_session_ids"], q["haystack_sessions"]):
            text = " ".join(" ".join(t["content"].split()) for t in turns)
            assert texts.setdefault(k, text) == text
    ids = sorted(texts, key=digest)
    return dict(
        docs=[texts[k] for k in ids],
        queries=[q["question"] for q in bank],
        gold=[[ids.index(k) for k in q["answer_session_ids"]] for q in bank],
        kinds=[q["question_type"] for q in bank],
        keys=[q["question_id"] for q in bank],
    )


def hafez(bank, command):
    with tempfile.TemporaryDirectory() as home:
        memory = Path(home) / ".agents/memory"
        memory.mkdir(parents=True)
        for i, doc in enumerate(bank["docs"]):
            slug = f"n-{i:04d}"
            (memory / (slug + ".md")).write_text(
                f"---\nname: {slug}\ndescription: Session\nmetadata:\n  type: reference\n---\n\n"
                + doc
                + "\n"
            )
        for query in bank["queries"]:
            start = time.perf_counter()
            out = subprocess.check_output(
                ["node", *command, *query.split()],
                cwd=home,
                env={**os.environ, "HOME": home},
                timeout=15,
                text=True,
            )
            yield (
                [int(n) for n in re.findall(r"^memory/n-(\d+)\.md:\d+ ›", out, re.M)],
                (time.perf_counter() - start) * 1000,
                len(out.encode()),
            )


def summarize(rows):
    vals = [r["ms"] for r in rows]
    return dict(
        n=len(rows),
        top1=round(100 * statistics.mean(r["first"] for r in rows), 2),
        recall5=round(100 * statistics.mean(r["recall"] for r in rows), 2),
        all5=round(100 * statistics.mean(r["complete"] for r in rows), 2),
        mrr5=round(statistics.mean(r["rr"] for r in rows), 4),
        median_ms=round(statistics.median(vals), 2),
        p95_ms=round(sorted(vals)[int(0.95 * len(vals))], 2),
    )


def run(name, split):
    result = []
    for j in range(2) if split == "dev" else range(2, 10):
        bank = prepare(banks[j])
        if name in ("before", "hafez"):
            predictions = list(
                hafez(
                    bank,
                    [here / "before.ts"]
                    if name == "before"
                    else [root / "scripts/hafez.ts", "recall"],
                )
            )
        else:
            cmd = [sys.executable, here / "peers.py", name]
            if name in ("claude-mem", "mem0"):
                cmd = ["bun", "--no-install", here / "sqlite.ts", name]
            if name == "warm":
                cmd = ["node", here / "warm.mjs"]
            public = {key: bank[key] for key in ("docs", "queries")}
            predictions = json.loads(
                subprocess.check_output(
                    cmd,
                    input=json.dumps(public),
                    text=True,
                    cwd=work,
                    timeout=100,
                    env={
                        **os.environ,
                        "HOME": str(work / "tmp-home"),
                        "PYTHONHASHSEED": "0",
                    },
                )
            )
        assert len(predictions) == len(bank["gold"])
        for i, (pred, elapsed, size) in enumerate(predictions):
            gold = bank["gold"][i]
            assert len(set(pred)) == len(pred) <= 5 and all(
                0 <= p < len(bank["docs"]) for p in pred
            )
            correct = [k + 1 for k, p in enumerate(pred) if p in gold]
            result.append(
                dict(
                    key=bank["keys"][i],
                    kind=bank["kinds"][i],
                    bank=j,
                    first=int(1 in correct),
                    recall=len(correct) / len(gold),
                    complete=int(len(correct) == len(gold)),
                    rr=1 / correct[0] if correct else 0,
                    ms=round(elapsed, 3),
                    size=size,
                    found=pred,
                    gold=gold,
                )
            )
    (work / f"{name}-{split}.json").write_text(json.dumps(result))
    print(split, name, summarize(result), flush=True)


if __name__ == "__main__":
    for name in sys.argv[2:]:
        run(name, sys.argv[1])
