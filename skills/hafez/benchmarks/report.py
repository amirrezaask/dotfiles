"""Refresh the self-contained report from measured per-question rankings."""

import json, re, statistics
from bench import work, here, summarize

names = ["hafez", "before", "cognee", "mempalace", "claude-mem", "mem0", "hindsight"]
output = {}
for split in ["test", "dev"]:
    runs = {
        name: json.loads((work / f"{name}-{split}.json").read_text()) for name in names
    }
    rows = runs["hafez"]
    warm = json.loads((work / f"warm-{split}.json").read_text())
    assert [(r["key"], r["found"]) for r in warm] == [
        (r["key"], r["found"]) for r in rows
    ]
    assert all(
        [(r["key"], r["gold"]) for r in run] == [(r["key"], r["gold"]) for r in rows]
        for run in runs.values()
    )
    output[split] = dict(
        warm=summarize(warm),
        summary={name: summarize(run) for name, run in runs.items()},
        bytes={
            name: round(statistics.mean(r["size"] for r in runs[name]))
            for name in ["hafez", "before"]
        },
        rows=[
            [
                r["key"],
                r["kind"],
                r["bank"],
                r["gold"],
                *[runs[name][i]["found"] for name in names],
            ]
            for i, r in enumerate(rows)
        ],
    )
page = here / "report.html"
data = json.dumps(output, separators=(",", ":")).replace("<", "\\u003c")
page.write_text(
    re.sub(
        r'(?<=<script id="data" type="application/json">).*?(?=</script>)',
        lambda _: data,
        page.read_text(),
        count=1,
        flags=re.S,
    )
)
for name, metrics in output["test"]["summary"].items():
    print(name, metrics)
