"""
Compare two result files written by `benchmarks/bench.py`.

    uv run python benchmarks/compare.py benchmarks/results/before.json \
        benchmarks/results/after.json
"""

import argparse
import json
from pathlib import Path


def _fmt(seconds: float) -> str:
    if seconds >= 1.0:
        return f"{seconds:8.2f} s "
    return f"{seconds * 1e3:8.2f} ms"


def main() -> None:
    parser = argparse.ArgumentParser(description="Compare benchmark results.")
    parser.add_argument("baseline", type=Path)
    parser.add_argument("candidate", type=Path)
    parser.add_argument(
        "--stat", choices=["median", "min"], default="median",
        help="Statistic to compare (default: median).",
    )
    args = parser.parse_args()

    base = json.loads(args.baseline.read_text())
    cand = json.loads(args.candidate.read_text())
    base_results = {r["name"]: r for r in base["results"]}
    cand_results = {r["name"]: r for r in cand["results"]}

    print(f"baseline:  {base['meta']['git_sha']} ({args.baseline})")
    print(f"candidate: {cand['meta']['git_sha']} ({args.candidate})")
    print()

    names = [n for n in base_results if n in cand_results]
    width = max((len(n) for n in names), default=10)
    print(f"{'benchmark':<{width}}  {'baseline':>11}  {'candidate':>11}  "
          f"{'speedup':>8}")
    print("-" * (width + 38))
    for name in names:
        b = base_results[name][args.stat]
        c = cand_results[name][args.stat]
        speedup = b / c if c > 0 else float("inf")
        print(f"{name:<{width}}  {_fmt(b)}  {_fmt(c)}  {speedup:7.1f}x")

    missing = sorted(set(base_results) ^ set(cand_results))
    if missing:
        print()
        print("Only in one of the files:", ", ".join(missing))


if __name__ == "__main__":
    main()
