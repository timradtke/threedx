"""
Execution time benchmarks for Threedx.

Uses only the standard library and numpy. Run from the repository root:

    uv run python benchmarks/bench.py --output benchmarks/results/before.json

See `benchmarks/README.md` for details.
"""

import argparse
import json
import platform
import statistics
import subprocess
import sys
import time
import warnings
from datetime import datetime, timezone
from pathlib import Path
from typing import Callable

import numpy as np

import threedx as tdx

REPO_ROOT = Path(__file__).resolve().parent.parent


def _time(func: Callable[[], object], repeat: int, number: int = 1) -> dict:
    """Run `func` once as warm-up, then `repeat` times; seconds per call."""
    func()
    times = []
    for _ in range(repeat):
        start = time.perf_counter()
        for _ in range(number):
            func()
        times.append((time.perf_counter() - start) / number)
    return {
        "min": min(times),
        "median": statistics.median(times),
        "repeat": repeat,
        "number": number,
    }


def _series(n: int, period_length: int, seed: int) -> np.ndarray:
    """Seasonal, non-negative count series similar to the docs' examples."""
    rng = np.random.default_rng(seed)
    t = np.arange(n)
    lam = np.maximum(0.1, 3 + 3 * np.sin(2 * np.pi * t / period_length))
    return rng.poisson(lam).astype(np.float64)


def _intermittent_series(n: int, seed: int) -> np.ndarray:
    """Intermittent series similar to M5 monthly sales."""
    rng = np.random.default_rng(seed)
    return (rng.poisson(0.5, size=n) * rng.integers(1, 6, size=n)).astype(
        np.float64
    )


def bench_fit(quick: bool) -> list[dict]:
    results = []
    ns = [36, 120] if quick else [36, 120, 500]
    periods = [12] if quick else [7, 12]
    grids = [100, 1000] if quick else [100, 1000, 2500]
    losses = {"mae": tdx.mae} if quick else {
        "mae": tdx.mae, "rmse_unbiased": tdx.rmse_unbiased
    }
    for n in ns:
        for period_length in periods:
            y = _series(n, period_length, seed=n)
            for size in grids:
                grid = tdx.initialize_parameters_at_random(size=size, seed=1)
                model = tdx.Threedx(
                    period_length=period_length, parameter_grid=grid
                )
                for loss_name, loss in losses.items():
                    def run():
                        model.fit(y=y, loss=loss)
                    # Fewer repeats for the slow, large configurations
                    repeat = 3 if n * size >= 500 * 1000 else 7
                    timing = _time(run, repeat=repeat)
                    results.append({
                        "name": f"fit[n={n},P={period_length},G={size},"
                                f"loss={loss_name}]",
                        **timing,
                    })
                    print(f"  {results[-1]['name']}: "
                          f"{timing['median']*1e3:.2f} ms", flush=True)
    return results


def bench_predict(quick: bool) -> list[dict]:
    results = []
    y = _series(120, 12, seed=3)
    grid = tdx.initialize_parameters_at_random(size=1000, seed=1)
    model = tdx.Threedx(period_length=12, parameter_grid=grid).fit(
        y=y, loss=tdx.mae
    )
    horizons = [12] if quick else [12, 48]
    samples = [2501] if quick else [500, 2501]
    for observation_driven in [True, False]:
        mode = "observation" if observation_driven else "innovations"
        for horizon in horizons:
            for n_samples in samples:
                def run():
                    model.predict(
                        horizon=horizon,
                        n_samples=n_samples,
                        observation_driven=observation_driven,
                        draw=tdx.draw_bootstrap,
                        seed=1,
                    )
                timing = _time(run, repeat=7)
                results.append({
                    "name": f"predict[{mode},h={horizon},"
                            f"samples={n_samples}]",
                    **timing,
                })
                print(f"  {results[-1]['name']}: "
                      f"{timing['median']*1e3:.2f} ms", flush=True)
    return results


def _forecast_many_series(
    series: list[np.ndarray], grid: np.ndarray, reuse_model: bool
) -> None:
    """
    Mirror `threedx._fev._predict_fev_quantiles_using_threedx`, creating a new
    model per series or (`reuse_model=True`) refitting one model instance.
    """
    period_length = 12
    horizon = 12
    quantile_levels = [0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9]
    shared = tdx.Threedx(period_length=period_length, parameter_grid=grid)
    for y in series:
        context_length = min(period_length * 10, y.size)
        model = shared if reuse_model else tdx.Threedx(
            period_length=period_length, parameter_grid=grid
        )
        model = model.fit(y=y[-context_length:], loss=tdx.mae)
        sample_paths = model.predict(
            horizon=horizon,
            n_samples=2501,
            observation_driven=True,
            draw=tdx.draw_bootstrap,  # unused when observation_driven
        )
        np.quantile(sample_paths, q=[0.5] + quantile_levels, axis=0)


def bench_many_series(quick: bool) -> list[dict]:
    n_series = 30 if quick else 300
    rng = np.random.default_rng(11)
    lengths = rng.integers(30, 160, size=n_series)
    series = [
        _intermittent_series(int(n), seed=i) for i, n in enumerate(lengths)
    ]
    grid = tdx.initialize_parameters_at_random(size=1000, seed=582)
    results = []
    for reuse_model in [False, True]:
        start = time.perf_counter()
        _forecast_many_series(series, grid, reuse_model=reuse_model)
        elapsed = time.perf_counter() - start
        suffix = ",reuse_model" if reuse_model else ""
        results.append({
            "name": f"many_series[series={n_series},G=1000,samples=2501"
                    f"{suffix}]",
            "min": elapsed,
            "median": elapsed,
            "repeat": 1,
            "number": 1,
            "per_series": elapsed / n_series,
        })
        print(f"  {results[-1]['name']}: {elapsed:.2f} s "
              f"({results[-1]['per_series']*1e3:.1f} ms per series)",
              flush=True)
    return results


_COLD_START_SCRIPT = """
import time, json
t0 = time.perf_counter()
import numpy as np
t1 = time.perf_counter()
import threedx as tdx
t2 = time.perf_counter()
rng = np.random.default_rng(1)
y = rng.poisson(3, size=120).astype(np.float64)
grid = tdx.initialize_parameters_at_random(size=1000, seed=1)
t3 = time.perf_counter()
model = tdx.Threedx(period_length=12, parameter_grid=grid).fit(y=y, loss=tdx.mae)
t4 = time.perf_counter()
model.predict(horizon=12, n_samples=2501, observation_driven=True, draw=None)
t5 = time.perf_counter()
# A fresh instance, so the second fit does not benefit from cached weights
model = tdx.Threedx(period_length=12, parameter_grid=grid).fit(y=y, loss=tdx.mae)
t6 = time.perf_counter()
model.predict(horizon=12, n_samples=2501, observation_driven=True, draw=None)
t7 = time.perf_counter()
print(json.dumps({
    "import_numpy": t1 - t0,
    "import_threedx": t2 - t1,
    "first_fit": t4 - t3,
    "first_predict": t5 - t4,
    "second_fit": t6 - t5,
    "second_predict": t7 - t6,
}))
"""


def bench_cold_start(quick: bool) -> list[dict]:
    """Time imports and first calls in fresh interpreter processes."""
    runs = 5 if quick else 20
    samples: dict[str, list[float]] = {}
    for _ in range(runs):
        out = subprocess.run(
            [sys.executable, "-c", _COLD_START_SCRIPT],
            capture_output=True, text=True, check=True, cwd=REPO_ROOT,
        ).stdout
        for key, value in json.loads(out.strip().splitlines()[-1]).items():
            samples.setdefault(key, []).append(value)
    results = []
    for key, values in samples.items():
        results.append({
            "name": f"cold_start[{key}]",
            "min": min(values),
            "median": statistics.median(values),
            "repeat": runs,
            "number": 1,
        })
        print(f"  {results[-1]['name']}: "
              f"{results[-1]['median']*1e3:.2f} ms", flush=True)
    return results


BENCHMARKS = {
    "fit": bench_fit,
    "predict": bench_predict,
    "many_series": bench_many_series,
    "cold_start": bench_cold_start,
}


def _git_sha() -> str:
    try:
        sha = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            capture_output=True, text=True, check=True, cwd=REPO_ROOT,
        ).stdout.strip()
        dirty = subprocess.run(
            ["git", "status", "--porcelain", "--", "src"],
            capture_output=True, text=True, check=True, cwd=REPO_ROOT,
        ).stdout.strip()
        return sha + ("-dirty" if dirty else "")
    except (subprocess.CalledProcessError, FileNotFoundError):
        return "unknown"


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n")[1])
    parser.add_argument(
        "--quick", action="store_true",
        help="Run a small subset of configurations.",
    )
    parser.add_argument(
        "--only", nargs="+", choices=list(BENCHMARKS),
        help="Run only the listed benchmark groups.",
    )
    parser.add_argument(
        "--output", type=Path,
        help="Write results as JSON to this path.",
    )
    args = parser.parse_args()

    warnings.simplefilter("ignore", RuntimeWarning)

    meta = {
        "git_sha": _git_sha(),
        "timestamp": datetime.now(timezone.utc).isoformat(),
        "python": platform.python_version(),
        "numpy": np.__version__,
        "threedx": tdx.__version__,
        "platform": platform.platform(),
        "machine": platform.machine(),
        "quick": args.quick,
    }
    print(f"Threedx benchmarks @ {meta['git_sha']} "
          f"(Python {meta['python']}, numpy {meta['numpy']})")

    results = []
    for name, func in BENCHMARKS.items():
        if args.only and name not in args.only:
            continue
        print(f"[{name}]", flush=True)
        results.extend(func(args.quick))

    if args.output:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(
            json.dumps({"meta": meta, "results": results}, indent=2)
        )
        print(f"Wrote {args.output}")


if __name__ == "__main__":
    main()
