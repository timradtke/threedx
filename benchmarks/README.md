# Benchmarks

Execution time benchmarks for Threedx. They use only the standard library and
numpy, and run in the uv-managed environment of the repository.

## Run

From the repository root:

```bash
uv sync --dev
uv run python benchmarks/bench.py --output benchmarks/results/before.json
```

Options:

- `--quick` runs a small subset of configurations (about a minute on a laptop).
- `--only fit predict` runs only the listed groups
  (`fit`, `predict`, `many_series`, `cold_start`).
- `--output PATH` writes the results as JSON.

The results are machine-specific and are not committed;
`benchmarks/results/` is ignored by git.

## Compare

```bash
uv run python benchmarks/compare.py \
    benchmarks/results/before.json benchmarks/results/after.json
```

prints the median time per benchmark and the speedup of the second file over
the first.

## Benchmark groups

| group | what it measures |
|---|---|
| `fit` | `Threedx.fit()` for combinations of series length `n`, period length `P`, grid size `G` (number of parameter combinations), and loss |
| `predict` | `Threedx.predict()`, observation- and innovations-driven, for several horizons and numbers of sample paths |
| `many_series` | end-to-end forecasts for many short intermittent series, mirroring `threedx._fev._predict_fev_quantiles_using_threedx` (the workload of the fev tutorial), once with a new model per series and once refitting a single model instance (`reuse_model`) |
| `cold_start` | in fresh interpreter processes: `import threedx`, and the first vs. the second `fit()`/`predict()` call (a first call much slower than the second would indicate warm-up costs such as JIT compilation) |

Each timing except `many_series` and `cold_start` runs once as warm-up and then
reports the minimum and median of several repeats.

## Correctness

Speed-ups must not change results. `tests/test_equivalence_with_reference.py`
compares the implementation in `src/threedx` against a frozen copy of the
original implementation in `tests/_reference_impl.py`.
