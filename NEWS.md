# Threedx News

## threedx 0.2.0

### Performance

- `Threedx.fit()` is 80 to 500 times faster. The Threedx weights depend only
  on how many steps back an observation lies, so `fit()` now computes the
  weights once and derives all one-step-ahead predictions from a single matrix
  product, instead of recomputing the weights for every time step. The larger
  the time series and the parameter grid, the larger the speed-up.
- `Threedx.predict()` is 3 to 8 times faster. It computes the weights once per
  call and no longer loops over individual sample paths.
- Refitting the same `Threedx` instance to several time series reuses the
  weights computed for earlier fits. This speeds up forecasting many time
  series with the same parameter grid.
- The built-in losses (`mae`, `rmse`, `mae_unbiased`, `rmse_unbiased`) are
  evaluated for all parameter combinations at once. Custom losses are called
  once per parameter combination, as before.

None of these changes add dependencies (numpy remains the only one) or
compilation steps, and neither import time nor the first call is slower.

### Results

- Results are unchanged. Fitted losses and one-step-ahead predictions agree
  with version 0.1.0 up to floating point round-off (about 1e-15), and the
  sample paths for a given `seed` are the same.
- On exact ties between parameter combinations, round-off can make `fit()`
  select a different but equally good combination than version 0.1.0.

### Compatibility

- Threedx now supports Python 3.10 to 3.14 (previously 3.12 and newer) and
  numpy 1.22 or newer, including numpy 2 (previously 1.24 or newer). It can
  be installed together with GIFT-eval, fev, and GluonTS, which pin older
  versions of Python and numpy.
- The `graphics` extra now requires `matplotlib>=3.5` (previously `>=3.11.1`).
- The dependencies for building the documentation moved from the `docs` extra
  to the `docs` dependency group (`uv sync --group docs`). They were never
  needed to use Threedx.
- Removed the `threedx` command-line entry point, which pointed to a
  non-existent `threedx:main` function and failed when called.

### Development

- New `benchmarks/` directory with execution time benchmarks
  (`benchmarks/bench.py`) and a script to compare two benchmark runs
  (`benchmarks/compare.py`). See `benchmarks/README.md`.
- New tests compare the library against a frozen copy of the version 0.1.0
  implementation (`tests/_reference_impl.py`).
- The tests run on Python 3.10 to 3.14 in CI, plus on the oldest dependency
  versions that Threedx allows and on the versions pinned by GIFT-eval. A
  separate CI job checks that Threedx installs and works together with
  GIFT-eval, fev, and GluonTS.
- Releases are published as GitHub Releases, with a built wheel and sdist
  attached. Install a specific version with
  `pip install "git+https://github.com/timradtke/threedx@v0.2.0"`. Threedx is
  not published on PyPI. See `.github/RELEASING.md` for the release process.

## threedx 0.1.0

- Initial version.
