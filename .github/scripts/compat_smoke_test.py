"""
Smoke test for an environment in which Threedx is installed together with
GIFT-eval, fev, and gluonts (see `.github/workflows/compat.yml`).
"""

import importlib.metadata

import numpy as np

import fev  # noqa: F401
import gift_eval  # noqa: F401
import gluonts  # noqa: F401
import threedx as tdx
from threedx._fev import (
    _convert_list_of_quantile_arrays_to_datasetdict,
    _predict_fev_quantiles_using_threedx,
)

for package in ["threedx", "numpy", "salesforce-gift-eval", "fev", "gluonts"]:
    print(f"{package}: {importlib.metadata.version(package)}")

rng = np.random.default_rng(1)
series = [rng.poisson(5, size=n).astype(np.float64) for n in (20, 48, 80)]
grid = tdx.initialize_parameters_at_random(size=500, seed=1)
quantile_levels = [0.1, 0.5, 0.9]
horizon = 12

forecasts = [
    _predict_fev_quantiles_using_threedx(
        y=y,
        quantile_levels=quantile_levels,
        horizon=horizon,
        period_length=12,
        parameter_grid=grid,
        loss=tdx.mae,
    )
    for y in series
]
for forecast in forecasts:
    assert forecast.shape == (len(quantile_levels) + 1, horizon)
    assert np.all(np.isfinite(forecast))

predictions = _convert_list_of_quantile_arrays_to_datasetdict(
    forecast_list=forecasts,
    horizon=horizon,
    quantile_levels=quantile_levels,
    target_columns=["target"],
)
assert predictions["target"].num_rows == len(series)

print("Smoke test passed.")
