"""
Check that the (optimised) implementation in `src/threedx` produces the same
results as the frozen pre-optimisation implementation in `_reference_impl.py`.
"""

import warnings

import numpy as np
import numpy.testing as npt
import pytest

import threedx as tdx
from threedx.threedx import (
    _calculate_grid_of_one_step_ahead_predictions,
    _evaluate_loss_on_grid_of_predictions,
)
from threedx.weights import _weights_threedx_vec

import _reference_impl as ref


def _custom_loss(y_hat, y):
    """A user-defined loss that is not one of the built-in losses."""
    return np.mean(np.abs(y - y_hat) ** 1.5)


def _series(kind: str, n: int, seed: int) -> np.ndarray:
    rng = np.random.default_rng(seed)
    if kind == "poisson":
        return rng.poisson(5, size=n).astype(np.float64)
    if kind == "intermittent":
        return (rng.poisson(0.3, size=n) * rng.integers(1, 5, size=n)).astype(
            np.float64
        )
    if kind == "constant":
        return np.full(n, 3.0)
    if kind == "seasonal":
        t = np.arange(n)
        return 10 + 5 * np.sin(2 * np.pi * t / 12) + rng.normal(0, 1, size=n)
    if kind == "integer":
        return rng.integers(0, 10, size=n)  # integer dtype input
    raise ValueError(kind)


GRIDS = {
    "edge": tdx.initialize_edge_case_parameters(),
    "in_grid_3": tdx.initialize_parameters_in_grid(base_size=3),
    "random_200": tdx.initialize_parameters_at_random(size=200, seed=7),
}

# (period_length, n)
SHAPES = [(1, 5), (2, 7), (4, 5), (4, 9), (7, 8), (7, 15), (12, 25), (12, 120)]
KINDS = ["poisson", "intermittent", "constant", "seasonal", "integer"]


@pytest.mark.parametrize("grid_name", list(GRIDS))
@pytest.mark.parametrize("period_length,n", SHAPES)
@pytest.mark.parametrize("kind", KINDS)
def test_one_step_ahead_predictions_match_reference(grid_name, period_length, n, kind):
    grid = GRIDS[grid_name]
    y = _series(kind, n, seed=n * 31 + period_length)
    args = dict(
        y=y,
        period_length=period_length,
        alphas=grid[:, 0],
        alphas_seasonal=grid[:, 1],
        alphas_seasonal_decay=grid[:, 2],
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        expected = ref._calculate_grid_of_one_step_ahead_predictions(**args)
    actual = _calculate_grid_of_one_step_ahead_predictions(**args)

    assert actual.shape == expected.shape
    npt.assert_array_equal(np.isnan(actual), np.isnan(expected))
    npt.assert_allclose(actual, expected, rtol=1e-10, atol=1e-12)


@pytest.mark.parametrize(
    "loss",
    [tdx.mae, tdx.rmse, tdx.mae_unbiased, tdx.rmse_unbiased, _custom_loss],
)
@pytest.mark.parametrize("period_length,n", SHAPES)
def test_losses_match_reference(loss, period_length, n):
    grid = GRIDS["random_200"]
    y = _series("poisson", n, seed=n)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        preds = ref._calculate_grid_of_one_step_ahead_predictions(
            y=y,
            period_length=period_length,
            alphas=grid[:, 0],
            alphas_seasonal=grid[:, 1],
            alphas_seasonal_decay=grid[:, 2],
        )
    expected = ref._evaluate_loss_on_grid_of_predictions(
        loss=loss, y=y, grid_of_one_step_ahead_predictions=preds,
        period_length=period_length,
    )
    actual = _evaluate_loss_on_grid_of_predictions(
        loss=loss, y=y, grid_of_one_step_ahead_predictions=preds,
        period_length=period_length,
    )
    assert actual.shape == expected.shape
    npt.assert_allclose(actual, expected, rtol=1e-12, atol=1e-14)


def _fit_reference(y, period_length, grid, loss):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        preds = ref._calculate_grid_of_one_step_ahead_predictions(
            y=y,
            period_length=period_length,
            alphas=grid[:, 0],
            alphas_seasonal=grid[:, 1],
            alphas_seasonal_decay=grid[:, 2],
        )
    losses = ref._evaluate_loss_on_grid_of_predictions(
        loss=loss, y=y, grid_of_one_step_ahead_predictions=preds,
        period_length=period_length,
    )
    return losses


@pytest.mark.parametrize("loss", [tdx.mae, tdx.rmse_unbiased, _custom_loss])
@pytest.mark.parametrize("grid_name", list(GRIDS))
@pytest.mark.parametrize("period_length,n", SHAPES)
@pytest.mark.parametrize("kind", ["poisson", "intermittent", "seasonal"])
def test_fit_selects_equally_good_parameters(loss, grid_name, period_length, n, kind):
    grid = GRIDS[grid_name]
    y = _series(kind, n, seed=n * 7 + period_length)
    expected_losses = _fit_reference(y, period_length, grid, loss)

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        model = tdx.Threedx(period_length=period_length, parameter_grid=grid)
        model.fit(y=y, loss=loss)

    npt.assert_allclose(model.losses, expected_losses, rtol=1e-10, atol=1e-12)
    # On exact ties, floating point noise may pick a different (but equally
    # good) parameter combination; the selected loss must be the minimum.
    npt.assert_allclose(
        model.minimal_loss, np.min(expected_losses), rtol=1e-10, atol=1e-12
    )
    best = np.argmin(expected_losses)
    if np.sum(np.isclose(expected_losses, expected_losses[best],
                         rtol=1e-9, atol=1e-12)) == 1:
        assert model.best_alpha == grid[best, 0]
        assert model.best_alpha_seasonal == grid[best, 1]
        assert model.best_alpha_seasonal_decay == grid[best, 2]


def _fitted_model(period_length, n, kind, grid_name="random_200"):
    y = _series(kind, n, seed=n + period_length)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        model = tdx.Threedx(
            period_length=period_length, parameter_grid=GRIDS[grid_name]
        )
        model.fit(y=y, loss=tdx.mae)
    return model


@pytest.mark.parametrize("period_length,n", SHAPES)
@pytest.mark.parametrize("kind", ["poisson", "intermittent", "integer"])
@pytest.mark.parametrize("horizon,n_samples", [(1, 3), (12, 50), (30, 200)])
def test_observation_driven_predictions_match_reference(
    period_length, n, kind, horizon, n_samples
):
    model = _fitted_model(period_length, n, kind)
    actual = model.predict(
        horizon=horizon, n_samples=n_samples, observation_driven=True,
        draw=None, seed=42,
    )
    expected = ref._predict_observation_driven(
        horizon=horizon,
        n_samples=n_samples,
        y=model.y,
        period_length=period_length,
        alpha=model.best_alpha,
        alpha_seasonal=model.best_alpha_seasonal,
        alpha_seasonal_decay=model.best_alpha_seasonal_decay,
        rng=np.random.default_rng(seed=42),
    )
    npt.assert_array_equal(actual, expected)


# With a single residual (n = period_length + 1), the residuals' standard
# deviation is undefined; that is expected for these tiny test inputs.
@pytest.mark.filterwarnings("ignore::RuntimeWarning")
@pytest.mark.parametrize("period_length,n", SHAPES)
@pytest.mark.parametrize("kind", ["poisson", "intermittent", "integer"])
@pytest.mark.parametrize(
    "draw", [tdx.draw_bootstrap, tdx.draw_normal_with_drift]
)
@pytest.mark.parametrize("horizon,n_samples", [(1, 3), (12, 50), (30, 200)])
def test_innovations_driven_predictions_match_reference(
    period_length, n, kind, draw, horizon, n_samples
):
    model = _fitted_model(period_length, n, kind)
    actual = model.predict(
        horizon=horizon, n_samples=n_samples, observation_driven=False,
        draw=draw, seed=42,
    )
    expected = ref._predict_innovations_driven(
        horizon=horizon,
        n_samples=n_samples,
        y=model.y,
        residuals=model.residuals,
        period_length=period_length,
        alpha=model.best_alpha,
        alpha_seasonal=model.best_alpha_seasonal,
        alpha_seasonal_decay=model.best_alpha_seasonal_decay,
        draw=draw,
        rng=np.random.default_rng(seed=42),
    )
    npt.assert_allclose(actual, expected, rtol=1e-10, atol=1e-10)


@pytest.mark.parametrize("period_length", [1, 3, 4, 7, 12])
@pytest.mark.parametrize("n", [1, 2, 5, 12, 13, 50])
def test_weights_threedx_vec_matches_reference(period_length, n):
    grid = np.vstack((GRIDS["in_grid_3"], GRIDS["random_200"]))
    args = dict(
        alphas=grid[:, 0],
        alphas_seasonal=grid[:, 1],
        alphas_seasonal_decay=grid[:, 2],
        n=n,
        period_length=period_length,
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        expected = ref._weights_threedx_vec(**args)
        actual = _weights_threedx_vec(**args)
    # The rewritten vectorized weights are bit-identical to the reference.
    npt.assert_array_equal(actual, expected)


@pytest.mark.parametrize("period_length", [1, 4, 12])
def test_refitting_a_model_matches_a_fresh_model(period_length):
    """
    A `Threedx` instance caches lag weights across `.fit()` calls; fitting it
    to series of different lengths must give the same result as fitting a
    fresh instance to each series.
    """
    grid = GRIDS["random_200"]
    reused = tdx.Threedx(period_length=period_length, parameter_grid=grid)
    for n in [60, 30, 90, 30]:
        y = _series("poisson", n, seed=n)
        fresh = tdx.Threedx(period_length=period_length, parameter_grid=grid)
        fresh.fit(y=y, loss=tdx.mae)
        reused.fit(y=y, loss=tdx.mae)
        npt.assert_allclose(reused.losses, fresh.losses, rtol=1e-12)
        assert reused.minimal_loss == pytest.approx(fresh.minimal_loss)
        npt.assert_allclose(reused.residuals, fresh.residuals, rtol=1e-12,
                            atol=1e-12)
