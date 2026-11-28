import numpy as np
from typing import Any
from warnings import warn

from .initialize import _validate_parameter_grid
from .innovations import Draw
from .loss import Loss, mae, rmse, mae_unbiased, rmse_unbiased
from .weights import (
    _weights_threedx_vec,
    weights_threedx,
    _validate_positive_int
)

class Threedx():
    """
    Initialize a three-dimensional exponential smoothing model.

    Parameters
    ----------
    period_length
        Defines the length of the seasonal pattern to be fitted. For annual
        seasonality in monthly observations, use 12. For weekly seasonality
        in daily observations, use 7. And so on.
    parameter_grid
        A two-dimensional numpy array with three columns, consisting of
        floating values in the range [0.0, 1.0].
        Each column represents one of the three `alpha` parameters of a
        Threedx model.
        Each row is a parameter combination to be evaluated during model
        fitting. The `.fit()` method performs grid search optimization
        over the array provided here.
        A large number of rows will make the optimization more exhaustive,
        but also slows down the `.fit()` method.
        Use, for example,
        `threedx.initialize.initialize_parameters_at_random()`
        to create the parameter grid, or define your own grid.
    
    See Also
    --------
    initialize_parameters_at_random, initialize_parameters_in_grid,
    initialize_edge_case_parameters
    """
    def __init__(
        self,
        period_length: int,
        parameter_grid: np.ndarray[tuple[int, int], np.dtype[np.float64]],
    ):
        _validate_positive_int(n=period_length, name="period_length")
        _validate_parameter_grid(grid=parameter_grid)

        # Define the `period_length` upfront for the entire
        # object to ensure consistency across all methods;
        # the period length must not vary across method calls.
        self.period_length = period_length
        self.is_fitted = False

        self.alphas = parameter_grid[:, 0]
        self.alphas_seasonal = parameter_grid[:, 1]
        self.alphas_seasonal_decay = parameter_grid[:, 2]

        # Lag-ordered weights for all parameter combinations, cached across
        # calls of `.fit()` (see `_get_lag_weights()`).
        self._lag_weights: np.ndarray | None = None

    def _get_lag_weights(
        self,
        n_lags: int
    ) -> np.ndarray[tuple[int, int], np.dtype[np.float64]]:
        """
        Return lag-ordered weights of shape `(grid size, n_lags)`.

        Column `k` holds the (not normalized) weight of the observation `k`
        steps before the most recent one. Because the Threedx weights depend
        only on the lag, the weights for fewer lags are the first columns of
        the weights for more lags. Hence one matrix is computed for the longest
        series seen so far and sliced for shorter ones, which speeds up fitting
        the same model to many time series.
        """
        if self._lag_weights is None or self._lag_weights.shape[1] < n_lags:
            self._lag_weights = _weights_threedx_vec(
                alphas=self.alphas,
                alphas_seasonal=self.alphas_seasonal,
                alphas_seasonal_decay=self.alphas_seasonal_decay,
                n=n_lags,
                period_length=self.period_length,
            )[:, ::-1]
        return self._lag_weights[:, :n_lags]

    def weights(self) -> np.ndarray[tuple[int], np.dtype[np.float64]] | None:
        """
        Get the three-dimensional exponential smoothing weights of the
        fitted model.

        Returns
        -------
        array_like or None
            A one-dimensional numpy array with the weights assigned to the
            observations in `y` by the fitted model, or `None` if the model is
            not yet fitted. 
        """
        if not self.is_fitted:
            return None
        
        weights = weights_threedx(
            alpha = self.best_alpha,
            alpha_seasonal = self.best_alpha_seasonal,
            alpha_seasonal_decay = self.best_alpha_seasonal_decay,
            n = self.n,
            period_length = self.period_length
        )

        return weights

    def fit(
        self,
        y: np.ndarray[tuple[int], np.dtype[Any]],
        loss: Loss
    ):
        """
        Fit a `threedx` model to a time series `y` by minimizing the provided
        loss.

        Parameters
        ----------
        y
            A floating one-dimensional numpy array (vector) consisting of the
            training period of the time series to predict.
            Must have at least `(period_length+1)` observations.
        loss
            A function to calculate the loss during optimization. The function
            should take two positional arguments, `y_hat` and `y`, which will be
            numpy vectors of equal length. From those two vectors, the loss
            should be calculated and returned as a float. See `Loss` protocol.
        
        See Also
        --------
        Loss, mae, rmse, mae_unbiased, rmse_unbiased
        """
        _validate_y(y=y, period_length=self.period_length)

        self.y = y
        self.n = y.size

        grid_of_predictions = \
            _calculate_grid_of_one_step_ahead_predictions(
                y=y,
                period_length=self.period_length,
                alphas=self.alphas,
                alphas_seasonal=self.alphas_seasonal,
                alphas_seasonal_decay=self.alphas_seasonal_decay,
                lag_weights=self._get_lag_weights(n_lags=self.n - 1),
            )

        self.losses = _evaluate_loss_on_grid_of_predictions(
            loss=loss,
            y=y,
            grid_of_one_step_ahead_predictions=grid_of_predictions,
            period_length=self.period_length,
        )

        self.minimal_loss = np.min(self.losses)
        best_alphas_idx = np.argmin(self.losses)

        self.residuals = y[self.period_length:self.n] - \
            grid_of_predictions[self.period_length:self.n, best_alphas_idx]

        self.best_alpha = self.alphas[best_alphas_idx]
        self.best_alpha_seasonal = self.alphas_seasonal[best_alphas_idx]
        self.best_alpha_seasonal_decay = \
            self.alphas_seasonal_decay[best_alphas_idx]

        self.is_fitted = True
        return self

    def predict(
        self,
        horizon: int,
        n_samples: int,
        observation_driven: bool,
        draw: Draw,
        seed: int | None = None
    ) -> np.ndarray[tuple[int, int], np.dtype[Any]] | None:
        """
        Predict sample paths from the fitted model.

        Parameters
        ----------
        horizon
            An integer number of steps to predict into the future.
        n_samples
            An integer number of sample paths to generate.
        observation_driven
            A boolean indicating whether samples paths should be drawn from
            historical observations (if `True`) or using an innovation function.
        innovation_function
            A (optionally user-defined) function that draws random samples in
            form of a numpy vector of length `n` based on the residuals of
            the fitted model. See `threedx.innovations` for examples.
            Ignored when `observation_driven` is `True`.
        seed
            An integer seed used during random number generation, default
            `None`. The random number generator initialized with this seed is
            passed to the `innovation_function`.
        
        Returns
        -------
        array_like or None
            A numpy array of sample paths, with shape (`n_samples`, `horizon`).
        """

        if not self.is_fitted:
            return None

        _validate_positive_int(n=horizon, name="horizon")
        _validate_positive_int(n=n_samples, name="n_samples")
        
        rng = np.random.default_rng(seed = seed)

        if observation_driven:
            y_hat_m = _predict_observation_driven(
                horizon=horizon,
                n_samples=n_samples,
                y=self.y,
                period_length=self.period_length,
                alpha=self.best_alpha,
                alpha_seasonal=self.best_alpha_seasonal,
                alpha_seasonal_decay=self.best_alpha_seasonal_decay,
                rng=rng
            )
        else:
            y_hat_m = _predict_innovations_driven(
                horizon=horizon,
                n_samples=n_samples,
                y=self.y,
                residuals=self.residuals,
                period_length=self.period_length,
                alpha=self.best_alpha,
                alpha_seasonal=self.best_alpha_seasonal,
                alpha_seasonal_decay=self.best_alpha_seasonal_decay,
                draw=draw,
                rng=rng
            )

        return y_hat_m

def _nans(shape: tuple[int, int]):
    """Initialize a numpy array with filled with np.nan."""
    return np.full(shape, np.nan)

def _lag_ordered_weights(
    alpha: float,
    alpha_seasonal: float,
    alpha_seasonal_decay: float,
    n_lags: int,
    period_length: int,
) -> np.ndarray[tuple[int], np.dtype[np.float64]]:
    """
    Threedx weights for `n_lags` lags; index `k` is the weight of the
    observation `k` steps before the most recent one.

    The weights for a window of `m <= n_lags` observations are
    `w[:m][::-1] / w[:m].sum()`, see `_window_weights()`.
    """
    return weights_threedx(
        alpha=alpha,
        alpha_seasonal=alpha_seasonal,
        alpha_seasonal_decay=alpha_seasonal_decay,
        n=n_lags,
        period_length=period_length,
    )[::-1]

def _window_weights(
    lag_weights: np.ndarray[tuple[int], np.dtype[np.float64]],
    m: int,
) -> np.ndarray[tuple[int], np.dtype[np.float64]]:
    """
    Normalized weights for the `m` most recent observations, in the order of
    the observations (oldest first), derived from lag-ordered weights.
    """
    weights = lag_weights[:m][::-1]
    return weights / weights.sum()

def _predict_observation_driven(
    horizon,
    n_samples,
    y,
    period_length,
    alpha,
    alpha_seasonal,
    alpha_seasonal_decay,
    rng
):
    """
    Draw prediction sample paths by sampling historical observations.
    """
    n = y.size
    lag_weights = _lag_ordered_weights(
        alpha=alpha,
        alpha_seasonal=alpha_seasonal,
        alpha_seasonal_decay=alpha_seasonal_decay,
        n_lags=n + horizon - 1,
        period_length=period_length,
    )

    # Each row of `paths` is one sample path: the historical observations
    # followed by the `horizon` predicted values, which are filled in below.
    paths = np.empty((n_samples, n + horizon))
    paths[:, :n] = y
    rows = np.arange(n_samples)

    # Let `t` be the current time step. Each iteration samples for every
    # sample path from the historical observations *and* from the earlier
    # steps in the prediction horizon of that sample path.
    for t in range(horizon):
        observation_indices = rng.choice(
            # Passing an integer to `a`, thereby sampling from arange(a).
            # `n + t` increases with `t` to assign a weight to all historical
            # observations and the previously sampled predictions.
            a = n + t,
            size = n_samples,
            replace = True,
            p = _window_weights(lag_weights=lag_weights, m=n + t)
        )
        # For each sample path `k`, take column `observation_indices[k]`.
        paths[:, n + t] = paths[rows, observation_indices]

    return paths[:, n:].copy()

def _predict_innovations_driven(
    horizon,
    n_samples,
    y,
    residuals,
    period_length,
    alpha,
    alpha_seasonal,
    alpha_seasonal_decay,
    draw,
    rng
):
    """
    Draw prediction sample paths by iteratively combining point predictions with
    innovations.
    """
    n = y.size

    # At this point, `y_hat_m` only contains the innovations...
    y_hat_m = draw(
        rng = rng,
        size = (n_samples, horizon),
        residuals = residuals
    )

    _validate_innovations_matrix(
        m=y_hat_m,
        n_samples=n_samples,
        horizon=horizon
    )

    lag_weights = _lag_ordered_weights(
        alpha=alpha,
        alpha_seasonal=alpha_seasonal,
        alpha_seasonal_decay=alpha_seasonal_decay,
        n_lags=n + horizon - 1,
        period_length=period_length,
    )

    # Historical observations followed by the predictions of each sample path.
    paths = np.empty(
        (n_samples, n + horizon),
        dtype=np.result_type(y, y_hat_m, np.float64)
    )
    paths[:, :n] = y

    # ... onto which this for loop adds the point prediction.
    # This happens iteratively to be autoregressive.
    for idx in range(horizon):
        y_hat_m[::, idx] = y_hat_m[::, idx] + (
            paths[:, :n + idx] @ _window_weights(
                lag_weights=lag_weights, m=n + idx
            )
        )
        paths[:, n + idx] = y_hat_m[::, idx]

    return y_hat_m

def _calculate_grid_of_one_step_ahead_predictions(
    y: np.ndarray[tuple[int], np.dtype[np.float64]],
    period_length: int,
    alphas: np.ndarray[tuple[int], np.dtype[np.float64]],
    alphas_seasonal: np.ndarray[tuple[int], np.dtype[np.float64]],
    alphas_seasonal_decay: np.ndarray[tuple[int], np.dtype[np.float64]],
    lag_weights: np.ndarray[tuple[int, int], np.dtype[np.float64]] | None = None,
) -> np.ndarray[tuple[int, int], np.dtype[np.float64]]:
    """
    Calculate one-step-ahead training predictions for parameter combinations.

    Calculates for each time step `t` and each of the parameter combinations
    the prediction of `y[t]` from the observations `y[:t]`.
    Returns a matrix where each column represents a parameter combination. There
    are as many rows as there are observations in `y`.

    The values in row `i` aim to predict the i-th observation in `y`.

    The first `period_length` rows are `np.nan` as there are not sufficient
    observations to derive predictions.

    The Threedx weights depend only on the lag `k` of an observation (how many
    steps it lies before the most recent observation of a window). With
    lag-ordered weights `u` (one row per parameter combination), the
    prediction of `y[t]` is

        sum_{k<t} u[k] * y[t-1-k] / sum_{k<t} u[k].

    The numerators for all `t` are a single product of the lagged design
    matrix `L[t, k] = y[t-1-k]` with `u`, and the denominators are a cumulative
    sum of `u`. See `examples/lag_based_one_step_ahead_predictions.ipynb`.

    `lag_weights` optionally provides `u` with at least `y.size - 1` columns
    (as cached by `Threedx`); it is computed if not provided.
    """
    n = y.size
    n_lags = n - 1
    offset = period_length

    one_step_ahead_predictions = _nans(shape = (n, alphas.size))

    if lag_weights is None:
        lag_weights = _weights_threedx_vec(
            alphas = alphas,
            alphas_seasonal = alphas_seasonal,
            alphas_seasonal_decay = alphas_seasonal_decay,
            n = n_lags,
            period_length = period_length
        )[:, ::-1]
    lag_weights = lag_weights[:, :n_lags]

    # Lagged design matrix for the rows t = offset, ..., n-1 that get a
    # prediction: L[t, k] = y[t-1-k], and 0 where t-1-k < 0.
    t = np.arange(offset, n)[:, None]
    k = np.arange(n_lags)[None, :]
    source = t - 1 - k
    lagged_y = np.where(source >= 0, y[np.maximum(source, 0)], 0.0)

    numerators = lagged_y @ lag_weights.T
    # The prediction of y[t] uses the t most recent lags.
    denominators = np.cumsum(lag_weights, axis=1)[:, offset - 1:n - 1].T

    one_step_ahead_predictions[offset:] = numerators / denominators

    return one_step_ahead_predictions

# Vectorized versions of the built-in losses. Each takes a matrix of
# predictions with one row per parameter combination and the vector of
# observations, and returns one loss per row.
def _mae_rows(y_hat, y):
    return np.mean(np.abs(y - y_hat), axis=1)

def _rmse_rows(y_hat, y):
    return np.sqrt(np.mean((y - y_hat)**2, axis=1))

def _mae_unbiased_rows(y_hat, y):
    residuals = y - y_hat
    residuals_debiased = residuals - np.median(residuals, axis=1, keepdims=True)
    return np.mean(np.abs(residuals_debiased), axis=1)

def _rmse_unbiased_rows(y_hat, y):
    residuals = y - y_hat
    residuals_debiased = residuals - np.mean(residuals, axis=1, keepdims=True)
    return np.sqrt(np.mean(residuals_debiased**2, axis=1))

_VECTORIZED_LOSSES = {
    mae: _mae_rows,
    rmse: _rmse_rows,
    mae_unbiased: _mae_unbiased_rows,
    rmse_unbiased: _rmse_unbiased_rows,
}

def _evaluate_loss_on_grid_of_predictions(
    loss: Loss,
    y: np.ndarray[tuple[int], np.dtype[np.float64]],
    grid_of_one_step_ahead_predictions: \
        np.ndarray[tuple[int, int], np.dtype[np.float64]],
    period_length: int,
) -> np.ndarray[tuple[int], np.dtype[Any]]:
    """
    Evaluate loss function on predictions from parameter combinations.

    Given a matrix of one-step-ahead predictions (each column for a
    different set of parameters, each row for a different point in time) and
    time series `y`, evaluate the loss for each of the parameter combinations.

    The resulting vector of losses has as one value for each parameter
    combination (i.e. as many values as there are columns in
    `grid_of_one_step_ahead_predictions`).

    Provide `period_length` to ignore the first `period_length` observations
    during loss evaluation.

    The built-in losses are evaluated for all parameter combinations at once;
    any other loss is called once per parameter combination.
    """
    n = y.size
    y_eval = y[period_length:n]
    # One contiguous row per parameter combination
    predictions = np.ascontiguousarray(
        grid_of_one_step_ahead_predictions[period_length:n].T
    )

    vectorized_loss = _VECTORIZED_LOSSES.get(loss)
    if vectorized_loss is not None:
        return vectorized_loss(predictions, y_eval)

    return np.array([loss(y_hat, y=y_eval) for y_hat in predictions])

def _validate_innovations_matrix(m, n_samples, horizon):
    """
    Validate basic characteristics of the innovations matrix that might
    have been drawn from a user-defined function.
    """
    if not isinstance(m, np.ndarray):
        raise TypeError("The innovations matrix is not an `np.ndarray`.")
    if m.shape != (n_samples, horizon):
        raise ValueError(
            f"""
            The innovations matrix was expected to have shape
            {(n_samples, horizon)=} but has shape {m.shape}.
            """
        )
    return None

def _validate_y(
        y: np.ndarray[tuple[int], np.dtype[np.float64]],
        period_length: int
    ) -> None:
    if not isinstance(y, np.ndarray):
        raise TypeError("The time series `y` must be an `np.ndarray`.")
    if len(y.shape) != 1:
        raise ValueError("`y` must be a one-dimensional array.")
    if y.size <= period_length:
        raise ValueError(
            f"The provided time series has {y.size} observations but "
            f"Threedx requires at least {(1 + period_length)=} "
            f"observations."
        )
    if y.size <= 2*period_length:
        warn(
            message = (
                "You are fitting a model onto not more than two periods of "
                "data. Optimal parameters will easily vary if one of the "
                "observations changes or when another observation is added."
                "The quality of sample path predictions may be poor because "
                "there are few observations (and consequently few residuals) "
                "to sample from. "
                "Consider using some custom forecast method instead."
            ),
            category=RuntimeWarning,
        )
    if np.any(np.isnan(y)):
        raise ValueError("`y` must not contain any NaNs.")
