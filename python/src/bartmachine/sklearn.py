"""Estimators for scikit-learn (``pip install bartmachine[sklearn]``).

Their parameters are the options of :class:`bartmachine.Options`, with scikit-learn's names ``random_state`` for the seed and ``n_jobs`` for the threads.
None stands for the engine's default."""
from __future__ import annotations

from typing import Any

import numpy as np
from numpy.typing import NDArray
from sklearn.base import BaseEstimator, ClassifierMixin, RegressorMixin
from sklearn.utils import check_random_state
from sklearn.utils.multiclass import check_classification_targets, type_of_target
from sklearn.utils.validation import check_is_fitted, validate_data

from ._data import _is_frame
from ._model import BartMachine, _threads, bart_machine
from ._model_checks import ModelCheck

__all__ = ["BartClassifier", "BartRegressor"]


class _Bart(BaseEstimator):  # type: ignore[misc]
    model_: BartMachine

    def __init__(
        self,
        *,
        num_trees: int | None = None,
        num_burn_in: int | None = None,
        num_samples: int | None = None,
        alpha: float | None = None,
        beta: float | None = None,
        k: float | None = None,
        q: float | None = None,
        nu: float | None = None,
        mh_prob_steps: Any = None,
        num_chains: int | None = 4,
        thin: int | None = None,
        num_cuts: int | None = None,
        dispersed_starts: bool | None = None,
        change_any_node: bool | None = None,
        sample_k: int | bool | None = None,
        sparse: int | bool | None = None,
        num_warm_start: int | None = None,
        factor_orders: int | None = None,
        use_missing_data: bool | None = None,
        missing_indicators: bool | None = None,
        s_sq_y: str | None = None,
        sig_sq_est: float | None = None,
        cov_prior_vec: Any = None,
        interaction_constraints: Any = None,
        random_state: Any = None,
        n_jobs: int | None = None,
    ) -> None:
        self.num_trees = num_trees
        self.num_burn_in = num_burn_in
        self.num_samples = num_samples
        self.alpha = alpha
        self.beta = beta
        self.k = k
        self.q = q
        self.nu = nu
        self.mh_prob_steps = mh_prob_steps
        self.num_chains = num_chains
        self.thin = thin
        self.num_cuts = num_cuts
        self.dispersed_starts = dispersed_starts
        self.change_any_node = change_any_node
        self.sample_k = sample_k
        self.sparse = sparse
        self.num_warm_start = num_warm_start
        self.factor_orders = factor_orders
        self.use_missing_data = use_missing_data
        self.missing_indicators = missing_indicators
        self.s_sq_y = s_sq_y
        self.sig_sq_est = sig_sq_est
        self.cov_prior_vec = cov_prior_vec
        self.interaction_constraints = interaction_constraints
        self.random_state = random_state
        self.n_jobs = n_jobs

    def __sklearn_tags__(self) -> Any:
        tags = super().__sklearn_tags__()
        tags.input_tags.allow_nan = bool(self.use_missing_data)
        tags.input_tags.string = True
        tags.input_tags.categorical = True
        tags.non_deterministic = self.random_state is None
        return tags

    def _num_threads(self) -> int:
        """n_jobs as scikit-learn counts: None is 1 and -1 all processors."""
        if self.n_jobs is None:
            return 1
        if self.n_jobs == 0:
            raise ValueError("n_jobs must not be 0")
        return self.n_jobs if self.n_jobs > 0 else max(1, _threads(None) + 1 + self.n_jobs)

    def _seed(self) -> int:
        if isinstance(self.random_state, (int, np.integer)) and -(2**31) <= self.random_state < 2**31:
            return int(self.random_state)  # as it is, so that bart_machine(seed=) gives the same model
        return int(check_random_state(self.random_state).randint(2**31 - 1))

    def _fit(self, X: Any, y: Any, classification: bool, positive_class: Any = None) -> None:
        options = {name: value for name, value in self.get_params(deep=False).items() if name not in ("random_state", "n_jobs")}
        self.model_ = bart_machine(X, y, classification=classification, positive_class=positive_class, num_threads=self._num_threads(), seed=self._seed(), **options)

    def _validated(self, X: Any, y: Any = None, reset: bool = False) -> Any:
        """X, and y if given, checked as scikit-learn wants it. A DataFrame stays one, so that its factors are kept."""
        finite = "allow-nan" if self.use_missing_data else True
        if y is None and reset:
            raise ValueError(f"{type(self).__name__} requires y to be passed, but the target y is None")
        if y is None:
            if _is_frame(X):
                validate_data(self, X, reset=reset, skip_check_array=True)
                return X
            return validate_data(self, X, reset=reset, dtype=np.float64, ensure_all_finite=finite)
        if _is_frame(X):
            validate_data(self, X, reset=reset, skip_check_array=True)
            placeholder = np.zeros((len(X), 1))
            return X, validate_data(_Nobody(), placeholder, y, y_numeric=isinstance(self, RegressorMixin))[1]
        return validate_data(
            self, X, y, reset=reset, dtype=np.float64, ensure_all_finite=finite, y_numeric=isinstance(self, RegressorMixin), ensure_min_samples=2
        )

    def bart_machine_get_posterior(self, X: Any) -> NDArray[np.float64]:
        """See :meth:`bartmachine.BartMachine.bart_machine_get_posterior`."""
        check_is_fitted(self)
        return self.model_.bart_machine_get_posterior(self._validated(X), num_threads=self._num_threads())

    def calc_credible_intervals(self, X: Any, conf_level: float = 0.95) -> NDArray[np.float64]:
        """See :meth:`bartmachine.BartMachine.calc_credible_intervals`."""
        check_is_fitted(self)
        return self.model_.calc_credible_intervals(self._validated(X), conf_level=conf_level, num_threads=self._num_threads())

    def _check(self, name: str, X: Any, new_data: Any, given: dict[str, Any]) -> ModelCheck:
        """A check of the model. The data are checked as those of the predictions, so that a matrix or a DataFrame of the fit is taken as there"""
        check_is_fitted(self)
        X, new_data = (None if data is None else self._validated(data) for data in (X, new_data))
        check: ModelCheck = getattr(self.model_, name)(X, **{"num_threads": self._num_threads(), **given}, **({} if new_data is None else {"new_data": new_data}))
        return check

    def check_calibration(self, X: Any = None, *, new_data: Any = None, **options: Any) -> ModelCheck:
        """See :meth:`bartmachine.BartMachine.check_calibration`, whose other parameters are the options. X: the data of ``fit``."""
        return self._check("check_calibration", X, new_data, options)

    def log_predictive_density(self, X: Any = None, *, new_data: Any = None, **options: Any) -> ModelCheck:
        """See :meth:`bartmachine.BartMachine.log_predictive_density`, whose other parameters are the options. X: the data of ``fit``."""
        return self._check("log_predictive_density", X, new_data, options)

    def check_systematic_error_regions(self, X: Any = None, *, new_data: Any = None, **options: Any) -> ModelCheck:
        """See :meth:`bartmachine.BartMachine.check_systematic_error_regions`, whose other parameters are the options. X: the data of ``fit``."""
        return self._check("check_systematic_error_regions", X, new_data, options)

    def check_extrapolation(self, X: Any, new_data: Any, **options: Any) -> ModelCheck:
        """See :meth:`bartmachine.BartMachine.check_extrapolation`, whose other parameters are the options. X: the data of ``fit``."""
        return self._check("check_extrapolation", X, new_data, options)

    @property
    def feature_importances_(self) -> NDArray[np.float64]:
        """The share of the splits on every column of X; the features of a factor are added up."""
        check_is_fitted(self)
        share = self.model_.get_var_props_over_chain()
        out = []
        for name, levels in self.model_.columns.items():
            features = [name] if levels is None else [f"{name}_{level}" for level in levels]
            if levels is not None and features[0] not in share:  # with factor_orders
                features = [f for f in share if f.removeprefix(f"{name}_order_").isdigit()]
            out.append(sum(share[f] + share.get(f"M_{f}", 0.0) for f in features))
        return np.array(out)


class _Nobody(BaseEstimator):  # type: ignore[misc]
    """Takes the notes of validate_data on a placeholder"""


class BartRegressor(RegressorMixin, _Bart):  # type: ignore[misc]
    """BART for regression. After ``fit``, ``model_`` is the :class:`bartmachine.BartMachine`."""

    def fit(self, X: Any, y: Any) -> BartRegressor:
        X, y = self._validated(X, y, reset=True)
        self._fit(X, y, classification=False)
        return self

    def predict(self, X: Any) -> NDArray[np.float64]:
        check_is_fitted(self)
        return self.model_.predict(self._validated(X), num_threads=self._num_threads())

    def check_posterior_predictive(self, X: Any, **options: Any) -> ModelCheck:
        """See :meth:`bartmachine.BartMachine.check_posterior_predictive`, whose other parameters are the options. X: the data of ``fit``."""
        return self._check("check_posterior_predictive", X, None, options)

    def calc_prediction_intervals(self, X: Any, conf_level: float = 0.95) -> NDArray[np.float64]:
        """See :meth:`bartmachine.BartMachine.calc_prediction_intervals`."""
        check_is_fitted(self)
        return self.model_.calc_prediction_intervals(self._validated(X), conf_level=conf_level, num_threads=self._num_threads())


class BartClassifier(ClassifierMixin, _Bart):  # type: ignore[misc]
    """BART for two classes (probit). After ``fit``, ``model_`` is the :class:`bartmachine.BartMachine`."""

    classes_: NDArray[Any]

    def __sklearn_tags__(self) -> Any:
        tags = super().__sklearn_tags__()
        tags.classifier_tags.multi_class = False
        return tags

    def fit(self, X: Any, y: Any) -> BartClassifier:
        X, y = self._validated(X, y, reset=True)
        check_classification_targets(y)
        kind = type_of_target(y, input_name="y")
        self.classes_ = np.unique(y)
        if kind != "binary":
            raise ValueError(f"Only binary classification is supported. The type of the target is {kind}.")
        if len(self.classes_) < 2:
            raise ValueError("The response must have two classes, and has one class")
        self._fit(X, y, classification=True)
        return self

    def predict_proba(self, X: Any) -> NDArray[np.float64]:
        """The probabilities of the two classes of ``classes_``."""
        check_is_fitted(self)
        p = self.model_.predict(self._validated(X), num_threads=self._num_threads())
        return np.column_stack([1 - p, p])

    def predict(self, X: Any) -> NDArray[Any]:
        positive = self.predict_proba(X)[:, 1] > 0.5
        labels: NDArray[Any] = self.classes_[positive.astype(int)]
        return labels
