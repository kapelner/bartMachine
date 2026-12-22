"""Bayesian additive regression trees (BART) for regression and classification, on the C++ engine of the R package bartMachine.

>>> import bartmachine
>>> model = bartmachine.fit(X, y, seed=1, num_chains=4)  # doctest: +SKIP
>>> model.predict(X_new)                                 # doctest: +SKIP

Estimators for scikit-learn are in :mod:`bartmachine.sklearn`."""
from importlib.metadata import version as _version

from ._core import Interrupted
from ._core import build_info as _build_info
from ._core import engine_version as _engine_version
from . import plots
from ._model import (
    Convergence,
    ConvergenceDiagnostics,
    BartMachine,
    CrossValidation,
    CvFit,
    Interactions,
    Options,
    PermutationTest,
    RmseByNumTrees,
    SelectedVariables,
    SelectedVariablesCV,
    VarImportance,
    average_prediction,
    classification_errors,
    cross_validate,
    default_options,
    fit,
    fit_array,
    fit_cv,
    from_bytes,
    interactions,
    linearity_test,
    load,
    model_matrix,
    ols_residuals,
    permutation_test,
    regression_errors,
    rmse_by_num_trees,
    select_variables,
    select_variables_cv,
    var_importance,
)
from ._wrappers import (
    CausalModel,
    HurdleModel,
    RecurrentModel,
    SurvivalModel,
    WrapperModel,
    fit_causal,
    fit_competing_risks,
    fit_hurdle,
    fit_recurrent,
    fit_survival,
)
from ._extended import BcfModel, ExtendedModel, fit_bcf, fit_extended, fit_ordinal
from ._checks import AssumptionCheck
from ._multiclass import MulticlassImportance, MulticlassModel, fit_multiclass
from .plots import Figure

__version__ = _version("bartmachine")


def engine_version() -> str:
    """The version of the C++ engine, which is that of the R package it comes from."""
    return _engine_version


def build_info() -> dict[str, str | bool]:
    """How the engine of this package was compiled (R's ``bart_machine_build_info()``): ``version``, ``compiler``, ``openmp``, ``kernels`` (the vectorized version
    of the inner loops in use on this processor) and ``fast_math``. Results do not depend on any of them."""
    pairs = (line.split("=", 1) for line in _build_info().splitlines())
    return {"version": _engine_version, **{name: value == "true" if value in ("true", "false") else value for name, value in pairs}}


__all__ = [
    "AssumptionCheck",
    "BartMachine",
    "BcfModel",
    "CausalModel",
    "ExtendedModel",
    "HurdleModel",
    "MulticlassImportance",
    "MulticlassModel",
    "RecurrentModel",
    "SurvivalModel",
    "WrapperModel",
    "fit_bcf",
    "fit_causal",
    "fit_competing_risks",
    "fit_extended",
    "fit_hurdle",
    "fit_multiclass",
    "fit_ordinal",
    "fit_recurrent",
    "fit_survival",
    "Convergence",
    "ConvergenceDiagnostics",
    "CrossValidation",
    "CvFit",
    "Figure",
    "Interactions",
    "Interrupted",
    "Options",
    "PermutationTest",
    "RmseByNumTrees",
    "SelectedVariables",
    "SelectedVariablesCV",
    "VarImportance",
    "average_prediction",
    "build_info",
    "classification_errors",
    "cross_validate",
    "default_options",
    "engine_version",
    "fit",
    "fit_array",
    "fit_cv",
    "from_bytes",
    "interactions",
    "linearity_test",
    "load",
    "model_matrix",
    "ols_residuals",
    "permutation_test",
    "plots",
    "regression_errors",
    "rmse_by_num_trees",
    "select_variables",
    "select_variables_cv",
    "var_importance",
]
