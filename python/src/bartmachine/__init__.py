"""Bayesian additive regression trees (BART) for regression and classification, on the C++ engine of the R package bartMachine.

>>> import bartmachine
>>> model = bartmachine.bart_machine(X, y, seed=1, num_chains=4)  # doctest: +SKIP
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
    OrdinalOptions,
    PartialDependence,
    PermutationTest,
    RmseByNumTrees,
    SelectedVariables,
    SelectedVariablesCV,
    VarImportance,
    predict_bart_machine_arr,
    classification_errors,
    k_fold_cv,
    default_options,
    bart_machine,
    bart_machine_arr,
    bart_machine_cv,
    from_bytes,
    interaction_investigator,
    linearity_test,
    bart_machine_load,
    dummify_data,
    ols_residuals,
    cov_importance_test,
    regression_errors,
    rmse_by_num_trees,
    var_selection_by_permute,
    var_selection_by_permute_cv,
    investigate_var_importance,
)
from ._wrappers import (
    CausalModel,
    HurdleModel,
    RecurrentModel,
    SurvivalModel,
    WrapperModel,
    bart_machine_causal,
    bart_machine_competing_risks,
    bart_machine_hurdle,
    bart_machine_recurrent,
    bart_machine_survival,
)
from ._extended import BcfModel, ExtendedModel, bart_machine_bcf, bart_machine_extended, bart_machine_ordinal
from ._checks import AssumptionCheck
from ._multiclass import MulticlassImportance, MulticlassModel, bart_machine_multiclass
from .plots import Figure

__version__ = _version("bartmachine")


def engine_version() -> str:
    """The version of the C++ engine, which is that of the R package it comes from."""
    return _engine_version


def bart_machine_build_info() -> dict[str, str | bool]:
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
    "bart_machine_bcf",
    "bart_machine_causal",
    "bart_machine_competing_risks",
    "bart_machine_extended",
    "bart_machine_hurdle",
    "bart_machine_multiclass",
    "bart_machine_ordinal",
    "bart_machine_recurrent",
    "bart_machine_survival",
    "Convergence",
    "ConvergenceDiagnostics",
    "CrossValidation",
    "CvFit",
    "Figure",
    "Interactions",
    "Interrupted",
    "Options",
    "OrdinalOptions",
    "PartialDependence",
    "PermutationTest",
    "RmseByNumTrees",
    "SelectedVariables",
    "SelectedVariablesCV",
    "VarImportance",
    "predict_bart_machine_arr",
    "bart_machine_build_info",
    "classification_errors",
    "k_fold_cv",
    "default_options",
    "engine_version",
    "bart_machine",
    "bart_machine_arr",
    "bart_machine_cv",
    "from_bytes",
    "interaction_investigator",
    "linearity_test",
    "bart_machine_load",
    "dummify_data",
    "ols_residuals",
    "cov_importance_test",
    "plots",
    "regression_errors",
    "rmse_by_num_trees",
    "var_selection_by_permute",
    "var_selection_by_permute_cv",
    "investigate_var_importance",
]
