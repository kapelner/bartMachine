"""Bayesian additive regression trees (BART) for regression and classification, on the C++ engine of the R package bartMachine.

>>> import bartmachine
>>> model = bartmachine.bart_machine(X, y, seed=1, num_chains=4)  # doctest: +SKIP
>>> model.predict(X_new)                                 # doctest: +SKIP

Estimators for scikit-learn are in :mod:`bartmachine.sklearn`."""
from importlib.metadata import version as _version

from ._core import Interrupted
from ._core import build_info as _build_info
from ._core import engine_version as _engine_version
from ._core import gpu_devices as _gpu_devices
from ._core import gpu_status as _gpu_status
from ._core import set_gpu as _set_gpu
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
    CountModel,
    HurdleModel,
    RecurrentModel,
    SurvivalModel,
    WrapperModel,
    bart_machine_causal,
    bart_machine_competing_risks,
    bart_machine_count,
    bart_machine_hurdle,
    bart_machine_recurrent,
    bart_machine_survival,
)
from ._extended import BcfModel, ExtendedModel, bart_machine_bcf, bart_machine_extended, bart_machine_ordinal
from ._background import BartMachineBuild, BuildConvergence, BuildProgress
from ._checks import AssumptionCheck
from ._model_checks import ModelCheck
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


def set_bart_machine_gpu(gpu: str = "auto") -> None:
    """Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's ``set_bart_machine_gpu()``):
    ``"auto"`` for the best one there is, ``"nvidia"``, ``"amd"``, ``"intel"``, ``"apple"``, or ``"off"``, with which a process starts. It needs the GPU library,
    whose path is the environment variable ``BARTMACHINE_GPU_LIBRARY``. The CPU does the work whenever a GPU cannot: :func:`bart_machine_gpu_status` says why."""
    _set_gpu(gpu)


def bart_machine_gpu_status() -> str:
    """The GPU that predicted last, or ``CPU`` and why; before the first prediction, what would be used."""
    return _gpu_status()


def bart_machine_gpu_devices() -> list[dict[str, str | bool | int]]:
    """The GPUs that are found, best first: ``name``, ``vendor``, ``backend``, ``precision`` (``"double"`` or ``"single"``), ``integrated`` (part of the processor,
    which ``"auto"`` leaves out) and ``memory`` in bytes. Empty without the GPU library."""
    rows = (line.split("\t") for line in _gpu_devices().splitlines())
    return [{"name": name, "vendor": vendor, "backend": backend, "precision": precision, "integrated": integrated == "true", "memory": int(memory)}
            for name, vendor, backend, precision, integrated, memory in rows]


__all__ = [
    "AssumptionCheck",
    "BartMachine",
    "BartMachineBuild",
    "BuildConvergence",
    "BuildProgress",
    "BcfModel",
    "CausalModel",
    "ExtendedModel",
    "CountModel",
    "HurdleModel",
    "MulticlassImportance",
    "ModelCheck",
    "MulticlassModel",
    "RecurrentModel",
    "SurvivalModel",
    "WrapperModel",
    "bart_machine_bcf",
    "bart_machine_causal",
    "bart_machine_competing_risks",
    "bart_machine_extended",
    "bart_machine_count",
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
    "bart_machine_gpu_devices",
    "bart_machine_gpu_status",
    "set_bart_machine_gpu",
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
