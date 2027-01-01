# Reference

## Fitting and loading

```{eval-rst}
.. autofunction:: bartmachine.bart_machine
.. autoclass:: bartmachine.Options
   :members:
   :undoc-members:
.. autofunction:: bartmachine.default_options
.. autofunction:: bartmachine.bart_machine_load
.. autofunction:: bartmachine.from_bytes
.. autofunction:: bartmachine.engine_version
.. autofunction:: bartmachine.bart_machine_build_info
.. autofunction:: bartmachine.set_bart_machine_gpu
.. autofunction:: bartmachine.bart_machine_gpu_status
.. autofunction:: bartmachine.bart_machine_gpu_devices
```

## Models

```{eval-rst}
.. autoclass:: bartmachine.BartMachine
   :members:
.. autoclass:: bartmachine.Convergence
   :members:
.. autoclass:: bartmachine.ConvergenceDiagnostics
   :members:
.. autoclass:: bartmachine.AssumptionCheck
   :members:
.. autoclass:: bartmachine.ModelCheck
   :members:
.. autoclass:: bartmachine.PartialDependence
   :members:
.. autofunction:: bartmachine.dummify_data
.. autofunction:: bartmachine.ols_residuals
.. autofunction:: bartmachine.bart_machine_arr
.. autofunction:: bartmachine.predict_bart_machine_arr
.. autoexception:: bartmachine.Interrupted
```

The checks of fitted models (`check_calibration` and its relatives) are methods of every class of models; a check that a kind of model does not have is refused with R's message.

```{eval-rst}
.. autoclass:: bartmachine._model_checks.ModelChecks
   :members:
```

`Interrupted` is raised when a `progress` function stopped the work by returning `False`.

## Building in the background

R's `wait = FALSE`, with `bart_machine_progress()`, `bart_machine_watch()`, `bart_machine_stop()` and `bart_machine_wait()`.

```{eval-rst}
.. autoclass:: bartmachine.BartMachineBuild
   :members:
.. autoclass:: bartmachine.BuildProgress
   :members:
   :undoc-members:
.. autoclass:: bartmachine.BuildConvergence
   :members:
   :undoc-members:
```

## More than two classes

```{eval-rst}
.. autofunction:: bartmachine.bart_machine_multiclass
.. autoclass:: bartmachine.MulticlassModel
   :members:
.. autoclass:: bartmachine.MulticlassImportance
   :members:
```

## Causal effects, survival, recurrent events, hurdle models and counts

The models built on the fits (R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`,
`bart_machine_recurrent()`, `bart_machine_hurdle()`, `bart_machine_count()`). Their results are dicts of NumPy arrays by the engine's names; {func}`bartmachine.bart_machine_load` and
{func}`bartmachine.from_bytes` return the class of a file's kind.

```{eval-rst}
.. autofunction:: bartmachine.bart_machine_causal
.. autofunction:: bartmachine.bart_machine_survival
.. autofunction:: bartmachine.bart_machine_competing_risks
.. autofunction:: bartmachine.bart_machine_recurrent
.. autofunction:: bartmachine.bart_machine_hurdle
.. autofunction:: bartmachine.bart_machine_count
.. autoclass:: bartmachine.WrapperModel
   :members:
.. autoclass:: bartmachine.CausalModel
   :members: estimates, tidy, augment, predict
.. autoclass:: bartmachine.SurvivalModel
   :members: times, num_events, predict, bart_machine_hazard_ratio
.. autoclass:: bartmachine.RecurrentModel
   :members: times, predict
.. autoclass:: bartmachine.HurdleModel
   :members: predict
.. autoclass:: bartmachine.CountModel
   :members: family, predict
```

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise, nonparametric errors

The models whose sampler does more than the trees (R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
`heteroskedastic`, `nonparametric_errors`, or an ordered factor). {func}`bartmachine.bart_machine` makes them too, when it is given one of these options or an ordered pandas categorical.

```{eval-rst}
.. autofunction:: bartmachine.bart_machine_extended
.. autofunction:: bartmachine.bart_machine_ordinal
.. autoclass:: bartmachine.ExtendedModel
   :members:
```

## Bayesian causal forests

R's `bart_machine_bcf()`.

```{eval-rst}
.. autofunction:: bartmachine.bart_machine_bcf
.. autoclass:: bartmachine.BcfModel
   :members:
```

## Many models

```{eval-rst}
.. autofunction:: bartmachine.k_fold_cv
.. autoclass:: bartmachine.CrossValidation
   :members:
.. autofunction:: bartmachine.bart_machine_cv
.. autoclass:: bartmachine.CvFit
   :members:
.. autofunction:: bartmachine.cov_importance_test
.. autofunction:: bartmachine.linearity_test
.. autoclass:: bartmachine.PermutationTest
   :members:
.. autofunction:: bartmachine.var_selection_by_permute
.. autoclass:: bartmachine.SelectedVariables
   :members:
.. autofunction:: bartmachine.var_selection_by_permute_cv
.. autoclass:: bartmachine.SelectedVariablesCV
   :members:
.. autofunction:: bartmachine.investigate_var_importance
.. autoclass:: bartmachine.VarImportance
   :members:
.. autofunction:: bartmachine.interaction_investigator
.. autoclass:: bartmachine.Interactions
   :members:
.. autofunction:: bartmachine.rmse_by_num_trees
.. autoclass:: bartmachine.RmseByNumTrees
   :members:
```

## Errors

The errors of predictions as R computes them, by the engine, so that they have R's bits: for the out-of-fold predictions of `k_fold_cv`,
predictions of test data, or the fit of a model to its training data.

```{eval-rst}
.. autofunction:: bartmachine.regression_errors
.. autofunction:: bartmachine.classification_errors
```

## Plots

The methods `plot_...` and `pd_plot` of the models and `plot` of the results draw with matplotlib. The functions of `bartmachine.plots` give the same figures as
a {class}`bartmachine.Figure`, which needs no plotting library.

```{eval-rst}
.. autoclass:: bartmachine.Figure
   :members:
.. automodule:: bartmachine.plots
   :members: plot_convergence_diagnostics, plot_y_vs_yhat, sigsqs_histogram, PD_QUANTILES
```

## scikit-learn

```{eval-rst}
.. automodule:: bartmachine.sklearn
   :no-members:
.. autoclass:: bartmachine.sklearn.BartRegressor
   :members: fit, predict, calc_prediction_intervals, calc_credible_intervals, bart_machine_get_posterior, feature_importances_, check_calibration, log_predictive_density, check_systematic_error_regions, check_extrapolation, check_posterior_predictive
.. autoclass:: bartmachine.sklearn.BartClassifier
   :members: fit, predict, predict_proba, calc_credible_intervals, bart_machine_get_posterior, feature_importances_, check_calibration, log_predictive_density, check_systematic_error_regions, check_extrapolation
```

The estimators also have what scikit-learn gives every estimator: `score`, `get_params`, `set_params`.
