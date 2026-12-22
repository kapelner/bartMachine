# Reference

## Fitting and loading

```{eval-rst}
.. autofunction:: bartmachine.fit
.. autoclass:: bartmachine.Options
   :members:
   :undoc-members:
.. autofunction:: bartmachine.default_options
.. autofunction:: bartmachine.load
.. autofunction:: bartmachine.from_bytes
.. autofunction:: bartmachine.engine_version
.. autofunction:: bartmachine.build_info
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
.. autofunction:: bartmachine.model_matrix
.. autofunction:: bartmachine.ols_residuals
.. autofunction:: bartmachine.fit_array
.. autofunction:: bartmachine.average_prediction
.. autoexception:: bartmachine.Interrupted
```

`Interrupted` is raised when a `progress` function stopped the work by returning `False`.

## More than two classes

```{eval-rst}
.. autofunction:: bartmachine.fit_multiclass
.. autoclass:: bartmachine.MulticlassModel
   :members:
.. autoclass:: bartmachine.MulticlassImportance
   :members:
```

## Causal effects, survival, recurrent events and hurdle models

The models built on the fits (R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`,
`bart_machine_recurrent()`, `bart_machine_hurdle()`). Their results are dicts of NumPy arrays by the engine's names; {func}`bartmachine.load` and
{func}`bartmachine.from_bytes` return the class of a file's kind.

```{eval-rst}
.. autofunction:: bartmachine.fit_causal
.. autofunction:: bartmachine.fit_survival
.. autofunction:: bartmachine.fit_competing_risks
.. autofunction:: bartmachine.fit_recurrent
.. autofunction:: bartmachine.fit_hurdle
.. autoclass:: bartmachine.WrapperModel
   :members:
.. autoclass:: bartmachine.CausalModel
   :members: estimates, tidy, augment, predict
.. autoclass:: bartmachine.SurvivalModel
   :members: times, num_events, predict, hazard_ratio
.. autoclass:: bartmachine.RecurrentModel
   :members: times, predict
.. autoclass:: bartmachine.HurdleModel
   :members: predict
```

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise

The models whose sampler does more than the trees (R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`,
`heteroskedastic`, or an ordered factor). {func}`bartmachine.fit` makes them too, when it is given one of these options or an ordered pandas categorical.

```{eval-rst}
.. autofunction:: bartmachine.fit_extended
.. autofunction:: bartmachine.fit_ordinal
.. autoclass:: bartmachine.ExtendedModel
   :members:
```

## Bayesian causal forests

R's `bart_machine_bcf()`.

```{eval-rst}
.. autofunction:: bartmachine.fit_bcf
.. autoclass:: bartmachine.BcfModel
   :members:
```

## Many models

```{eval-rst}
.. autofunction:: bartmachine.cross_validate
.. autoclass:: bartmachine.CrossValidation
   :members:
.. autofunction:: bartmachine.fit_cv
.. autoclass:: bartmachine.CvFit
   :members:
.. autofunction:: bartmachine.permutation_test
.. autofunction:: bartmachine.linearity_test
.. autoclass:: bartmachine.PermutationTest
   :members:
.. autofunction:: bartmachine.select_variables
.. autoclass:: bartmachine.SelectedVariables
   :members:
.. autofunction:: bartmachine.select_variables_cv
.. autoclass:: bartmachine.SelectedVariablesCV
   :members:
.. autofunction:: bartmachine.var_importance
.. autoclass:: bartmachine.VarImportance
   :members:
.. autofunction:: bartmachine.interactions
.. autoclass:: bartmachine.Interactions
   :members:
.. autofunction:: bartmachine.rmse_by_num_trees
.. autoclass:: bartmachine.RmseByNumTrees
   :members:
```

## Errors

The errors of predictions as R computes them, by the engine, so that they have R's bits: for the out-of-fold predictions of `cross_validate`,
predictions of test data, or the fit of a model to its training data.

```{eval-rst}
.. autofunction:: bartmachine.regression_errors
.. autofunction:: bartmachine.classification_errors
```

## Plots

The methods `plot_...` of the models and `plot` of the results draw with matplotlib. The functions of `bartmachine.plots` give the same figures as
a {class}`bartmachine.Figure`, which needs no plotting library.

```{eval-rst}
.. autoclass:: bartmachine.Figure
   :members:
.. automodule:: bartmachine.plots
   :members: convergence_diagnostics, y_vs_yhat, sigsqs_histogram, partial_dependence, PD_QUANTILES
```

## scikit-learn

```{eval-rst}
.. automodule:: bartmachine.sklearn
   :no-members:
.. autoclass:: bartmachine.sklearn.BartRegressor
   :members: fit, predict, prediction_intervals, credible_intervals, posterior, feature_importances_
.. autoclass:: bartmachine.sklearn.BartClassifier
   :members: fit, predict, predict_proba, credible_intervals, posterior, feature_importances_
```

The estimators also have what scikit-learn gives every estimator: `score`, `get_params`, `set_params`.
