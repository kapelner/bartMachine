# Changelog

## 2.3.0 (unreleased)

The first release, with the engine of bartMachine 2.3 and its model file. Versions follow the engine's major.minor: every 2.3.x holds the
engine of 2.3, gives the same results for a given seed and reads and writes R 2.3's model file; the patch number is this package's own.

- Argument names follow R's 2.1.0 scheme: `conf_level:` (was `coverage:`) in the intervals, plots and wrapper models (and
  `WrapperModel#conf_level`, was `#coverage`), `num_draws_per_row:` (was `draws_per_row:`), `tree_counts` in `rmse_by_num_trees` (the
  positional list and the result's member, was `num_trees`), and `prob_rule:` in `predict_class` (was `threshold:`).
- `Model#summary(labels: nil, prob_rule: 0.5)`, and `to_s`, so `puts model` prints R's `summary()` / `print()` of a model, line for line, from the
  engine (`inspect` stays one line). The vignette shows it for R's summaries.
- `BartMachine.fit_array(x, y, num_models = 10, ...)`: R's `bartMachineArr(bartMachine(x, y, ...), R = num_models)`, the fit and the engine's
  replicates, bit for bit; with `average_prediction` R's `predict_bartMachineArr`. The vignette now has R's "Averaging Several Models".
- `BartMachine.average_prediction(models, x)`: the average of the predictions of several models, by the engine (R's `predict()` of a
  `bartMachineArr`).
- `BartMachine.regression_errors` and `BartMachine.classification_errors`: the errors of predictions as R computes them (L1, L2, RMSE, pseudo
  R^2; the counts, misclassification, Brier score and log loss, with `prob_rule:`), by the engine, so they have R's bits. The vignette and guide use them.
- The averages that R also shows are the engine's (`bart_reduce`), so they have R's bits: the mean shares of `var_importance`
  (an internal helper over the engine's sums and means, not a public method). The vignette's partial-dependence prices use it too.
- The groups of the interaction constraints of the models built on the fits may name the columns that a model adds (`treatment`,
  `propensity_score`, `time`, `num_previous`, `time_since`), as R's do, or number them after the covariates.

- Classification with three or more classes: `BartMachine.fit` makes a `MulticlassModel` when y has more than two classes (as R's `bartMachine()`),
  and `fit_multiclass` with `method:` (`probit_independent`, the default; `sequential`, `probit`), `class_order:`, `reference_class:`,
  `gamma_variance:`, `phi_df:`, `phi_scale:`, `num_mc:`; probabilities, their draws and intervals, `predict_class`, `fit_results`, `errors`,
  `covariances`, Marshal. The file holds the labels of the classes.
- `sample_k:` takes -1 (the engine's new default: for classification only), 0 or 1 as well as true and false; `sparse` is on by default (engine 2.3.0).

- The models built on the fits of bartMachine 2.3.0: `BartMachine.fit_causal`, `fit_survival`, `fit_competing_risks`, `fit_recurrent` and
  `fit_hurdle`, with every option of `fit` and of the engine's wrapper options, progress and interrupts; `CausalModel`, `SurvivalModel` (also
  competing risks), `RecurrentModel` and `HurdleModel` with `predict`, `hazard_ratio`, `summary`, `fit_results`, `estimates`, `save`, `to_bytes`
  and Marshal. Results are Hashes under R's names. Their files are version 3 of the model file, which R reads too.
- `BartMachine.load` and `from_bytes` return the class of a file's kind.
- `Model#save` and `#to_bytes` take `version:`: 2, the default, writes compact trees; 1 the layout of bartMachine 2.2. Files of both versions load.

The first version, on the engine of bartMachine 2.2.0.

- `BartMachine.fit` for regression and classification with every option of the engine, a progress function, and stopping by Ctrl+C, `Timeout` and
  `Thread#raise`.
- Data as a Hash of columns or rows of numbers; factors from Strings and Symbols; missing values.
- Predictions, posterior draws, credible and prediction intervals, partial dependence.
- Draws of sigma^2, split counts, inclusion proportions, interaction counts, convergence diagnostics, the shapes of the trees and the record of
  the sampler.
- Models in the engine's file format, which every language reads, and through `Marshal`.
- Cross-validation over a grid or a list of points (which pairs nu with q as R's `nu_q_cvs`), the permutation test, variable selection, variable
  importance, interactions and the error by number of trees.
- The plots of the R package as `BartMachine::Figure`: PNG files, pixels, or a `ChunkyPNG::Image`.
- The vignette (`guide/vignette.md`), the counterpart of R's, with R's data, settings and seeds and the same numbers, checked by
  `guide/check_vignette.py`.
