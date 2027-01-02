# Covariates named like a column that the model adds; causal forests impute missing covariates

## NEWS: New options
* `bart_machine_bcf()` takes missing values of the covariates: with the new argument `impute = TRUE` (the default) each covariate that has some is predicted from the other covariates, never from the
  treatment or the response, by a `bartMachine()` model of its own, also in new data. With `impute = FALSE` they are an error, as before. In all languages.

## NEWS: Other
* A numeric covariate with the name of a column that the model adds (`time`, `num_previous`, `time_since`, `treatment`, `propensity_score`, and `propensity` of `bart_machine_bcf()`) is no longer an error:
  it is called `x_<name>` in the trees and variable importances, with a warning. The data, also new data, keep the name. In all languages.

## NEWS: Corrections
* Predictions for new data were wrong, without a warning, for a text (character) column with missing values: a missing value was missing only in the dummies of the levels that the other new rows had, so a
  row's prediction depended on which rows came with it, and that of a saved model differed. Factors were right.
* Predictions for new data were wrong if a numeric column was named like an order of a factor (`g_order_1` beside a factor `g`). In all languages.
* `soft_splits = TRUE`: if predictors explain the response exactly, the error variance exploded and the predictions were wrong or `NaN`.
* A response whose range is above 1e150 or below 1e-150 is refused, as its variance cannot be a number: the draws of sigma^2 were infinite or 0. In all languages.
* Columns of `X` without a name are refused: such models could not be saved or analysed.
* `plot_convergence_diagnostics()` works without burn-in, `check_extrapolation()` for a model without splits, `check_posterior_predictive()` for a model of one draw, and models with a factor of which every
  value is missing can be exported. `cov_importance_test()` and `check_assumption_error_normality()` say that they need `run_in_sample = TRUE`.
* A log-linear model (`multiclass_method = "logit"`, `bart_machine_count()`) whose prior standard deviation is above 100 (a tiny `k`) is refused: its probabilities were `NaN`. In all languages.
* `investigate_var_importance()` and `interaction_investigator()` plot columns of the model matrix that share a name.
* `bartMachineCV()` says to give `k_cvs`, `num_trees_cvs` or `nu_q_cvs` if it is given `k`, `num_trees`, `nu` or `q`. It was an internal error of R.
* Interaction constraints may name a column by its number in the languages that took only names (Go, Java, C#, Julia, PHP, Rust, Stata, Swift, Erlang), so that the column that a model adds can be given if a
  covariate has its name.
* `nonparametric_errors = TRUE` with both `s_sq_y = "var"` and `sig_sq_est`: the other languages gave another model than R, as they forgot the first.
* JavaScript: a number given as `covPriorVec` or `mhProbSteps` is refused. It was ignored.
* **Prediction intervals were too narrow if there were almost as many predictors, as columns of the model matrix, as rows**, and far too narrow with one fewer: the estimate of the error variance from a linear
  regression on them was too small, or 0. With the default `s_sq_y = "mse"`, the variance of the response is used now if the regression leaves fewer than a fifth of the rows as degrees of freedom, as it has
  always been with more predictors than rows. Seeded results change in these cases only. In all languages.
* `s_sq_y = "mse_df"` is new: the squared residuals of that regression divided by its degrees of freedom, the textbook estimate (`"mse"` divides by the number of rows minus 1). In all languages
  (`ols_df` or `OlsDf` where the package has names of its own, `BART_OLS_DF` in C).
* Causal forests (`bart_machine_bcf()`, `bart_machine_causal(method = "bcf")`) whose propensity scores are estimated: the training rows given as new data could get other effects than the fit, as their
  scores were computed in two ways that differ in the last bits. They are computed in one way now, so seeded results change a little. In all languages.
* Predictions from a `data.table` that was changed in place (`set()`, `:=`) were those from before the change; a model fitted to one changed with it.
* `check_assumption_independence()`: the p-values of the tests by groups and by coordinates were 1 if the response was small (a unit of about 1e-6 or less). In all languages.
* Prediction intervals of heteroskedastic, linear, censored and nonparametric-error models were imprecise, or had no width, if the response was tiny or far from 0 for its spread. In all languages.
* **`bartMachine(Xy = ...)` took the last column as the response, whatever its name**, so a data frame whose column `y` was not the last gave a model of another variable, without a warning. The response is
  the column named `y` now, as documented and as in `bartMachineCV()`; without a column of that name it is still the last one, in both functions.
* Predictions and other computations could go on for ever with tens of thousands of predictors on a slow machine: the engine works in slices of a tenth of a second, to look for Ctrl+C, and if the memory of a
  thread took longer than that to prepare, no slice did any work. Seen with `soft_splits = TRUE` and 54,621 predictors. 2.3.0 has the fault too. In all languages.
* `linearity_test()` read beyond the response if it was shorter than `X`; it is an error now.
* Arguments that were accepted without a sense or reached R or C++ unchecked are errors with a message: `sig_sq_est = Inf`, `alpha` of several values in `bartMachineCV()`, scores outside 0 to 1 in
  `bcf_effects()`, `pd_plot(j = 1.5)`, missing values in `new_y` and `num_trees_cvs`, an empty `cov_prior_vec`, and others. `bartMachineCV()` and `k_fold_cv()` take `run_in_sample`.
* `bart_machine_convergence_diagnostics()` of a loaded model says that it needs the training data.
* The survival, count, hurdle and causal models take a column made by `scale()`, as in 2.3.0.
