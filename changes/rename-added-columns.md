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
