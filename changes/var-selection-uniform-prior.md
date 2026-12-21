# var_selection_by_permute() and var_selection_by_permute_cv() fit their models with uniform split probabilities

## NEWS: Corrections
* `var_selection_by_permute()` and `var_selection_by_permute_cv()` build their models (on the data and on permuted responses) with
  uniform split probabilities, whatever the prior of the model they are given. With the sparse prior, the default since 2.3.0, they
  found almost nothing: on Friedman's function with 500 rows, the local rule found 1 or 2 of the 5 useful predictors and the global
  rules none, because the sparse prior piles the splits of every model, permuted ones included, onto a few predictors and so raises the
  null cutoffs. Results change only for models fit with `sparse = TRUE`.

## FINISHED: 2.3.0
- [x] Variable selection by permutation with the sparse default: the selection models now use uniform split probabilities
      (`permutation_settings()` in `bart_package_builders.R`). New monthly study `calibration/inference/var_selection_study.R`
      (`.github/workflows/var-selection-study.yml`). Local check, 25 null data sets and 10 per alternative at n 250 and 500: power
      on Friedman's function 100% (local rule) and 86-98% (global rules), from 0-30% before; with no useful predictor the local rule
      selected 2.4-4.0% of the useless predictors (promise 5%) and the global max rule none; results at the defaults now identical
      to `sparse = FALSE`.
