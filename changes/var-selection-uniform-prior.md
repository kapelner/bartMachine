# Variable selection by permutation fits its models with uniform split probabilities, in every language

## NEWS: Corrections
* `var_selection_by_permute()` and `var_selection_by_permute_cv()` build their models (on the data and on permuted responses) with
  uniform split probabilities, whatever the prior of the model they are given. With the sparse prior, the default since 2.3.0, they
  found almost nothing: on Friedman's function with 500 rows, the local rule found 1 or 2 of the 5 useful predictors and the global
  rules none, because the sparse prior piles the splits of every model, permuted ones included, onto a few predictors and so raises the
  null cutoffs. The engine now builds the selection models with uniform split probabilities (`bart_refits.cpp`), so the variable selection of every
  language's package is corrected too. Results change only for models fit with `sparse = TRUE`.

## FINISHED: 2.3.0
- [x] Variable selection by permutation with the sparse default: the selection models now use uniform split probabilities, in the engine
      (`with_uniform_splits()` in `bart_refits.cpp`, for `permuted_inclusion_proportions()` and `cross_validate_selection()`, which every
      language reaches; test in `cpp_tests/test_refits.cpp`) and in R's `permutation_settings()`. New monthly study `calibration/inference/var_selection_study.R`
      (`.github/workflows/var-selection-study.yml`). Local check, 25 null data sets and 10 per alternative at n 250 and 500: power
      on Friedman's function 100% (local rule) and 86-98% (global rules), from 0-30% before; with no useful predictor the local rule
      selected 2.4-4.0% of the useless predictors (promise 5%) and the global max rule none; results at the defaults now identical
      to `sparse = FALSE`. CI run 50722003056 (50 data sets per setting): error rates within alpha (local 3.7-4.5%, global max 3-4% of null data
      sets), power on Friedman's function 100% (local) and 89-99% (global rules); the same procedure with dbarts gave the same at 2-10 times the
      CPU time. The help of the selection functions in every language notes that the global rules lose power for weak effects.
