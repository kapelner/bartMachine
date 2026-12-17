# The cutoffs of permutation variable selection count the observed proportion

## NEWS: Corrections
* `var_selection_by_permute()` and `var_selection_by_permute_cv()` count the observed inclusion proportion among the null ones, as the p-values of
  `cov_importance_test()` now do (Phipson and Smyth 2010). A variable is selected if at most `alpha * (num_permutations + 1) - 1` null values are at least as
  large as its own: at most 4 of 100 with the defaults. Until now the cutoff was the `1 - alpha` quantile of the null values alone (the definition of Bleich et
  al. 2014), so that the Local and the Global Max procedure could select useless variables at up to 5.9% instead of 5%, and more often with
  fewer permutations; a tie with the Global Max cutoff also selected. The constant of the Global SE procedure is now exact instead of
  found by bisection between 1 and 20, but its error rate is still not bounded by `alpha`. Selections can be smaller than before, also for a given `seed`.
* Both functions warn when `num_permutations` is below `1 / alpha - 1` (19 for `alpha = 0.05`): no variable can then be selected.

## FINISHED: 2.1.0
- [x] The cutoffs of `var_selection_by_permute()` are order statistics that count the observed proportion among the null ones: the 5th largest of 100 null
      values instead of their interpolated 95% quantile. Tests in `test-coverage-selection.R` (each row of a matrix plays the data once, which gives
      the exact error rates of the Local and Global Max rules) and `cpp_tests/test_refits.cpp`. The vignette's
      selection section uses the default 100 permutations now; its text, output and figure were redone.

## ROADMAP
- Rerun the selection part of `calibration/inference/null_rates.R` and renew its two rows in `calibration/inference/README.md`.
