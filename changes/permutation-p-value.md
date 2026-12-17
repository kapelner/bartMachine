# The p-value of cov_importance_test() and linearity_test() counts the model itself

## NEWS: Corrections
* The p-values of `cov_importance_test()` and `linearity_test()` are `(b + 1) / (num_permutations + 1)`, where `b` is the number of permuted
  models that fit at least as well as the model. Until now they were `b / (num_permutations + 1)`, which could be 0 and made the tests reject slightly
  too often (Phipson and Smyth 2010). Every p-value is larger by `1 / (num_permutations + 1)`, about 0.0099 with the default 100 permutations, so results
  just below a significance level can now be above it. The smallest possible p-value is that same `1 / (num_permutations + 1)`.

## FINISHED: 2.1.0
- [x] The permutation p-value of `cov_importance_test()` and `linearity_test()` is (b + 1) / (B + 1) instead of b / (B + 1), which could be 0
      (Phipson and Smyth 2010), in R and in the C and C++ interfaces. Found by the algorithm audit (`permutation-selection#local-20261217.4`). Test in `test-refits.R`; the cutoffs
      of `calibration/inference/` moved with it, so its tables stay. The vignette's numbers, text and five figures were redone: `age` (Pima) is
      now p = 0.059, no longer significant at 5%.

## ROADMAP
- Remove the checked item "The permutation p-value can be 0" (2.2.0, Algorithm Improvements); its id moves to FINISHED.md with the entry above.
