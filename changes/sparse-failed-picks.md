# The sparse prior: random numbers in place of expected ones

## NEWS: Corrections
* The sparse prior (`sparse = TRUE`, the default) drew from a slightly wrong posterior when nearly all of the split probability was on predictors that cannot split a node, as with two-valued predictors that were
  used higher up in the tree. There the sampler added the expected number of times that the prior had drawn a predictor in vain, where a random number is right. The effect is too small to see in ordinary fits, but some
  results with a given seed change.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The expected numbers of `Chain::sample_failed_picks()`** (since 2.2.0). After 1,000 and more draws in vain it added to every predictor its expected number of them. For a predictor of small probability that
      number is small (0.3, say) and tells far more about its probability than the 0 or 1 it stands for. Given the time until the first predictor that can split the node, the numbers of the others are independent
      Poisson numbers, and they are now drawn as such; above a million the mean stays, with a relative error of 0.001. Found by the check "exempt from sparse: a large share" of
      `calibration/stationarity/exact_check.R` (`ONLY="exempt"`; 90% of the splits fixed on one two-valued predictor): 192 runs of 200,000 draws in three batches, each with a reference integral of its own, gave
      mean z^2 3.72, largest |z| 5.9 and frequencies off by up to 3%, all in the same direction in the three batches; on the same seeds it is now 1.08 and 2.5. All 12 checks of the sparse prior pass with 32 runs
      (mean z^2 0.66 to 1.88; the two that were highest again with 64 runs and new seeds: 0.61 and 0.83). The 52 fits of `test-fingerprints.R` do not change; of `bindings/reference/`, 14 files do. The Poisson
      generator is that of the posterior predictive checks, now `Rng::poisson()`.
