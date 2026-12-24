# The models added since 2.0.0 are faster: their summaries use all cores, and exp, log and the normal cdf are vectorized

## NEWS: Speed
* The summaries (posterior means, standard deviations and intervals) of `bart_machine_causal()`, `bart_machine_survival()`,
  `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()`, `bart_machine_aft_survival()` and the effects of
  `bart_machine_bcf()` use the cores of `set_bart_machine_num_cores()`, in every language. Results are the same bit for bit, for any number of cores.
* The prediction intervals of models whose error variance differs between rows or that have additions to the sampler (`heteroskedastic`,
  `random_intercepts`, `linear_covariates`, censoring) take a fraction of the time, with the same results bit for bit.
* Vectorized `exp`, `log` and normal distribution functions, with the same results bit for bit. Preliminary times on one core: fits with
  `heteroskedastic = TRUE` and ordinal responses take about half the time or less, as do the class probabilities of multiclass probit models,
  `get_projection_weights()` and `bart_machine_aft_survival()`; default classification fits take about a quarter less.

## Evidence (for FINISHED)
- Times, 2026-12-24, both compute slots held, i7-9750H, `3eb4aac` -> `5ca1ee9`, medians of the first of three rounds (three R processes of low
  priority ran during later rounds, which were slower for both versions). On 6 threads: prediction intervals with a mixture of variances 707 -> 125 ms (5.7x), AFT curves
  1,728 -> 138 ms (12.6x), recurrent sums 58 -> 13 ms (4.5x), causal effects 184 -> 64 ms (2.9x), competing risks 131 -> 55 ms (2.4x). On one:
  intervals 3,283 -> 541 ms (6.1x), AFT curves 1,687 -> 482 ms (3.5x); the other three did not change clearly. The bits are the same in every case.
  The times of the fits, of the class probabilities and of the projection weights on one core were not measured again: they stay preliminary.
- Tests, run by the session "V2.3.0 roadmap" on `55fe9e9` (this code plus the rewrite of the normal distribution): engine 30 of 30, address and
  thread sanitizers 26 of 26 each, R tests 4,208 passed, 0 failed, 1 skipped. Bit-identity between `ac4e721`, `a5c75b0` and `55fe9e9`: 9 default and
  26 added fits identical (the added ones with a corrected copy of `bit_identity_fits_added.R`).

ROADMAP needs no change.
