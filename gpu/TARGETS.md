# Where else a GPU could help: review of the code since v1.4.2

Made on 2026-12-23 by reading the sources at commit `cca0e8e` (v2.3.0 in development). **Nothing was timed for it.** "Measured" is a time recorded in
FINISHED.md or NEWS.md; everything else, "pays from" above all, is an estimate. Prediction (means, draws, credible intervals) is left out, as the GPU
backend covers it. Files are in `bartMachine/src`.

n: rows; G: posterior draws; T: trees; p: predictors; K: classes or time points; V: plotted values; n*: new rows.

**What became of it**: 1 to 5 have kernels, 6 had one that was slower than the CPU and was removed, and 7 was ruled out by a test
(`sampler_feasibility.cpp`). The measurements are in FINISHED.md, "GPU backend" (2.5.0).

## Ranking

| # | Target | Where | Work | Data out | New code | Pays from (estimate) |
|---|---|---|---|---|---|---|
| 1 | Multiclass probit probabilities | `bart_multinomial.cpp:451, 497, 579` | n G (K T + 91 K cdfs), or n G (K T + 500 (K - 1)) | n K means | Medium | about 1,000 rows |
| 2 | Multiclass partial dependence | `bart_multiclass.cpp:499` | V times #1 | V G K | Small after #1 | a few hundred rows |
| 3 | Summaries of causal, survival and recurrent-event models | `bart_wrappers.cpp:234, 655, 950` | n G per quantity (times K for survival) | summaries, some draws | Small to medium | about 5,000 rows or person-periods |
| 4 | Exact prediction intervals; the mixture version | `bart_summaries.cpp:58, 110`; `bart_augment.cpp:757` | n G (T + about 10 cdfs) | 2 n | Medium | about 5,000 rows |
| 5 | Projection weights | `bart_summaries.cpp:424` | distinct trees times pairs that share a leaf | n n* | Medium | about 1,000 x 1,000 |
| 6 | Ordinary partial dependence | `bart_summaries.cpp:200`, `bart_forest.cpp:257` | n G T, shared by the V values | V G | Medium | 50,000 rows or more |
| 7 | The sampler (fitting) | `bart_chain.cpp` | n per tree update | every update | Very large | 100,000 rows or more, unproven |

None of 1 to 6 needs random numbers on the GPU or feeds a seeded fit. On GPUs without double precision they would agree only to a tolerance.

## Do on the CPU first

These loops are serial or do more work than needed, so they are cheaper to fix than to move:

- The summaries of causal, survival and recurrent-event models (#3), `treatment_effects` (`bart_augment.cpp:828`) and `aft_curves`
  (`bart_wrappers.cpp:800`) use one thread. `parallel_blocks` would spread them over the cores.
- `mixture_intervals` (`bart_augment.cpp:757`: heteroskedastic models and other additions) bisects up to 80 times for each end, about 45 by count, with a
  scalar cdf. `mixture_quantile` takes about 4 vectorized steps and already accepts a precision per draw. Using it should be several times faster, with
  changes in the last digits.

## Notes

1. **Multiclass probit probabilities.** Every row and draw is independent. With K = 4 and 50 trees per forest, the integral costs 364 normal cdfs plus
   products against 200 leaf additions, and correlated probit 1,500 add-compares against 150. The step after the trees dominates, so faster tree sums
   alone help little. The fixed normals can be made on the CPU and uploaded (G x 500 x (K - 1) doubles). These loops call `ForestEvaluator` directly, so the
   hook in `predict()` does not reach them. `multiclass_cross_validate` and `multiclass_permuted_losses` would gain too, but fitting probably dominates there.
2. **Multiclass partial dependence** repeats a full prediction for each value, 256 rows at a time: below the threshold of the GPU, so it needs larger parts.
3. **Summaries.** Measured: an interval takes 7.0 us per row at 1,000 draws, and predicting 100,000 rows took 0.68 s on 4 cores (2.1.0), also about 7 us
   per row. So causal effects (two predictions, three summaries) gain about 2x at most from GPU prediction alone.
4. **Prediction intervals.** Measured: 0.7 s for 20,000 rows on 4 cores. Doing the tree sums and the root finding together avoids moving n x G draws.
5. **Projection weights.** Measured: 32.3 s for 2,000 rows, 200 trees and 1,000 draws on 4 cores. The best ratio of work to data moved, but probably
   used less. It needs a kernel that returns leaves and one that adds up over pairs. Adding in the order of the trees in double could keep the same bits.
6. **Ordinary partial dependence.** Measured: 1.2 s for 50,000 rows and 11 values on 4 cores. The CPU shares one pass among all values, about 6x faster than
   separate predictions. The kernels of `predict()` would lose that, so its algorithm would have to be moved.
7. **Sampler.** Measured (1.4.5, one core): 33 us per tree update at n = 5,000 and 350 us at 50,000. ROADMAP cites up to 200x over one core for Petrillo's
   sampler, the full gain near 1,000,000 rows. It changes seeded draws. Keep ROADMAP's rule: stop if the gain at n = 100,000 is below 3x.

## What already gains, as it calls `predict()`

- **Gains**: posterior draws; the causal and BCF predictions; survival, competing-risk and recurrent-event models; both forests of heteroskedastic models;
  ordinal and other additions. Hurdle models should too, but their code was not read.
- **Goes past it**: `average_prediction` (arrays of models), prediction intervals too large for the cache (`draws_of_forest`), partial dependence, multiclass
  models, and everything that uses `find_leaves`.
- **Kept on the CPU on purpose**: propensity scores and the predictions inside cross-validation (`CpuOnly`), so that seeded models never depend on the hardware.

## Tempting, but better on the CPU

- **Permutation tests, variable selection, cross-validation, the hyperparameter search**: many small fits, better spread over the cores.
- **The Gaussian process of the search**: its matrices are only as large as the number of trials.
- **Least squares (QR)**: it sets the prior of the error variance, so other last bits would change every seeded fit.
- **Same-leaf indicators**: the output is n n* G T numbers, so copying dominates.
- **Moran's I**: more threads or a spatial tree for the neighbour search come first; its permutations use the seeded generator.
- **Convergence diagnostics**: measured 0.6 s for 200 rows and 8,000 draws; mostly sorting, and small.
- **Simulated prediction intervals**: not the default, and tied to the seeded random numbers.
- **Split counts, interactions, Ljung-Box, Durbin-Watson**: too little work.

## Suggested order

The CPU fixes of 3 and 4; quantiles and means reduced on the GPU instead of returning all draws; the multiclass kernel with its partial dependence;
projection weights. Decide on training separately.

## Not looked at

Timings on a GPU, the 13 language packages, the MCP servers, the loops for latent draws and the multinomial sampler, and most of `bart_chain.cpp`.
