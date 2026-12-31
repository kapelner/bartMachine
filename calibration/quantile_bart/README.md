# Quantile BART (`quantile = p`): forest_fires and a simulation

`study.R` (its header has the commands). Every fit: 50 trees, 250 burn-in iterations, 1000 draws, 2 chains, otherwise the defaults. The default `k` of quantile models is 5 (2 for
all other models) by the user's decision of 2026-12-24, after these runs: the forest_fires table below is of `k = 2`, the default then, and the simulation has both.

**forest_fires with the new default `k = 5`** was run on 2026-12-26 (3402b03e, 5 partitions): it covers as well as or better than `k = 2` and has the lower interval score
in all four comparisons (second table below).

## Does a pair of quantile models repair the coverage on forest_fires?

`datasets/r_forestfires.csv` (517 fires, the burnt area, 48% zeros) in the 10 folds and with the seeds of `run_forestfires_hetero()` (`calibration/study_sampler.R`),
where the variance forest covered 0.905, and in 4 more partitions. The default and the heteroskedastic models were fitted again, with today's defaults. Out of sample,
means over 5 x 10 folds; the score is the interval score (width plus 2 / alpha times the misses, lower is better). The standard error over the folds of one
partition is 0.010 to 0.022 for the coverage; the partitions share their data, so 5 of them do not make it much smaller.

| response | model | 95%: coverage | width | score | 90%: coverage | width | score |
|---|---|---|---|---|---|---|---|
| y | default | 0.947 | 113 | 364 | 0.935 | 95 | 236 |
| | heteroskedastic | 0.899 | 72 | 360 | 0.881 | 56 | 212 |
| | quantiles 0.025 and 0.975, or 0.05 and 0.95, k = 2 | **0.948** | 90 | 302 | 0.933 | 62 | 183 |
| log(1 + y) | default | 0.946 | 49 | 301 | 0.910 | 31 | 180 |
| | heteroskedastic | 0.935 | 62 | 310 | 0.908 | 35 | 185 |
| | quantiles, k = 2 | 0.907 | 52 | 312 | 0.891 | 43 | 187 |

With `k = 2`: on `y`, yes: the pair covers 0.948 where the variance forest covers 0.899, and has the best interval score of the three models of `y`; at the 90% level it covers a
little too much (0.933). In the partition of the earlier study alone: 0.956 (se 0.010) against 0.898 (0.018) and 0.948 (0.012) for the default. The default model covers as well
as the pair, but with wider intervals that begin far below 0. On `log(1 + y)` the pair is no help: it covers less (0.907) than the normal model there, nearly all of it by
misses above, and that plain model of the logarithm is as good by the interval score as the best model of `y`. The two predictions crossed in at most 0.6% of the rows.
One data set with heavy ties at 0 is weak evidence in general.

The pair with `k = 5` against `k = 2`, same folds and seeds (run of 2026-12-26, which repeats the values of `k = 2` above up to rounding):

| response | k | 95%: coverage | width | score | 90%: coverage | width | score |
|---|---|---|---|---|---|---|---|
| y | 2 | 0.948 | 90 | 302 | 0.933 | 62 | 183 |
| | 5 | 0.952 | 88 | 289 | 0.938 | 59 | 178 |
| log(1 + y) | 2 | 0.907 | 52 | 312 | 0.891 | 43 | 187 |
| | 5 | 0.945 | 69 | 290 | 0.930 | 48 | 178 |

`k = 5` repairs the coverage on `log(1 + y)` at the 95% level, with wider intervals but a better score. At the 90% level it covers a little too much on both scales. The two
predictions crossed in at most 0.7% of the rows.

## Simulation with known quantiles

`y = 2 x1 + sin(2 pi x2) + (0.5 + x3) (E - 1)`, `E ~ Exp(1)`, 5 predictors, 10 replicates, 1000 test rows. The default and the heteroskedastic model give the quantile by
their normal errors. Coverage is of 95% credible intervals of the quantile, on average over the rows.

| n | quantile | RMSE, k = 2 | RMSE, k = 5 | default | heteroskedastic | coverage, k = 2 | coverage, k = 5 |
|---|---|---|---|---|---|---|---|
| 500 | 0.05 | 0.19 | 0.15 | 0.78 | 0.69 | 0.93 | 0.96 |
| | 0.25 | 0.21 | 0.17 | 0.38 | 0.25 | 0.97 | 0.97 |
| | 0.5 | 0.27 | 0.21 | 0.46 | 0.37 | 0.97 | 0.97 |
| | 0.75 | 0.45 | 0.31 | 0.45 | 0.38 | 0.94 | 0.95 |
| | 0.95 | 1.03 | 0.77 | 0.74 | 0.78 | **0.68** | **0.72** |
| 2000 | 0.05 | 0.09 | 0.08 | 0.78 | 0.74 | 0.92 | 0.93 |
| | 0.25 | 0.11 | 0.10 | 0.28 | 0.16 | 0.95 | 0.96 |
| | 0.5 | 0.17 | 0.14 | 0.37 | 0.29 | 0.95 | 0.96 |
| | 0.75 | 0.28 | 0.22 | 0.36 | 0.28 | 0.93 | 0.95 |
| | 0.95 | 0.75 | 0.63 | 0.69 | 0.68 | **0.75** | **0.76** |

- The quantiles are found where the data are dense (the lower ones here), far better than through normal errors.
- The upper tail, with few responses, is hard: with `k = 2` the 0.95 quantile is worse than that of the misspecified normal model, and its credible intervals
  cover 0.68 to 0.75; with `k = 5` it is about as good as the normal models (RMSE 0.77 against 0.74 and 0.78 at n = 500) and the intervals cover 0.72 to 0.76, still far
  too little. Part of it is the asymmetric Laplace likelihood, which is more certain than the data are there: for an exponential tail its variance for a constant
  quantile is `s / (n f)`, about a quarter of the sampling variance `p (1 - p) / (n f^2)` at `p = 0.9`. So the trees overfit and the intervals are too narrow.
- `k = 5` had the lower RMSE in all 10 cells, and its coverage was as close to 0.95 or closer in most. It is therefore the default when `quantile` is given; a `k` that the
  caller gives is always used. The evidence for it is this one simulation. The check loss of `k_fold_cv(quantile = ...)` compares other values.

The correction of the posterior variance of Yang, Wang and He (2016) was tried on these intervals and does not repair them: [`interval_correction/`](interval_correction/README.md).
Refits to resampled records were tried too: they raise the coverage at the 0.95 quantile from 0.71-0.81 to 0.80-0.92, not to 0.95, at the cost of 50 to 100 fits: [`bootstrap/`](bootstrap/README.md).
