# Nonparametric errors against the default and the heteroskedastic model

`study.R` compares `nonparametric_errors = TRUE` (the paper's prior, and once the base measure of the ordinary model's `nu = 3`, `q = 0.9`) with bartMachine's default and with
`heteroskedastic = TRUE`; `tables.R` makes every table (also the coverage of 50% and 90% intervals, the misses on each side and the credible intervals of f). Run on 2026-12-24 with
20 replicates, 200 trees, 4 chains, 250 burn-in iterations and 1,000 draws. y = 10 sin(pi x1 x2) + 5 x3 + e, five uniform predictors, errors with mean 0 and variance 1 (but for the
last setting), 1,000 test rows. r_forestfires has the 10 folds and seeds of `bench-forestfires-hetero` (`../study_sampler.R`; that run, recorded in `../sampler_additions/`, had the older defaults, so the numbers differ).
Means with standard errors in parentheses; the interval score (smaller is better) is the width plus 40 times the distance of a missed response.

## 95% prediction intervals: coverage

| errors | n | default | heteroskedastic | nonparametric | nu 3, q 0.9 |
|---|---|---|---|---|---|
| normal | 250 | 0.939 (0.004) | 0.938 (0.006) | 0.951 (0.003) | 0.943 (0.004) |
| exponential | 250 | 0.945 (0.004) | 0.941 (0.004) | 0.960 (0.003) | 0.961 (0.003) |
| lognormal | 250 | 0.942 (0.004) | 0.939 (0.004) | 0.957 (0.004) | 0.953 (0.004) |
| t, 3 df | 250 | 0.950 (0.002) | 0.944 (0.002) | 0.956 (0.002) | 0.946 (0.002) |
| bimodal | 250 | 0.969 (0.003) | 0.970 (0.003) | 0.978 (0.002) | 0.973 (0.003) |
| sd grows with x4 | 250 | 0.928 (0.004) | 0.956 (0.003) | 0.942 (0.003) | 0.935 (0.003) |
| normal | 1000 | 0.950 (0.002) | 0.949 (0.002) | 0.953 (0.002) | 0.951 (0.002) |
| exponential | 1000 | 0.947 (0.002) | 0.940 (0.002) | 0.972 (0.002) | 0.963 (0.002) |
| lognormal | 1000 | 0.957 (0.002) | 0.943 (0.002) | 0.973 (0.001) | 0.968 (0.002) |
| t, 3 df | 1000 | 0.954 (0.003) | 0.944 (0.002) | 0.948 (0.002) | 0.951 (0.002) |
| bimodal | 1000 | 0.989 (0.001) | 0.988 (0.001) | 0.989 (0.001) | 0.974 (0.001) |
| sd grows with x4 | 1000 | 0.929 (0.002) | 0.960 (0.002) | 0.943 (0.002) | 0.948 (0.002) |
| r_forestfires | 465 | 0.950 (0.009) | 0.913 (0.018) | 0.975 (0.009) | 0.975 (0.009) |

## 95% prediction intervals: width / interval score

| errors | n | default | heteroskedastic | nonparametric | nu 3, q 0.9 |
|---|---|---|---|---|---|
| normal | 250 | 4.43 / 5.58 (0.06) | 4.62 / 5.83 (0.08) | 4.65 / 5.57 (0.05) | 4.53 / 5.61 (0.06) |
| exponential | 250 | 4.55 / 6.52 (0.12) | 4.65 / 6.77 (0.13) | 4.81 / 6.22 (0.10) | 4.79 / 6.07 (0.10) |
| lognormal | 250 | 3.92 / 6.96 (0.21) | 3.87 / 7.10 (0.21) | 4.08 / 6.60 (0.20) | 3.99 / 6.50 (0.20) |
| t, 3 df | 250 | 4.51 / 6.72 (0.24) | 4.57 / 6.93 (0.23) | 4.59 / 6.67 (0.23) | 4.41 / 6.79 (0.23) |
| bimodal | 250 | 4.49 / 4.98 (0.08) | 4.81 / 5.30 (0.07) | 4.72 / 5.14 (0.07) | 4.59 / 5.10 (0.08) |
| sd grows with x4 | 250 | 4.77 / 7.25 (0.11) | 4.63 / 5.61 (0.06) | 5.05 / 7.09 (0.09) | 4.95 / 7.16 (0.08) |
| normal | 1000 | 4.17 / 4.97 (0.04) | 4.25 / 5.09 (0.04) | 4.20 / 4.98 (0.04) | 4.18 / 4.99 (0.04) |
| exponential | 1000 | 4.19 / 6.20 (0.07) | 4.13 / 6.50 (0.08) | 4.43 / 5.38 (0.05) | 4.24 / 5.31 (0.05) |
| lognormal | 1000 | 3.93 / 6.64 (0.18) | 3.51 / 6.80 (0.19) | 3.91 / 5.75 (0.15) | 3.70 / 5.66 (0.16) |
| t, 3 df | 1000 | 4.09 / 6.08 (0.11) | 3.93 / 6.16 (0.12) | 3.81 / 5.99 (0.13) | 3.92 / 6.01 (0.12) |
| bimodal | 1000 | 4.18 / 4.27 (0.01) | 4.31 / 4.43 (0.01) | 3.85 / 3.93 (0.04) | 3.45 / 3.62 (0.01) |
| sd grows with x4 | 1000 | 4.40 / 6.82 (0.08) | 4.08 / 4.73 (0.04) | 4.85 / 6.73 (0.06) | 5.03 / 6.78 (0.05) |
| r_forestfires | 465 | 140 / 376 (85) | 76 / 345 (95) | 103 / 302 (87) | 96 / 298 (86) |

## RMSE of f (r_forestfires: of y)

| errors | n | default | heteroskedastic | nonparametric | nu 3, q 0.9 |
|---|---|---|---|---|---|
| normal | 250 | 0.641 (0.012) | 0.698 (0.015) | 0.640 (0.012) | 0.646 (0.013) |
| exponential | 250 | 0.647 (0.020) | 0.664 (0.020) | 0.579 (0.019) | 0.587 (0.021) |
| lognormal | 250 | 0.610 (0.018) | 0.616 (0.023) | 0.513 (0.015) | 0.529 (0.017) |
| t, 3 df | 250 | 0.648 (0.024) | 0.674 (0.025) | 0.583 (0.016) | 0.625 (0.020) |
| bimodal | 250 | 0.626 (0.018) | 0.703 (0.024) | 0.631 (0.019) | 0.643 (0.020) |
| sd grows with x4 | 250 | 0.673 (0.016) | 0.587 (0.016) | 0.639 (0.015) | 0.664 (0.014) |
| normal | 1000 | 0.395 (0.006) | 0.412 (0.006) | 0.393 (0.006) | 0.398 (0.006) |
| exponential | 1000 | 0.403 (0.006) | 0.391 (0.005) | 0.322 (0.005) | 0.320 (0.004) |
| lognormal | 1000 | 0.426 (0.015) | 0.337 (0.006) | 0.258 (0.005) | 0.252 (0.005) |
| t, 3 df | 1000 | 0.438 (0.017) | 0.386 (0.006) | 0.362 (0.005) | 0.366 (0.005) |
| bimodal | 1000 | 0.394 (0.005) | 0.423 (0.006) | 0.283 (0.012) | 0.250 (0.006) |
| sd grows with x4 | 1000 | 0.486 (0.008) | 0.310 (0.004) | 0.436 (0.007) | 0.447 (0.007) |
| r_forestfires | 465 | 65.7 (12) | 47.3 (15) | 47.0 (14) | 47.0 (14) |

## What it says

- **Normal errors**: nothing is lost (RMSE, width, coverage within the noise of the default's).
- **Skewed and heavy-tailed errors**: the RMSE of f is 10-16% lower at n = 250 and 17-39% lower at n = 1000. For the skewed errors the intervals over-cover (0.957-0.973), with misses
  split more evenly between the sides (the default misses exponential errors 5.2% above and 0.1% below at n = 1000, this model 2.4% and 0.5%), and the interval score is 13% lower at n = 1000.
- **r_forestfires**: the coverage is 0.975 (0.009), where the variance forest's is 0.913 (0.018), so the under-coverage is repaired; it errs on the other side now. The default covers
  0.950 with intervals 36% wider. Ten folds with a few extreme fires decide the interval score, whose differences are within one standard error.
- **Errors whose spread depends on x**: the heteroskedastic model is much better (interval score 4.7 against 6.7), as expected: here one distribution is assumed for all rows.
- **The base measure**: `nu = 3, q = 0.9` is as good or a little better for skewed errors and clearly better for two narrow modes, which the paper's prior (`nu = 10, q = 0.95`) widens:
  the scale of a component is tied to that of all errors together. For heavy tails at n = 250 its RMSE is higher (0.625 against 0.583). The user decided (2026-12-24) that the paper's prior
  stays the default; `?bartMachine` names this setting for narrow clusters.
- **Two modes need the split-merge step.** An earlier version that moved only one record at a time stayed at about one cluster (1.5 on average) with bimodal errors at n = 1000: RMSE 0.398,
  interval score 4.31 (10 replicates), against 0.283 and 3.93 now.

## Time

A fit of the table takes 0.28-0.35 s at n = 250 and 0.9-1.1 s at n = 1000, the default 0.15-0.20 and 0.35-0.49, the heteroskedastic model 0.28-0.38 and 0.9-1.05. With 50 trees, one
chain of 500 iterations on one core (exponential errors):

| n | default | heteroskedastic | nonparametric | clusters |
|---|---|---|---|---|
| 500 | 0.04 s | 0.20 s | 0.18 s | 4.2 |
| 2,000 | 0.11 s | 0.55 s | 0.66 s | 4.0 |
| 8,000 | 0.36 s | 1.87 s | 2.34 s | 6.7 |
| 32,000 | 1.58 s | 7.71 s | 9.77 s | 10.6 |

Prediction intervals of 1,000 rows (6 threads) take 0.3-0.8 s with an even `nu` and 1.2-2.0 s with an odd one, whose t distribution function has no finite sum here.
