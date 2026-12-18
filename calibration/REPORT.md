# bartMachine calibration study

Commit `local`, 2026-12-15 06:55 UTC. Cells show mean ± standard error over replicates (simulations) or folds (benchmarks).

## Point accuracy (simulated, true f known)

`rel_rmse_*` below 1 means bartMachine is more accurate than `lm` / `randomForest` / `ranger`.

## Uncertainty calibration (simulated)

Nominal coverage is 0.95 for both. `cov_pi_y` is gated; `cov_ci_f` is reported only.

## Classification calibration (simulated, true P(y = 1 | x) known)

## Real benchmark datasets (10-fold cross-validation)

| setting | n | rel_rmse_lm | rel_rmse_rf | rel_rmse_ranger | cov_pi_y | reps |
|---|---|---|---|---|---|---|
| r_boston | 506 | 0.612 ± 0.045 | 0.967 ± 0.047 | 0.964 ± 0.044 | 0.941 ± 0.015 | 10 |
| r_concretedata | 1030 | 0.401 ± 0.015 | 0.806 ± 0.016 | 0.806 ± 0.014 | 0.959 ± 0.006 | 10 |
| r_ozone | 330 | 0.891 ± 0.023 | 0.999 ± 0.010 | 0.999 ± 0.009 | 0.927 ± 0.012 | 10 |
| r_wine_red | 1599 | 0.957 ± 0.007 | 1.102 ± 0.010 | 1.101 ± 0.011 | 0.947 ± 0.006 | 10 |
| r_cpu | 209 | 0.656 ± 0.147 | 0.771 ± 0.123 | 0.652 ± 0.099 | 0.947 ± 0.022 | 10 |
| r_baseballsalary | 337 | 0.977 ± 0.046 | 0.974 ± 0.034 | 0.954 ± 0.034 | 0.902 ± 0.015 | 10 |
| r_triazine | 186 | 0.767 ± 0.048 | 1.059 ± 0.032 | 1.002 ± 0.022 | 0.936 ± 0.017 | 10 |
| r_ankara | 1609 | 0.857 ± 0.017 | 0.964 ± 0.021 | 0.963 ± 0.021 | 0.963 ± 0.007 | 10 |

| setting | n | brier | brier_const | brier_ranger | log_loss | log_loss_const | log_loss_ranger | ece | reps |
|---|---|---|---|---|---|---|---|---|---|
| c_breastcancer | 683 | 0.024 ± 0.003 | 0.228 ± 0.006 | 0.027 ± 0.004 | 0.091 ± 0.012 | 0.649 ± 0.012 | 0.099 ± 0.013 | 0.042 ± 0.003 | 10 |
| c_ionosphere | 351 | 0.064 ± 0.006 | 0.230 ± 0.006 | 0.055 ± 0.006 | 0.244 ± 0.020 | 0.653 ± 0.012 | 0.203 ± 0.018 | 0.112 ± 0.012 | 10 |

## Gate: prediction-interval coverage

| cell | mean coverage | one-sided p | verdict |
|---|---|---|---|
| benchmarks r_boston n=506 | 0.941 | 0.2721 | ok |
| benchmarks r_concretedata n=1030 | 0.959 | 0.9122 | ok |
| benchmarks r_ozone n=330 | 0.927 | 0.0468 | ok |
| benchmarks r_wine_red n=1599 | 0.947 | 0.3031 | ok |
| benchmarks r_cpu n=209 | 0.947 | 0.4496 | ok |
| benchmarks r_baseballsalary n=337 | 0.902 | 0.0048 | ok |
| benchmarks r_triazine n=186 | 0.936 | 0.2169 | ok |
| benchmarks r_ankara n=1609 | 0.963 | 0.9382 | ok |

Gate passed (Bonferroni alpha 0.00125).
