## Models built on the fits (2.3.0; reported only, never gated)

bartMachine's wrappers against the truth of each simulation and against the packages that fit the same kind of model (suffix `_bartcause`, `_grf`, `_bart` for BART's surv.bart / crisk.bart / pbart; `_plain`: bartMachine on y itself, `_log1p`: on log(1 + y)). `cov_*` is the coverage of 95% intervals, `time_*` the seconds of the fit and predictions. The competitors run on the first replicates only (see `study_wrappers.R`).

### sim-causal

bartMachine:

| component | setting | n | bias_ate | cov_ate | width_ate | cov_att | cov_atc | rmse_cate | cov_cate | width_cate | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.057 ± 0.007 | 1.000 ± 0.000 | 0.176 ± 0.003 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.097 ± 0.005 | 0.973 ± 0.008 | 0.385 ± 0.004 | 0.803 ± 0.035 | 6 |
| sim-causal | hill | 500 | -0.037 ± 0.057 | 0.833 ± 0.167 | 0.471 ± 0.018 | 1.000 ± 0.000 | 0.833 ± 0.167 | 0.337 ± 0.030 | 0.974 ± 0.018 | 1.607 ± 0.042 | 0.724 ± 0.003 | 6 |
| sim-causal | targeted | 500 | 0.044 ± 0.064 | 0.833 ± 0.167 | 0.557 ± 0.010 | 0.833 ± 0.167 | 1.000 ± 0.000 | 0.381 ± 0.049 | 0.970 ± 0.014 | 1.797 ± 0.046 | 0.711 ± 0.012 | 6 |

bartcause:

| component | setting | n | bias_ate_bartcause | cov_ate_bartcause | width_ate_bartcause | cov_att_bartcause | cov_atc_bartcause | rmse_cate_bartcause | cov_cate_bartcause | width_cate_bartcause | time_bartcause | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.044 ± 0.012 | 1.000 ± 0.000 | 0.171 ± 0.004 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.090 ± 0.003 | 0.958 ± 0.012 | 0.330 ± 0.009 | 4.511 ± 0.480 | 3 |
| sim-causal | hill | 500 | 0.017 ± 0.014 | 1.000 ± 0.000 | 0.442 ± 0.006 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.304 ± 0.012 | 0.975 ± 0.005 | 1.385 ± 0.031 | 3.998 ± 0.195 | 3 |
| sim-causal | targeted | 500 | -0.057 ± 0.137 | 1.000 ± 0.000 | 0.546 ± 0.024 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.487 ± 0.033 | 0.891 ± 0.023 | 1.483 ± 0.042 | 3.527 ± 0.051 | 3 |

grf:

| component | setting | n | bias_ate_grf | cov_ate_grf | width_ate_grf | cov_att_grf | cov_atc_grf | rmse_cate_grf | cov_cate_grf | width_cate_grf | time_grf | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.035 ± 0.012 | 1.000 ± 0.000 | 0.158 ± 0.004 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.095 ± 0.007 | 0.798 ± 0.044 | 0.263 ± 0.012 | 0.357 ± 0.002 | 3 |
| sim-causal | hill | 500 | -0.002 ± 0.026 | 1.000 ± 0.000 | 0.453 ± 0.009 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.401 ± 0.021 | 0.725 ± 0.027 | 0.848 ± 0.008 | 0.369 ± 0.021 | 3 |
| sim-causal | targeted | 500 | 0.509 ± 0.134 | 0.000 ± 0.000 | 0.510 ± 0.021 | 0.333 ± 0.333 | 0.333 ± 0.333 | 0.635 ± 0.066 | 0.499 ± 0.122 | 0.987 ± 0.015 | 0.345 ± 0.015 | 3 |

### sim-survival

bartMachine:

| component | setting | n | rmse_surv | cov_surv | width_surv | rmse_rmst | cov_rmst | width_rmst | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.093 ± 0.004 | 0.991 ± 0.001 | 0.473 ± 0.004 | 0.511 ± 0.027 | 0.997 ± 0.002 | 2.938 ± 0.040 | 1.541 ± 0.019 | 6 |

bart:

| component | setting | n | rmse_surv_bart | cov_surv_bart | width_surv_bart | rmse_rmst_bart | cov_rmst_bart | width_rmst_bart | time_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.089 ± 0.001 | 0.992 ± 0.002 | 0.459 ± 0.002 | 0.474 ± 0.003 | 1.000 ± 0.000 | 2.832 ± 0.049 | 24.983 ± 0.229 | 3 |

### sim-competing-risks

bartMachine:

| component | setting | n | rmse_cif1 | cov_cif1 | rmse_cif2 | cov_cif2 | rmse_surv | cov_surv | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.105 ± 0.005 | 0.987 ± 0.005 | 0.084 ± 0.003 | 0.988 ± 0.005 | 0.100 ± 0.005 | 0.994 ± 0.003 | 2.969 ± 0.040 | 6 |

bart:

| component | setting | n | rmse_cif1_bart | cov_cif1_bart | rmse_cif2_bart | cov_cif2_bart | rmse_surv_bart | cov_surv_bart | time_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.094 ± 0.004 | 0.994 ± 0.005 | 0.088 ± 0.003 | 0.978 ± 0.016 | 0.094 ± 0.006 | 0.998 ± 0.002 | 47.693 ± 0.406 | 3 |

### sim-recurrent

bartMachine:

| component | setting | n | rmse_intensity | cov_intensity | rmse_events | cov_events | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.039 ± 0.002 | 0.989 ± 0.004 | 1.323 ± 0.092 | 0.990 ± 0.010 | 2.601 ± 0.059 | 6 |

bart:

| component | setting | n | rmse_intensity_bart | cov_intensity_bart | rmse_events_bart | cov_events_bart | time_bart | reps |
|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.035 ± 0.002 | 0.985 ± 0.004 | 1.248 ± 0.112 | 0.973 ± 0.018 | 43.854 ± 2.966 | 3 |

### sim-hurdle

bartMachine:

| component | setting | n | rmse_mean | cov_mean | width_mean | cov_pi_y | width_pi_y | mae_pzero | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-hurdle | hurdle | 500 | 0.961 ± 0.054 | 0.997 ± 0.002 | 5.148 ± 0.103 | 0.974 ± 0.003 | 13.332 ± 0.256 | 0.073 ± 0.006 | 0.707 ± 0.027 | 6 |

plain:

| component | setting | n | rmse_mean_plain | cov_mean_plain | width_mean_plain | cov_pi_y_plain | width_pi_y_plain | reps |
|---|---|---|---|---|---|---|---|---|
| sim-hurdle | hurdle | 500 | 1.315 ± 0.074 | 0.990 ± 0.005 | 7.234 ± 0.208 | 0.947 ± 0.003 | 17.397 ± 0.511 | 6 |

### bench-hurdle

bartMachine:

| component | setting | n | rmse | mae | cov_pi_y | width_pi_y | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 54.942 ± 16.171 | 19.264 ± 2.190 | 0.967 ± 0.010 | 97.828 ± 3.069 | 0.671 ± 0.031 | 5 |

plain:

| component | setting | n | rmse_plain | mae_plain | cov_pi_y_plain | width_pi_y_plain | reps |
|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 68.693 ± 14.394 | 27.671 ± 3.439 | 0.946 ± 0.020 | 154.173 ± 11.321 | 5 |

log1p:

| component | setting | n | rmse_log1p | mae_log1p | cov_pi_y_log1p | width_pi_y_log1p | reps |
|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 55.318 ± 16.607 | 13.053 ± 2.196 | 0.946 ± 0.012 | 52.673 ± 1.576 | 5 |

## Gate: prediction-interval coverage in the well-specified simulations

| cell | mean coverage | one-sided p | verdict |
|---|---|---|---|

