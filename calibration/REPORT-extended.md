# bartMachine calibration study

Commit `fd875dac80fcf9fc1acaeac685d89a2d637c3837`, 2026-12-20 02:27 UTC. Cells show mean ± standard error over replicates (simulations) or folds (real data). `rel_rmse_*` is bartMachine's RMSE divided by `lm`'s / `randomForest`'s / `ranger`'s: below 1 means bartMachine is more accurate. Every bartMachine fit uses 200 trees, 250 burn-in, 1000 draws and the default `dispersed_starts = FALSE` (each chain starts from stumps).

## Simulations: point accuracy (true f known)

## Simulations: uncertainty calibration, well specified (gated)

Constant-variance Gaussian noise, as BART assumes. Nominal coverage 0.95 for both intervals. `cov_ci_f_ranger` is the coverage of ranger's 95% confidence interval (prediction ± 1.96 infinitesimal-jackknife standard errors).

## Simulations: uncertainty calibration, misspecified (reported only)

`sim-hetero`: noise sd rises with x1, so one sigma should over-cover where the noise is low and under-cover where it is high, whatever the pooled coverage. `sim-heavytail`: t(3) noise.

## Simulations: classification calibration (true P(y = 1 | x) known)

Imbalanced (about 7% positives):

## Models built on the fits (2.3.0; reported only, never gated)

bartMachine's wrappers against the truth of each simulation and against the packages that fit the same kind of model (suffix `_bartcause`, `_grf`, `_bart` for BART's surv.bart / crisk.bart / pbart; `_plain`: bartMachine on y itself, `_log1p`: on log(1 + y)). `cov_*` is the coverage of 95% intervals, `time_*` the seconds of the fit and predictions. The competitors run on the first replicates only (see `study_wrappers.R`).

### sim-causal

bartMachine:

| component | setting | n | bias_ate | cov_ate | width_ate | cov_att | cov_atc | rmse_cate | cov_cate | width_cate | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.018 ± 0.004 | 0.960 ± 0.020 | 0.173 ± 0.001 | 0.990 ± 0.010 | 0.940 ± 0.024 | 0.092 ± 0.002 | 0.947 ± 0.005 | 0.347 ± 0.003 | 0.790 ± 0.003 | 100 |
| sim-causal | hill | 500 | -0.033 ± 0.010 | 0.970 ± 0.017 | 0.451 ± 0.002 | 0.990 ± 0.010 | 0.950 ± 0.022 | 0.345 ± 0.006 | 0.979 ± 0.002 | 1.664 ± 0.010 | 0.751 ± 0.003 | 100 |
| sim-causal | targeted | 500 | 0.039 ± 0.014 | 0.950 ± 0.022 | 0.558 ± 0.005 | 0.930 ± 0.026 | 0.980 ± 0.014 | 0.365 ± 0.007 | 0.986 ± 0.002 | 1.921 ± 0.015 | 0.744 ± 0.004 | 100 |

bartcause:

| component | setting | n | bias_ate_bartcause | cov_ate_bartcause | width_ate_bartcause | cov_att_bartcause | cov_atc_bartcause | rmse_cate_bartcause | cov_cate_bartcause | width_cate_bartcause | time_bartcause | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.048 ± 0.010 | 1.000 ± 0.000 | 0.172 ± 0.002 | 1.000 ± 0.000 | 0.800 ± 0.133 | 0.099 ± 0.004 | 0.929 ± 0.015 | 0.333 ± 0.005 | 3.351 ± 0.020 | 10 |
| sim-causal | hill | 500 | -0.032 ± 0.036 | 0.900 ± 0.100 | 0.442 ± 0.010 | 0.900 ± 0.100 | 0.900 ± 0.100 | 0.342 ± 0.017 | 0.961 ± 0.015 | 1.426 ± 0.036 | 3.184 ± 0.053 | 10 |
| sim-causal | targeted | 500 | -0.023 ± 0.044 | 1.000 ± 0.000 | 0.545 ± 0.009 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.395 ± 0.028 | 0.948 ± 0.016 | 1.561 ± 0.030 | 3.081 ± 0.016 | 10 |

grf:

| component | setting | n | bias_ate_grf | cov_ate_grf | width_ate_grf | cov_att_grf | cov_atc_grf | rmse_cate_grf | cov_cate_grf | width_cate_grf | time_grf | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.040 ± 0.009 | 0.900 ± 0.100 | 0.160 ± 0.002 | 1.000 ± 0.000 | 0.700 ± 0.153 | 0.106 ± 0.004 | 0.762 ± 0.022 | 0.263 ± 0.007 | 0.283 ± 0.002 | 10 |
| sim-causal | hill | 500 | -0.011 ± 0.041 | 0.900 ± 0.100 | 0.452 ± 0.006 | 0.900 ± 0.100 | 0.900 ± 0.100 | 0.420 ± 0.015 | 0.708 ± 0.020 | 0.851 ± 0.011 | 0.297 ± 0.013 | 10 |
| sim-causal | targeted | 500 | 0.418 ± 0.049 | 0.100 ± 0.100 | 0.505 ± 0.011 | 0.500 ± 0.167 | 0.400 ± 0.163 | 0.555 ± 0.034 | 0.609 ± 0.050 | 1.010 ± 0.022 | 0.289 ± 0.003 | 10 |

### sim-survival

bartMachine:

| component | setting | n | rmse_surv | cov_surv | width_surv | rmse_rmst | cov_rmst | width_rmst | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.096 ± 0.001 | 0.983 ± 0.001 | 0.451 ± 0.002 | 0.522 ± 0.007 | 0.993 ± 0.001 | 2.770 ± 0.011 | 0.850 ± 0.002 | 100 |

bart:

| component | setting | n | rmse_surv_bart | cov_surv_bart | width_surv_bart | rmse_rmst_bart | cov_rmst_bart | width_rmst_bart | time_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.095 ± 0.003 | 0.988 ± 0.002 | 0.456 ± 0.004 | 0.514 ± 0.020 | 0.999 ± 0.001 | 2.814 ± 0.031 | 11.572 ± 0.097 | 10 |

### sim-competing-risks

bartMachine:

| component | setting | n | rmse_cif1 | cov_cif1 | rmse_cif2 | cov_cif2 | rmse_surv | cov_surv | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.101 ± 0.001 | 0.991 ± 0.001 | 0.092 ± 0.001 | 0.984 ± 0.002 | 0.096 ± 0.001 | 0.995 ± 0.001 | 2.940 ± 0.010 | 100 |

bart:

| component | setting | n | rmse_cif1_bart | cov_cif1_bart | rmse_cif2_bart | cov_cif2_bart | rmse_surv_bart | cov_surv_bart | time_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.101 ± 0.003 | 0.993 ± 0.002 | 0.083 ± 0.002 | 0.985 ± 0.006 | 0.093 ± 0.004 | 0.995 ± 0.002 | 36.147 ± 0.113 | 10 |

### sim-recurrent

bartMachine:

| component | setting | n | rmse_intensity | cov_intensity | rmse_events | cov_events | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.029 ± 0.000 | 0.995 ± 0.001 | 0.985 ± 0.021 | 0.993 ± 0.001 | 2.072 ± 0.006 | 100 |

bart:

| component | setting | n | rmse_intensity_bart | cov_intensity_bart | rmse_events_bart | cov_events_bart | time_bart | reps |
|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.037 ± 0.001 | 0.988 ± 0.002 | 1.240 ± 0.059 | 0.986 ± 0.007 | 23.602 ± 0.111 | 10 |

### sim-hurdle

bartMachine:

| component | setting | n | rmse_mean | cov_mean | width_mean | cov_pi_y | width_pi_y | mae_pzero | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-hurdle | hurdle | 500 | 0.888 ± 0.014 | 0.996 ± 0.001 | 4.653 ± 0.031 | 0.973 ± 0.001 | 13.440 ± 0.081 | 0.061 ± 0.001 | 0.589 ± 0.004 | 100 |

plain:

| component | setting | n | rmse_mean_plain | cov_mean_plain | width_mean_plain | cov_pi_y_plain | width_pi_y_plain | reps |
|---|---|---|---|---|---|---|---|---|
| sim-hurdle | hurdle | 500 | 1.466 ± 0.029 | 0.983 ± 0.001 | 7.624 ± 0.125 | 0.946 ± 0.001 | 17.360 ± 0.128 | 100 |

### bench-hurdle

bartMachine:

| component | setting | n | rmse | mae | cov_pi_y | width_pi_y | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 46.486 ± 14.608 | 19.078 ± 2.750 | 0.965 ± 0.009 | 96.558 ± 2.420 | 0.768 ± 0.014 | 10 |

plain:

| component | setting | n | rmse_plain | mae_plain | cov_pi_y_plain | width_pi_y_plain | reps |
|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 60.324 ± 13.223 | 24.945 ± 3.199 | 0.938 ± 0.015 | 128.266 ± 5.232 | 10 |

log1p:

| component | setting | n | rmse_log1p | mae_log1p | cov_pi_y_log1p | width_pi_y_log1p | reps |
|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 45.847 ± 15.104 | 13.019 ± 2.920 | 0.946 ± 0.013 | 51.052 ± 0.921 | 10 |

## Other BART packages (reported only, never gated)

The other general-purpose BART implementations on CRAN, fit by `calibration/competitors.R` on the same data (see that file for the settings matched to bartMachine's 200 trees, 250 burn-in and 1000 draws; bartMachine and bartMachineCV start every chain from stumps, the default `dispersed_starts = FALSE`), plus bartMachineCV (bartMachine tuned by cross-validation on the training data, from the -cv shards). In the simulations they run on the first replicates only (`--competitor-reps`), and on some real datasets on the first folds only; bartMachine's column is averaged over those same replicates or folds. RMSE ratio is bartMachine's RMSE divided by the package's: below 1 means bartMachine is more accurate. Seconds are wall time for one fit plus prediction (and intervals), on the CI runner's cores. CPU seconds add up all the fit's threads, so CPU / wall seconds is the number of cores it kept busy. Peak memory (MB) is measured on the first replicate of each cell only: that fit is run once more in a fresh R process, whose peak resident memory above its size before the fit (package and data loaded) is the fit's own, R and compiled allocations alike (in the study's process, memory freed by earlier fits would be reused unseen), or R's own exact count of its heap if that is larger; "of which R's heap" is that count, from the same run. The saved model size is that of a model which, saved and read back, predicts new data exactly as the original (checked for each package), without the posterior draws of the fitted values some packages store; BayesTree keeps no model to predict with, so it has none. Effective samples per second divide the median bulk ESS of f(x) over the test rows by the fit's seconds: the speed of useful draws, which a sampler that is fast but mixes slowly does not get credit for. An empty cell means the package does not provide that quantity or was not run there.

Competitor fits: 2276 attempted, 2276 succeeded, **0 timed out** (limit 1200 s per fit), 0 failed otherwise.

| package | attempted | succeeded | timed out | other failures |
|---|---|---|---|---|
| mbart | 64 | 64 | 0 | 0 |
| mbart2 | 52 | 52 | 0 | 0 |
| mnp | 450 | 450 | 0 | 0 |
| mnpi | 570 | 570 | 0 | 0 |
| ranger | 570 | 570 | 0 | 0 |
| seq | 570 | 570 | 0 | 0 |

## Additions to the sampler and second forests (2.3.0)

Metrics carry the fit as a suffix (bartmachine: with the addition; bartmachine_plain: without; others: the R package of that name). Coverage is of 95% intervals against the simulation's truth.

### sim-linear-part

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| linear-plus-nonlinear | 500 | beta_bias_bartmachine | -0.004 | 0.005 | 100 |
| linear-plus-nonlinear | 500 | beta_coverage_bartmachine | 0.950 | 0.015 | 100 |
| linear-plus-nonlinear | 500 | ci_coverage_bartmachine | 0.994 | 0.000 | 100 |
| linear-plus-nonlinear | 500 | ci_coverage_bartmachine_plain | 0.993 | 0.000 | 100 |
| linear-plus-nonlinear | 500 | ci_coverage_stan4bart | 0.971 | 0.004 | 10 |
| linear-plus-nonlinear | 500 | ci_width_bartmachine | 1.171 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | ci_width_bartmachine_plain | 1.302 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | ci_width_stan4bart | 1.073 | 0.015 | 10 |
| linear-plus-nonlinear | 500 | pi_coverage_bartmachine | 0.948 | 0.001 | 100 |
| linear-plus-nonlinear | 500 | pi_coverage_bartmachine_plain | 0.947 | 0.001 | 100 |
| linear-plus-nonlinear | 500 | pi_coverage_stan4bart | 0.948 | 0.004 | 10 |
| linear-plus-nonlinear | 500 | pi_width_bartmachine | 2.111 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | pi_width_bartmachine_plain | 2.140 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | pi_width_stan4bart | 2.180 | 0.016 | 10 |
| linear-plus-nonlinear | 500 | rmse_f_bartmachine | 0.204 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | rmse_f_bartmachine_plain | 0.235 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | rmse_f_stan4bart | 0.242 | 0.008 | 10 |
| linear-plus-nonlinear | 500 | seconds_bartmachine | 0.310 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | seconds_bartmachine_plain | 0.260 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | seconds_stan4bart | 4.805 | 0.049 | 10 |
| linear-plus-nonlinear | 2000 | beta_bias_bartmachine | -0.008 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | beta_coverage_bartmachine | 0.930 | 0.017 | 100 |
| linear-plus-nonlinear | 2000 | ci_coverage_bartmachine | 0.994 | 0.000 | 100 |
| linear-plus-nonlinear | 2000 | ci_coverage_bartmachine_plain | 0.993 | 0.000 | 100 |
| linear-plus-nonlinear | 2000 | ci_coverage_stan4bart | 0.989 | 0.001 | 10 |
| linear-plus-nonlinear | 2000 | ci_width_bartmachine | 0.730 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | ci_width_bartmachine_plain | 0.818 | 0.002 | 100 |
| linear-plus-nonlinear | 2000 | ci_width_stan4bart | 0.760 | 0.004 | 10 |
| linear-plus-nonlinear | 2000 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | pi_coverage_bartmachine_plain | 0.949 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | pi_coverage_stan4bart | 0.946 | 0.002 | 10 |
| linear-plus-nonlinear | 2000 | pi_width_bartmachine | 2.021 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | pi_width_bartmachine_plain | 2.040 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | pi_width_stan4bart | 2.029 | 0.010 | 10 |
| linear-plus-nonlinear | 2000 | rmse_f_bartmachine | 0.127 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | rmse_f_bartmachine_plain | 0.147 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | rmse_f_stan4bart | 0.145 | 0.003 | 10 |
| linear-plus-nonlinear | 2000 | seconds_bartmachine | 0.785 | 0.005 | 100 |
| linear-plus-nonlinear | 2000 | seconds_bartmachine_plain | 0.626 | 0.004 | 100 |
| linear-plus-nonlinear | 2000 | seconds_stan4bart | 8.522 | 0.074 | 10 |
| sim-linear | 500 | beta_bias_bartmachine | 0.001 | 0.004 | 100 |
| sim-linear | 500 | beta_coverage_bartmachine | 0.958 | 0.009 | 100 |
| sim-linear | 500 | ci_coverage_bartmachine | 0.998 | 0.000 | 100 |
| sim-linear | 500 | ci_coverage_bartmachine_plain | 0.998 | 0.000 | 100 |
| sim-linear | 500 | ci_coverage_stan4bart | 0.996 | 0.002 | 10 |
| sim-linear | 500 | ci_width_bartmachine | 1.098 | 0.005 | 100 |
| sim-linear | 500 | ci_width_bartmachine_plain | 1.202 | 0.005 | 100 |
| sim-linear | 500 | ci_width_stan4bart | 0.785 | 0.007 | 10 |
| sim-linear | 500 | pi_coverage_bartmachine | 0.950 | 0.001 | 100 |
| sim-linear | 500 | pi_coverage_bartmachine_plain | 0.946 | 0.001 | 100 |
| sim-linear | 500 | pi_coverage_stan4bart | 0.946 | 0.002 | 10 |
| sim-linear | 500 | pi_width_bartmachine | 2.078 | 0.007 | 100 |
| sim-linear | 500 | pi_width_bartmachine_plain | 2.075 | 0.006 | 100 |
| sim-linear | 500 | pi_width_stan4bart | 2.014 | 0.015 | 10 |
| sim-linear | 500 | rmse_f_bartmachine | 0.172 | 0.002 | 100 |
| sim-linear | 500 | rmse_f_bartmachine_plain | 0.193 | 0.002 | 100 |
| sim-linear | 500 | rmse_f_stan4bart | 0.134 | 0.004 | 10 |
| sim-linear | 500 | seconds_bartmachine | 0.311 | 0.002 | 100 |
| sim-linear | 500 | seconds_bartmachine_plain | 0.262 | 0.002 | 100 |
| sim-linear | 500 | seconds_stan4bart | 4.645 | 0.014 | 10 |
| sim-linear | 2000 | beta_bias_bartmachine | -0.002 | 0.002 | 100 |
| sim-linear | 2000 | beta_coverage_bartmachine | 0.968 | 0.008 | 100 |
| sim-linear | 2000 | ci_coverage_bartmachine | 0.997 | 0.000 | 100 |
| sim-linear | 2000 | ci_coverage_bartmachine_plain | 0.995 | 0.000 | 100 |
| sim-linear | 2000 | ci_coverage_stan4bart | 0.998 | 0.000 | 10 |
| sim-linear | 2000 | ci_width_bartmachine | 0.714 | 0.003 | 100 |
| sim-linear | 2000 | ci_width_bartmachine_plain | 0.761 | 0.003 | 100 |
| sim-linear | 2000 | ci_width_stan4bart | 0.574 | 0.004 | 10 |
| sim-linear | 2000 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| sim-linear | 2000 | pi_coverage_bartmachine_plain | 0.947 | 0.001 | 100 |
| sim-linear | 2000 | pi_coverage_stan4bart | 0.944 | 0.002 | 10 |
| sim-linear | 2000 | pi_width_bartmachine | 2.015 | 0.003 | 100 |
| sim-linear | 2000 | pi_width_bartmachine_plain | 2.018 | 0.003 | 100 |
| sim-linear | 2000 | pi_width_stan4bart | 1.996 | 0.006 | 10 |
| sim-linear | 2000 | rmse_f_bartmachine | 0.113 | 0.001 | 100 |
| sim-linear | 2000 | rmse_f_bartmachine_plain | 0.127 | 0.001 | 100 |
| sim-linear | 2000 | rmse_f_stan4bart | 0.093 | 0.002 | 10 |
| sim-linear | 2000 | seconds_bartmachine | 0.791 | 0.004 | 100 |
| sim-linear | 2000 | seconds_bartmachine_plain | 0.631 | 0.004 | 100 |
| sim-linear | 2000 | seconds_stan4bart | 8.187 | 0.039 | 10 |

### sim-grouped

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| random-intercepts-20-groups | 500 | b_cor_bartmachine | 0.973 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | ci_coverage_bartmachine | 0.983 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | ci_coverage_bartmachine_plain | 0.980 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | ci_coverage_rbart_vi | 0.813 | 0.012 | 10 |
| random-intercepts-20-groups | 500 | ci_coverage_stan4bart | 0.979 | 0.003 | 10 |
| random-intercepts-20-groups | 500 | ci_width_bartmachine | 2.763 | 0.011 | 100 |
| random-intercepts-20-groups | 500 | ci_width_bartmachine_plain | 2.828 | 0.010 | 100 |
| random-intercepts-20-groups | 500 | ci_width_rbart_vi | 3.018 | 0.040 | 10 |
| random-intercepts-20-groups | 500 | ci_width_stan4bart | 3.074 | 0.039 | 10 |
| random-intercepts-20-groups | 500 | pi_coverage_bartmachine | 0.944 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | pi_coverage_bartmachine_plain | 0.945 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | pi_coverage_rbart_vi | 0.857 | 0.007 | 10 |
| random-intercepts-20-groups | 500 | pi_coverage_stan4bart | 0.941 | 0.005 | 10 |
| random-intercepts-20-groups | 500 | pi_width_bartmachine | 4.398 | 0.015 | 100 |
| random-intercepts-20-groups | 500 | pi_width_bartmachine_plain | 4.477 | 0.016 | 100 |
| random-intercepts-20-groups | 500 | pi_width_rbart_vi | 4.526 | 0.076 | 10 |
| random-intercepts-20-groups | 500 | pi_width_stan4bart | 4.623 | 0.088 | 10 |
| random-intercepts-20-groups | 500 | rmse_f_bartmachine | 0.565 | 0.004 | 100 |
| random-intercepts-20-groups | 500 | rmse_f_bartmachine_plain | 0.598 | 0.004 | 100 |
| random-intercepts-20-groups | 500 | rmse_f_rbart_vi | 1.137 | 0.037 | 10 |
| random-intercepts-20-groups | 500 | rmse_f_stan4bart | 0.646 | 0.019 | 10 |
| random-intercepts-20-groups | 500 | seconds_bartmachine | 0.313 | 0.003 | 100 |
| random-intercepts-20-groups | 500 | seconds_bartmachine_plain | 0.272 | 0.002 | 100 |
| random-intercepts-20-groups | 500 | seconds_rbart_vi | 2.170 | 0.006 | 10 |
| random-intercepts-20-groups | 500 | seconds_stan4bart | 7.342 | 0.044 | 10 |
| random-intercepts-20-groups | 500 | tau_sq_covered_bartmachine | 0.820 | 0.039 | 100 |
| random-intercepts-20-groups | 500 | tau_sq_mean_bartmachine | 1.587 | 0.037 | 100 |
| random-intercepts-20-groups | 2000 | b_cor_bartmachine | 0.994 | 0.000 | 100 |
| random-intercepts-20-groups | 2000 | ci_coverage_bartmachine | 0.985 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | ci_coverage_bartmachine_plain | 0.985 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | ci_coverage_rbart_vi | 0.659 | 0.025 | 10 |
| random-intercepts-20-groups | 2000 | ci_coverage_stan4bart | 0.982 | 0.002 | 10 |
| random-intercepts-20-groups | 2000 | ci_width_bartmachine | 1.754 | 0.004 | 100 |
| random-intercepts-20-groups | 2000 | ci_width_bartmachine_plain | 1.784 | 0.004 | 100 |
| random-intercepts-20-groups | 2000 | ci_width_rbart_vi | 2.091 | 0.081 | 10 |
| random-intercepts-20-groups | 2000 | ci_width_stan4bart | 1.853 | 0.007 | 10 |
| random-intercepts-20-groups | 2000 | pi_coverage_bartmachine | 0.950 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | pi_coverage_bartmachine_plain | 0.952 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | pi_coverage_rbart_vi | 0.850 | 0.008 | 10 |
| random-intercepts-20-groups | 2000 | pi_coverage_stan4bart | 0.953 | 0.002 | 10 |
| random-intercepts-20-groups | 2000 | pi_width_bartmachine | 4.153 | 0.006 | 100 |
| random-intercepts-20-groups | 2000 | pi_width_bartmachine_plain | 4.181 | 0.006 | 100 |
| random-intercepts-20-groups | 2000 | pi_width_rbart_vi | 4.295 | 0.048 | 10 |
| random-intercepts-20-groups | 2000 | pi_width_stan4bart | 4.221 | 0.017 | 10 |
| random-intercepts-20-groups | 2000 | rmse_f_bartmachine | 0.345 | 0.002 | 100 |
| random-intercepts-20-groups | 2000 | rmse_f_bartmachine_plain | 0.349 | 0.002 | 100 |
| random-intercepts-20-groups | 2000 | rmse_f_rbart_vi | 1.098 | 0.043 | 10 |
| random-intercepts-20-groups | 2000 | rmse_f_stan4bart | 0.376 | 0.005 | 10 |
| random-intercepts-20-groups | 2000 | seconds_bartmachine | 0.768 | 0.003 | 100 |
| random-intercepts-20-groups | 2000 | seconds_bartmachine_plain | 0.631 | 0.003 | 100 |
| random-intercepts-20-groups | 2000 | seconds_rbart_vi | 4.523 | 0.018 | 10 |
| random-intercepts-20-groups | 2000 | seconds_stan4bart | 23.114 | 0.532 | 10 |
| random-intercepts-20-groups | 2000 | tau_sq_covered_bartmachine | 0.770 | 0.042 | 100 |
| random-intercepts-20-groups | 2000 | tau_sq_mean_bartmachine | 1.598 | 0.036 | 100 |

### sim-aft

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| aft-light-censoring | 500 | ci_coverage_abart | 0.996 | 0.001 | 10 |
| aft-light-censoring | 500 | ci_coverage_bartmachine | 0.994 | 0.001 | 100 |
| aft-light-censoring | 500 | ci_coverage_bartmachine_ignoring_censoring | 0.979 | 0.001 | 100 |
| aft-light-censoring | 500 | ci_width_abart | 1.152 | 0.039 | 10 |
| aft-light-censoring | 500 | ci_width_bartmachine | 1.111 | 0.013 | 100 |
| aft-light-censoring | 500 | ci_width_bartmachine_ignoring_censoring | 1.243 | 0.020 | 100 |
| aft-light-censoring | 500 | pi_coverage_abart | 0.994 | 0.001 | 10 |
| aft-light-censoring | 500 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| aft-light-censoring | 500 | pi_coverage_bartmachine_ignoring_censoring | 0.983 | 0.001 | 100 |
| aft-light-censoring | 500 | pi_width_abart | 2.979 | 0.063 | 10 |
| aft-light-censoring | 500 | pi_width_bartmachine | 2.100 | 0.007 | 100 |
| aft-light-censoring | 500 | pi_width_bartmachine_ignoring_censoring | 2.737 | 0.024 | 100 |
| aft-light-censoring | 500 | rmse_f_abart | 0.173 | 0.005 | 10 |
| aft-light-censoring | 500 | rmse_f_bartmachine | 0.194 | 0.003 | 100 |
| aft-light-censoring | 500 | rmse_f_bartmachine_ignoring_censoring | 0.267 | 0.004 | 100 |
| aft-light-censoring | 500 | seconds_abart | 11.128 | 0.096 | 10 |
| aft-light-censoring | 500 | seconds_bartmachine | 0.177 | 0.001 | 100 |
| aft-light-censoring | 500 | seconds_bartmachine_ignoring_censoring | 0.157 | 0.001 | 100 |
| aft-light-censoring | 500 | share_censored | 0.138 | 0.001 | 100 |
| aft-light-censoring | 2000 | ci_coverage_abart | 0.998 | 0.001 | 10 |
| aft-light-censoring | 2000 | ci_coverage_bartmachine | 0.994 | 0.000 | 100 |
| aft-light-censoring | 2000 | ci_coverage_bartmachine_ignoring_censoring | 0.954 | 0.002 | 100 |
| aft-light-censoring | 2000 | ci_width_abart | 0.839 | 0.011 | 10 |
| aft-light-censoring | 2000 | ci_width_bartmachine | 0.768 | 0.004 | 100 |
| aft-light-censoring | 2000 | ci_width_bartmachine_ignoring_censoring | 0.922 | 0.007 | 100 |
| aft-light-censoring | 2000 | pi_coverage_abart | 0.993 | 0.001 | 10 |
| aft-light-censoring | 2000 | pi_coverage_bartmachine | 0.950 | 0.001 | 100 |
| aft-light-censoring | 2000 | pi_coverage_bartmachine_ignoring_censoring | 0.987 | 0.000 | 100 |
| aft-light-censoring | 2000 | pi_width_abart | 2.872 | 0.037 | 10 |
| aft-light-censoring | 2000 | pi_width_bartmachine | 2.025 | 0.003 | 100 |
| aft-light-censoring | 2000 | pi_width_bartmachine_ignoring_censoring | 2.739 | 0.011 | 100 |
| aft-light-censoring | 2000 | rmse_f_abart | 0.123 | 0.004 | 10 |
| aft-light-censoring | 2000 | rmse_f_bartmachine | 0.136 | 0.001 | 100 |
| aft-light-censoring | 2000 | rmse_f_bartmachine_ignoring_censoring | 0.233 | 0.002 | 100 |
| aft-light-censoring | 2000 | seconds_abart | 25.751 | 0.081 | 10 |
| aft-light-censoring | 2000 | seconds_bartmachine | 0.420 | 0.002 | 100 |
| aft-light-censoring | 2000 | seconds_bartmachine_ignoring_censoring | 0.352 | 0.002 | 100 |
| aft-light-censoring | 2000 | share_censored | 0.141 | 0.001 | 100 |
| aft-right-censored | 500 | ci_coverage_abart | 0.544 | 0.052 | 10 |
| aft-right-censored | 500 | ci_coverage_bartmachine | 0.993 | 0.001 | 100 |
| aft-right-censored | 500 | ci_coverage_bartmachine_ignoring_censoring | 0.517 | 0.008 | 100 |
| aft-right-censored | 500 | ci_width_abart | 2.845 | 0.133 | 10 |
| aft-right-censored | 500 | ci_width_bartmachine | 1.481 | 0.014 | 100 |
| aft-right-censored | 500 | ci_width_bartmachine_ignoring_censoring | 1.712 | 0.020 | 100 |
| aft-right-censored | 500 | pi_coverage_abart | 1.000 | 0.000 | 10 |
| aft-right-censored | 500 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| aft-right-censored | 500 | pi_coverage_bartmachine_ignoring_censoring | 0.979 | 0.001 | 100 |
| aft-right-censored | 500 | pi_width_abart | 10.873 | 0.483 | 10 |
| aft-right-censored | 500 | pi_width_bartmachine | 2.230 | 0.012 | 100 |
| aft-right-censored | 500 | pi_width_bartmachine_ignoring_censoring | 4.324 | 0.027 | 100 |
| aft-right-censored | 500 | rmse_f_abart | 1.431 | 0.110 | 10 |
| aft-right-censored | 500 | rmse_f_bartmachine | 0.269 | 0.004 | 100 |
| aft-right-censored | 500 | rmse_f_bartmachine_ignoring_censoring | 0.929 | 0.006 | 100 |
| aft-right-censored | 500 | seconds_abart | 11.649 | 0.127 | 10 |
| aft-right-censored | 500 | seconds_bartmachine | 0.175 | 0.001 | 100 |
| aft-right-censored | 500 | seconds_bartmachine_ignoring_censoring | 0.158 | 0.001 | 100 |
| aft-right-censored | 500 | share_censored | 0.610 | 0.002 | 100 |
| aft-right-censored | 2000 | ci_coverage_abart | 0.372 | 0.028 | 10 |
| aft-right-censored | 2000 | ci_coverage_bartmachine | 0.992 | 0.000 | 100 |
| aft-right-censored | 2000 | ci_coverage_bartmachine_ignoring_censoring | 0.285 | 0.005 | 100 |
| aft-right-censored | 2000 | ci_width_abart | 2.083 | 0.043 | 10 |
| aft-right-censored | 2000 | ci_width_bartmachine | 0.993 | 0.004 | 100 |
| aft-right-censored | 2000 | ci_width_bartmachine_ignoring_censoring | 1.248 | 0.008 | 100 |
| aft-right-censored | 2000 | pi_coverage_abart | 1.000 | 0.000 | 10 |
| aft-right-censored | 2000 | pi_coverage_bartmachine | 0.951 | 0.001 | 100 |
| aft-right-censored | 2000 | pi_coverage_bartmachine_ignoring_censoring | 0.982 | 0.001 | 100 |
| aft-right-censored | 2000 | pi_width_abart | 9.606 | 0.196 | 10 |
| aft-right-censored | 2000 | pi_width_bartmachine | 2.095 | 0.005 | 100 |
| aft-right-censored | 2000 | pi_width_bartmachine_ignoring_censoring | 4.252 | 0.012 | 100 |
| aft-right-censored | 2000 | rmse_f_abart | 1.223 | 0.043 | 10 |
| aft-right-censored | 2000 | rmse_f_bartmachine | 0.179 | 0.001 | 100 |
| aft-right-censored | 2000 | rmse_f_bartmachine_ignoring_censoring | 0.907 | 0.003 | 100 |
| aft-right-censored | 2000 | seconds_abart | 26.330 | 0.065 | 10 |
| aft-right-censored | 2000 | seconds_bartmachine | 0.454 | 0.002 | 100 |
| aft-right-censored | 2000 | seconds_bartmachine_ignoring_censoring | 0.394 | 0.002 | 100 |
| aft-right-censored | 2000 | share_censored | 0.611 | 0.001 | 100 |

### sim-ordinal

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| cumulative-cloglog-4-levels | 500 | accuracy_bartmachine | 0.438 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | accuracy_bartmachine_cloglog | 0.441 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | accuracy_stochtree_cloglog | 0.413 | 0.004 | 10 |
| cumulative-cloglog-4-levels | 500 | brier_bartmachine | 0.653 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | brier_bartmachine_cloglog | 0.649 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | brier_stochtree_cloglog | 0.694 | 0.002 | 10 |
| cumulative-cloglog-4-levels | 500 | log_loss_bartmachine | 1.180 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | log_loss_bartmachine_cloglog | 1.167 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | log_loss_stochtree_cloglog | 1.267 | 0.006 | 10 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_1_bartmachine | 0.001 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_1_bartmachine_cloglog | -0.000 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_2_bartmachine | -0.010 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_2_bartmachine_cloglog | -0.006 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_3_bartmachine | 0.005 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_3_bartmachine_cloglog | 0.002 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_4_bartmachine | 0.003 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_bias_level_4_bartmachine_cloglog | 0.004 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_bartmachine | 0.912 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_bartmachine_cloglog | 0.979 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_1_bartmachine | 0.978 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_1_bartmachine_cloglog | 0.981 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_2_bartmachine | 0.925 | 0.009 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_2_bartmachine_cloglog | 0.980 | 0.004 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_3_bartmachine | 0.950 | 0.003 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_3_bartmachine_cloglog | 0.975 | 0.005 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_4_bartmachine | 0.797 | 0.003 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_coverage_level_4_bartmachine_cloglog | 0.982 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_1_bartmachine | 0.421 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_1_bartmachine_cloglog | 0.361 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_2_bartmachine | 0.214 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_2_bartmachine_cloglog | 0.213 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_3_bartmachine | 0.236 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_3_bartmachine_cloglog | 0.238 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_4_bartmachine | 0.286 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | prob_ci_width_level_4_bartmachine_cloglog | 0.290 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | rmse_prob_bartmachine | 0.075 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | rmse_prob_bartmachine_cloglog | 0.067 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | rmse_prob_stochtree_cloglog | 0.129 | 0.003 | 10 |
| cumulative-cloglog-4-levels | 500 | seconds_bartmachine | 0.602 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | seconds_bartmachine_cloglog | 2.012 | 0.007 | 100 |
| cumulative-cloglog-4-levels | 500 | seconds_stochtree_cloglog | 13.375 | 0.032 | 10 |
| cumulative-cloglog-4-levels | 2000 | accuracy_bartmachine | 0.444 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | accuracy_bartmachine_cloglog | 0.450 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | accuracy_stochtree_cloglog | 0.439 | 0.005 | 10 |
| cumulative-cloglog-4-levels | 2000 | brier_bartmachine | 0.643 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | brier_bartmachine_cloglog | 0.638 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | brier_stochtree_cloglog | 0.658 | 0.004 | 10 |
| cumulative-cloglog-4-levels | 2000 | log_loss_bartmachine | 1.159 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | log_loss_bartmachine_cloglog | 1.144 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | log_loss_stochtree_cloglog | 1.190 | 0.007 | 10 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_1_bartmachine | -0.001 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_1_bartmachine_cloglog | -0.002 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_2_bartmachine | -0.007 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_2_bartmachine_cloglog | -0.002 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_3_bartmachine | 0.007 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_3_bartmachine_cloglog | 0.001 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_4_bartmachine | 0.001 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_bias_level_4_bartmachine_cloglog | 0.002 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_bartmachine | 0.861 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_bartmachine_cloglog | 0.992 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_1_bartmachine | 0.956 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_1_bartmachine_cloglog | 0.991 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_2_bartmachine | 0.853 | 0.009 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_2_bartmachine_cloglog | 0.990 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_3_bartmachine | 0.898 | 0.004 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_3_bartmachine_cloglog | 0.993 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_4_bartmachine | 0.736 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_coverage_level_4_bartmachine_cloglog | 0.992 | 0.000 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_1_bartmachine | 0.300 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_1_bartmachine_cloglog | 0.255 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_2_bartmachine | 0.149 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_2_bartmachine_cloglog | 0.149 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_3_bartmachine | 0.164 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_3_bartmachine_cloglog | 0.166 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_4_bartmachine | 0.200 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | prob_ci_width_level_4_bartmachine_cloglog | 0.202 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | rmse_prob_bartmachine | 0.054 | 0.000 | 100 |
| cumulative-cloglog-4-levels | 2000 | rmse_prob_bartmachine_cloglog | 0.041 | 0.000 | 100 |
| cumulative-cloglog-4-levels | 2000 | rmse_prob_stochtree_cloglog | 0.083 | 0.002 | 10 |
| cumulative-cloglog-4-levels | 2000 | seconds_bartmachine | 1.731 | 0.007 | 100 |
| cumulative-cloglog-4-levels | 2000 | seconds_bartmachine_cloglog | 7.250 | 0.016 | 100 |
| cumulative-cloglog-4-levels | 2000 | seconds_stochtree_cloglog | 46.856 | 0.078 | 10 |
| cumulative-probit-4-levels | 500 | accuracy_bartmachine | 0.443 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | accuracy_bartmachine_cloglog | 0.434 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | accuracy_stochtree_cloglog | 0.398 | 0.005 | 10 |
| cumulative-probit-4-levels | 500 | brier_bartmachine | 0.651 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | brier_bartmachine_cloglog | 0.656 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | brier_stochtree_cloglog | 0.699 | 0.003 | 10 |
| cumulative-probit-4-levels | 500 | log_loss_bartmachine | 1.172 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | log_loss_bartmachine_cloglog | 1.184 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | log_loss_stochtree_cloglog | 1.269 | 0.005 | 10 |
| cumulative-probit-4-levels | 500 | prob_bias_level_1_bartmachine | -0.004 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_1_bartmachine_cloglog | -0.001 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_2_bartmachine | -0.002 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_2_bartmachine_cloglog | 0.002 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_3_bartmachine | 0.003 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_3_bartmachine_cloglog | -0.004 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_4_bartmachine | 0.003 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_bias_level_4_bartmachine_cloglog | 0.003 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_bartmachine | 0.984 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_bartmachine_cloglog | 0.900 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_1_bartmachine | 0.983 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_1_bartmachine_cloglog | 0.750 | 0.003 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_2_bartmachine | 0.988 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_2_bartmachine_cloglog | 0.947 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_3_bartmachine | 0.984 | 0.003 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_3_bartmachine_cloglog | 0.951 | 0.007 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_4_bartmachine | 0.983 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_coverage_level_4_bartmachine_cloglog | 0.953 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_1_bartmachine | 0.322 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_1_bartmachine_cloglog | 0.274 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_2_bartmachine | 0.246 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_2_bartmachine_cloglog | 0.237 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_3_bartmachine | 0.241 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_3_bartmachine_cloglog | 0.243 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_4_bartmachine | 0.350 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | prob_ci_width_level_4_bartmachine_cloglog | 0.356 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | rmse_prob_bartmachine | 0.068 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | rmse_prob_bartmachine_cloglog | 0.077 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | rmse_prob_stochtree_cloglog | 0.127 | 0.002 | 10 |
| cumulative-probit-4-levels | 500 | seconds_bartmachine | 0.609 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | seconds_bartmachine_cloglog | 2.008 | 0.007 | 100 |
| cumulative-probit-4-levels | 500 | seconds_stochtree_cloglog | 13.551 | 0.039 | 10 |
| cumulative-probit-4-levels | 2000 | accuracy_bartmachine | 0.456 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | accuracy_bartmachine_cloglog | 0.448 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | accuracy_stochtree_cloglog | 0.426 | 0.004 | 10 |
| cumulative-probit-4-levels | 2000 | brier_bartmachine | 0.639 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | brier_bartmachine_cloglog | 0.644 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | brier_stochtree_cloglog | 0.664 | 0.002 | 10 |
| cumulative-probit-4-levels | 2000 | log_loss_bartmachine | 1.147 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | log_loss_bartmachine_cloglog | 1.164 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | log_loss_stochtree_cloglog | 1.204 | 0.005 | 10 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_1_bartmachine | 0.001 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_1_bartmachine_cloglog | 0.004 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_2_bartmachine | -0.002 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_2_bartmachine_cloglog | 0.003 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_3_bartmachine | 0.000 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_3_bartmachine_cloglog | -0.008 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_4_bartmachine | 0.001 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_bias_level_4_bartmachine_cloglog | 0.001 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_bartmachine | 0.992 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_bartmachine_cloglog | 0.856 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_1_bartmachine | 0.991 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_1_bartmachine_cloglog | 0.686 | 0.003 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_2_bartmachine | 0.994 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_2_bartmachine_cloglog | 0.912 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_3_bartmachine | 0.993 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_3_bartmachine_cloglog | 0.907 | 0.007 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_4_bartmachine | 0.992 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_coverage_level_4_bartmachine_cloglog | 0.920 | 0.003 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_1_bartmachine | 0.230 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_1_bartmachine_cloglog | 0.199 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_2_bartmachine | 0.168 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_2_bartmachine_cloglog | 0.163 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_3_bartmachine | 0.167 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_3_bartmachine_cloglog | 0.170 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_4_bartmachine | 0.243 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | prob_ci_width_level_4_bartmachine_cloglog | 0.254 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | rmse_prob_bartmachine | 0.043 | 0.000 | 100 |
| cumulative-probit-4-levels | 2000 | rmse_prob_bartmachine_cloglog | 0.055 | 0.000 | 100 |
| cumulative-probit-4-levels | 2000 | rmse_prob_stochtree_cloglog | 0.090 | 0.001 | 10 |
| cumulative-probit-4-levels | 2000 | seconds_bartmachine | 1.736 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | seconds_bartmachine_cloglog | 7.213 | 0.015 | 100 |
| cumulative-probit-4-levels | 2000 | seconds_stochtree_cloglog | 46.438 | 0.286 | 10 |

### sim-heteroskedastic-forest

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| friedman-300-homoskedastic | 500 | ci_coverage_bartmachine | 0.985 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | ci_coverage_bartmachine_plain | 0.991 | 0.000 | 100 |
| friedman-300-homoskedastic | 500 | ci_coverage_stochtree | 0.875 | 0.010 | 10 |
| friedman-300-homoskedastic | 500 | ci_width_bartmachine | 5.322 | 0.030 | 100 |
| friedman-300-homoskedastic | 500 | ci_width_bartmachine_plain | 4.798 | 0.036 | 100 |
| friedman-300-homoskedastic | 500 | ci_width_stochtree | 6.261 | 0.082 | 10 |
| friedman-300-homoskedastic | 500 | pi_coverage_bartmachine | 0.969 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_bartmachine_plain | 0.965 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_bartmachine | 0.969 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_bartmachine_plain | 0.965 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_stochtree | 0.915 | 0.008 | 10 |
| friedman-300-homoskedastic | 500 | pi_coverage_stochtree | 0.915 | 0.008 | 10 |
| friedman-300-homoskedastic | 500 | pi_width_bartmachine | 6.369 | 0.030 | 100 |
| friedman-300-homoskedastic | 500 | pi_width_bartmachine_plain | 5.655 | 0.033 | 100 |
| friedman-300-homoskedastic | 500 | pi_width_stochtree | 7.772 | 0.127 | 10 |
| friedman-300-homoskedastic | 500 | rmse_f_bartmachine | 0.993 | 0.011 | 100 |
| friedman-300-homoskedastic | 500 | rmse_f_bartmachine_plain | 0.815 | 0.010 | 100 |
| friedman-300-homoskedastic | 500 | rmse_f_stochtree | 2.015 | 0.044 | 10 |
| friedman-300-homoskedastic | 500 | rmse_s_bartmachine | 0.235 | 0.003 | 100 |
| friedman-300-homoskedastic | 500 | rmse_s_stochtree | 0.211 | 0.019 | 10 |
| friedman-300-homoskedastic | 500 | s_ci_coverage_bartmachine | 1.000 | 0.000 | 100 |
| friedman-300-homoskedastic | 500 | seconds_bartmachine | 0.518 | 0.002 | 100 |
| friedman-300-homoskedastic | 500 | seconds_bartmachine_plain | 0.177 | 0.002 | 100 |
| friedman-300-homoskedastic | 500 | seconds_stochtree | 5.639 | 0.025 | 10 |
| friedman-300-homoskedastic | 2000 | ci_coverage_bartmachine | 0.988 | 0.000 | 100 |
| friedman-300-homoskedastic | 2000 | ci_coverage_bartmachine_plain | 0.989 | 0.000 | 100 |
| friedman-300-homoskedastic | 2000 | ci_coverage_stochtree | 0.854 | 0.011 | 10 |
| friedman-300-homoskedastic | 2000 | ci_width_bartmachine | 2.159 | 0.004 | 100 |
| friedman-300-homoskedastic | 2000 | ci_width_bartmachine_plain | 2.123 | 0.004 | 100 |
| friedman-300-homoskedastic | 2000 | ci_width_stochtree | 3.125 | 0.043 | 10 |
| friedman-300-homoskedastic | 2000 | pi_coverage_bartmachine | 0.960 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_bartmachine_plain | 0.956 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_bartmachine | 0.960 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_bartmachine_plain | 0.956 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_stochtree | 0.957 | 0.003 | 10 |
| friedman-300-homoskedastic | 2000 | pi_coverage_stochtree | 0.957 | 0.003 | 10 |
| friedman-300-homoskedastic | 2000 | pi_width_bartmachine | 4.484 | 0.006 | 100 |
| friedman-300-homoskedastic | 2000 | pi_width_bartmachine_plain | 4.343 | 0.006 | 100 |
| friedman-300-homoskedastic | 2000 | pi_width_stochtree | 6.132 | 0.077 | 10 |
| friedman-300-homoskedastic | 2000 | rmse_f_bartmachine | 0.399 | 0.002 | 100 |
| friedman-300-homoskedastic | 2000 | rmse_f_bartmachine_plain | 0.393 | 0.002 | 100 |
| friedman-300-homoskedastic | 2000 | rmse_f_stochtree | 1.196 | 0.046 | 10 |
| friedman-300-homoskedastic | 2000 | rmse_s_bartmachine | 0.095 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | rmse_s_stochtree | 0.490 | 0.034 | 10 |
| friedman-300-homoskedastic | 2000 | s_ci_coverage_bartmachine | 1.000 | 0.000 | 100 |
| friedman-300-homoskedastic | 2000 | seconds_bartmachine | 1.713 | 0.007 | 100 |
| friedman-300-homoskedastic | 2000 | seconds_bartmachine_plain | 0.416 | 0.002 | 100 |
| friedman-300-homoskedastic | 2000 | seconds_stochtree | 18.050 | 0.100 | 10 |
| heteroskedastic | 500 | ci_coverage_bartmachine | 0.985 | 0.001 | 100 |
| heteroskedastic | 500 | ci_coverage_bartmachine_plain | 0.982 | 0.001 | 100 |
| heteroskedastic | 500 | ci_coverage_stochtree | 0.949 | 0.005 | 10 |
| heteroskedastic | 500 | ci_width_bartmachine | 2.244 | 0.011 | 100 |
| heteroskedastic | 500 | ci_width_bartmachine_plain | 2.764 | 0.014 | 100 |
| heteroskedastic | 500 | ci_width_stochtree | 2.104 | 0.018 | 10 |
| heteroskedastic | 500 | pi_coverage_bartmachine | 0.955 | 0.001 | 100 |
| heteroskedastic | 500 | pi_coverage_bartmachine_plain | 0.926 | 0.001 | 100 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_bartmachine | 0.945 | 0.002 | 100 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_bartmachine_plain | 0.806 | 0.003 | 100 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_stochtree | 0.942 | 0.006 | 10 |
| heteroskedastic | 500 | pi_coverage_stochtree | 0.938 | 0.005 | 10 |
| heteroskedastic | 500 | pi_width_bartmachine | 4.267 | 0.017 | 100 |
| heteroskedastic | 500 | pi_width_bartmachine_plain | 4.468 | 0.024 | 100 |
| heteroskedastic | 500 | pi_width_stochtree | 4.215 | 0.037 | 10 |
| heteroskedastic | 500 | rmse_f_bartmachine | 0.436 | 0.004 | 100 |
| heteroskedastic | 500 | rmse_f_bartmachine_plain | 0.569 | 0.005 | 100 |
| heteroskedastic | 500 | rmse_f_stochtree | 0.535 | 0.012 | 10 |
| heteroskedastic | 500 | rmse_s_bartmachine | 0.193 | 0.003 | 100 |
| heteroskedastic | 500 | rmse_s_stochtree | 0.201 | 0.011 | 10 |
| heteroskedastic | 500 | s_ci_coverage_bartmachine | 0.975 | 0.003 | 100 |
| heteroskedastic | 500 | seconds_bartmachine | 0.464 | 0.001 | 100 |
| heteroskedastic | 500 | seconds_bartmachine_plain | 0.149 | 0.002 | 100 |
| heteroskedastic | 500 | seconds_stochtree | 5.265 | 0.031 | 10 |
| heteroskedastic | 2000 | ci_coverage_bartmachine | 0.984 | 0.001 | 100 |
| heteroskedastic | 2000 | ci_coverage_bartmachine_plain | 0.980 | 0.001 | 100 |
| heteroskedastic | 2000 | ci_coverage_stochtree | 0.928 | 0.004 | 10 |
| heteroskedastic | 2000 | ci_width_bartmachine | 1.227 | 0.005 | 100 |
| heteroskedastic | 2000 | ci_width_bartmachine_plain | 1.942 | 0.006 | 100 |
| heteroskedastic | 2000 | ci_width_stochtree | 1.105 | 0.013 | 10 |
| heteroskedastic | 2000 | pi_coverage_bartmachine | 0.960 | 0.001 | 100 |
| heteroskedastic | 2000 | pi_coverage_bartmachine_plain | 0.929 | 0.001 | 100 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_bartmachine | 0.954 | 0.001 | 100 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_bartmachine_plain | 0.805 | 0.002 | 100 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_stochtree | 0.948 | 0.004 | 10 |
| heteroskedastic | 2000 | pi_coverage_stochtree | 0.938 | 0.003 | 10 |
| heteroskedastic | 2000 | pi_width_bartmachine | 3.934 | 0.010 | 100 |
| heteroskedastic | 2000 | pi_width_bartmachine_plain | 4.337 | 0.011 | 100 |
| heteroskedastic | 2000 | pi_width_stochtree | 3.801 | 0.029 | 10 |
| heteroskedastic | 2000 | rmse_f_bartmachine | 0.232 | 0.001 | 100 |
| heteroskedastic | 2000 | rmse_f_bartmachine_plain | 0.418 | 0.004 | 100 |
| heteroskedastic | 2000 | rmse_f_stochtree | 0.297 | 0.004 | 10 |
| heteroskedastic | 2000 | rmse_s_bartmachine | 0.106 | 0.001 | 100 |
| heteroskedastic | 2000 | rmse_s_stochtree | 0.110 | 0.004 | 10 |
| heteroskedastic | 2000 | s_ci_coverage_bartmachine | 0.996 | 0.000 | 100 |
| heteroskedastic | 2000 | seconds_bartmachine | 1.556 | 0.005 | 100 |
| heteroskedastic | 2000 | seconds_bartmachine_plain | 0.347 | 0.002 | 100 |
| heteroskedastic | 2000 | seconds_stochtree | 16.049 | 0.061 | 10 |

### sim-bcf

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| heterogeneous | 500 | ate_bias_bartmachine_bcf | 0.031 | 0.015 | 100 |
| heterogeneous | 500 | ate_bias_bartmachine_slearner | 0.056 | 0.015 | 100 |
| heterogeneous | 500 | ate_bias_bcf | -0.014 | 0.084 | 10 |
| heterogeneous | 500 | ate_bias_stochtree_bcf | 0.005 | 0.072 | 10 |
| heterogeneous | 500 | ate_ci_width_bartmachine_bcf | 0.604 | 0.007 | 100 |
| heterogeneous | 500 | ate_ci_width_bartmachine_slearner | 0.600 | 0.006 | 100 |
| heterogeneous | 500 | ate_ci_width_stochtree_bcf | 0.578 | 0.013 | 10 |
| heterogeneous | 500 | ate_covered_bartmachine_bcf | 0.960 | 0.020 | 100 |
| heterogeneous | 500 | ate_covered_bartmachine_slearner | 0.940 | 0.024 | 100 |
| heterogeneous | 500 | ate_covered_bcf | 0.800 | 0.133 | 10 |
| heterogeneous | 500 | ate_covered_stochtree_bcf | 0.900 | 0.100 | 10 |
| heterogeneous | 500 | cate_coverage_bartmachine_bcf | 0.952 | 0.003 | 100 |
| heterogeneous | 500 | cate_coverage_bartmachine_slearner | 0.968 | 0.002 | 100 |
| heterogeneous | 500 | cate_coverage_stochtree_bcf | 0.890 | 0.016 | 10 |
| heterogeneous | 500 | cate_rmse_bartmachine_bcf | 0.616 | 0.011 | 100 |
| heterogeneous | 500 | cate_rmse_bartmachine_slearner | 0.652 | 0.010 | 100 |
| heterogeneous | 500 | cate_rmse_stochtree_bcf | 0.717 | 0.028 | 10 |
| heterogeneous | 500 | seconds_bartmachine_bcf | 0.270 | 0.001 | 100 |
| heterogeneous | 500 | seconds_bartmachine_slearner | 0.196 | 0.001 | 100 |
| heterogeneous | 500 | seconds_bcf | 10.276 | 0.074 | 10 |
| heterogeneous | 500 | seconds_stochtree_bcf | 9.423 | 0.131 | 10 |
| heterogeneous | 2000 | ate_bias_bartmachine_bcf | 0.002 | 0.006 | 100 |
| heterogeneous | 2000 | ate_bias_bartmachine_slearner | 0.009 | 0.006 | 100 |
| heterogeneous | 2000 | ate_bias_bcf | 0.042 | 0.017 | 10 |
| heterogeneous | 2000 | ate_bias_stochtree_bcf | 0.043 | 0.016 | 10 |
| heterogeneous | 2000 | ate_ci_width_bartmachine_bcf | 0.264 | 0.002 | 100 |
| heterogeneous | 2000 | ate_ci_width_bartmachine_slearner | 0.267 | 0.002 | 100 |
| heterogeneous | 2000 | ate_ci_width_stochtree_bcf | 0.258 | 0.005 | 10 |
| heterogeneous | 2000 | ate_covered_bartmachine_bcf | 0.980 | 0.014 | 100 |
| heterogeneous | 2000 | ate_covered_bartmachine_slearner | 0.970 | 0.017 | 100 |
| heterogeneous | 2000 | ate_covered_bcf | 1.000 | 0.000 | 10 |
| heterogeneous | 2000 | ate_covered_stochtree_bcf | 0.900 | 0.100 | 10 |
| heterogeneous | 2000 | cate_coverage_bartmachine_bcf | 0.961 | 0.003 | 100 |
| heterogeneous | 2000 | cate_coverage_bartmachine_slearner | 0.974 | 0.001 | 100 |
| heterogeneous | 2000 | cate_coverage_stochtree_bcf | 0.886 | 0.011 | 10 |
| heterogeneous | 2000 | cate_rmse_bartmachine_bcf | 0.308 | 0.004 | 100 |
| heterogeneous | 2000 | cate_rmse_bartmachine_slearner | 0.347 | 0.004 | 100 |
| heterogeneous | 2000 | cate_rmse_stochtree_bcf | 0.383 | 0.013 | 10 |
| heterogeneous | 2000 | seconds_bartmachine_bcf | 0.795 | 0.003 | 100 |
| heterogeneous | 2000 | seconds_bartmachine_slearner | 0.505 | 0.002 | 100 |
| heterogeneous | 2000 | seconds_bcf | 29.738 | 0.073 | 10 |
| heterogeneous | 2000 | seconds_stochtree_bcf | 27.814 | 0.098 | 10 |
| homogeneous | 500 | ate_bias_bartmachine_bcf | 0.003 | 0.015 | 100 |
| homogeneous | 500 | ate_bias_bartmachine_slearner | 0.022 | 0.014 | 100 |
| homogeneous | 500 | ate_bias_bcf | -0.097 | 0.043 | 10 |
| homogeneous | 500 | ate_bias_stochtree_bcf | -0.037 | 0.044 | 10 |
| homogeneous | 500 | ate_ci_width_bartmachine_bcf | 0.562 | 0.006 | 100 |
| homogeneous | 500 | ate_ci_width_bartmachine_slearner | 0.572 | 0.006 | 100 |
| homogeneous | 500 | ate_ci_width_stochtree_bcf | 0.514 | 0.011 | 10 |
| homogeneous | 500 | ate_covered_bartmachine_bcf | 0.930 | 0.026 | 100 |
| homogeneous | 500 | ate_covered_bartmachine_slearner | 0.990 | 0.010 | 100 |
| homogeneous | 500 | ate_covered_bcf | 1.000 | 0.000 | 10 |
| homogeneous | 500 | ate_covered_stochtree_bcf | 1.000 | 0.000 | 10 |
| homogeneous | 500 | cate_coverage_bartmachine_bcf | 0.992 | 0.002 | 100 |
| homogeneous | 500 | cate_coverage_bartmachine_slearner | 0.993 | 0.001 | 100 |
| homogeneous | 500 | cate_coverage_stochtree_bcf | 0.984 | 0.006 | 10 |
| homogeneous | 500 | cate_rmse_bartmachine_bcf | 0.279 | 0.009 | 100 |
| homogeneous | 500 | cate_rmse_bartmachine_slearner | 0.412 | 0.009 | 100 |
| homogeneous | 500 | cate_rmse_stochtree_bcf | 0.368 | 0.018 | 10 |
| homogeneous | 500 | seconds_bartmachine_bcf | 0.269 | 0.002 | 100 |
| homogeneous | 500 | seconds_bartmachine_slearner | 0.192 | 0.002 | 100 |
| homogeneous | 500 | seconds_bcf | 10.087 | 0.077 | 10 |
| homogeneous | 500 | seconds_stochtree_bcf | 9.159 | 0.041 | 10 |
| homogeneous | 2000 | ate_bias_bartmachine_bcf | 0.005 | 0.006 | 100 |
| homogeneous | 2000 | ate_bias_bartmachine_slearner | 0.010 | 0.006 | 100 |
| homogeneous | 2000 | ate_bias_bcf | 0.003 | 0.016 | 10 |
| homogeneous | 2000 | ate_bias_stochtree_bcf | 0.013 | 0.016 | 10 |
| homogeneous | 2000 | ate_ci_width_bartmachine_bcf | 0.256 | 0.001 | 100 |
| homogeneous | 2000 | ate_ci_width_bartmachine_slearner | 0.265 | 0.002 | 100 |
| homogeneous | 2000 | ate_ci_width_stochtree_bcf | 0.251 | 0.005 | 10 |
| homogeneous | 2000 | ate_covered_bartmachine_bcf | 0.970 | 0.017 | 100 |
| homogeneous | 2000 | ate_covered_bartmachine_slearner | 0.980 | 0.014 | 100 |
| homogeneous | 2000 | ate_covered_bcf | 1.000 | 0.000 | 10 |
| homogeneous | 2000 | ate_covered_stochtree_bcf | 1.000 | 0.000 | 10 |
| homogeneous | 2000 | cate_coverage_bartmachine_bcf | 0.995 | 0.002 | 100 |
| homogeneous | 2000 | cate_coverage_bartmachine_slearner | 0.992 | 0.002 | 100 |
| homogeneous | 2000 | cate_coverage_stochtree_bcf | 0.982 | 0.013 | 10 |
| homogeneous | 2000 | cate_rmse_bartmachine_bcf | 0.110 | 0.004 | 100 |
| homogeneous | 2000 | cate_rmse_bartmachine_slearner | 0.199 | 0.005 | 100 |
| homogeneous | 2000 | cate_rmse_stochtree_bcf | 0.187 | 0.027 | 10 |
| homogeneous | 2000 | seconds_bartmachine_bcf | 0.795 | 0.004 | 100 |
| homogeneous | 2000 | seconds_bartmachine_slearner | 0.491 | 0.002 | 100 |
| homogeneous | 2000 | seconds_bcf | 28.879 | 0.067 | 10 |
| homogeneous | 2000 | seconds_stochtree_bcf | 27.723 | 0.098 | 10 |

### bench-forestfires-hetero

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| r_forestfires | 465 | pi_coverage_bartmachine | 0.920 | 0.024 | 7 |
| r_forestfires | 465 | pi_coverage_bartmachine_plain | 0.945 | 0.012 | 7 |
| r_forestfires | 465 | pi_coverage_stochtree | 0.915 | 0.021 | 7 |
| r_forestfires | 465 | pi_width_bartmachine | 70.816 | 5.552 | 7 |
| r_forestfires | 465 | pi_width_bartmachine_plain | 134.661 | 9.097 | 7 |
| r_forestfires | 465 | pi_width_stochtree | 65.062 | 4.137 | 7 |
| r_forestfires | 465 | rmse_bartmachine | 51.918 | 21.032 | 7 |
| r_forestfires | 465 | rmse_bartmachine_plain | 73.002 | 16.171 | 7 |
| r_forestfires | 465 | rmse_stochtree | 51.392 | 21.087 | 7 |
| r_forestfires | 465 | seconds_bartmachine | 0.736 | 0.024 | 7 |
| r_forestfires | 465 | seconds_bartmachine_plain | 0.240 | 0.005 | 7 |
| r_forestfires | 465 | seconds_stochtree | 5.344 | 0.078 | 7 |
| r_forestfires | 466 | pi_coverage_bartmachine | 0.895 | 0.028 | 3 |
| r_forestfires | 466 | pi_coverage_bartmachine_plain | 0.961 | 0.011 | 3 |
| r_forestfires | 466 | pi_coverage_stochtree | 0.915 | 0.036 | 3 |
| r_forestfires | 466 | pi_width_bartmachine | 88.944 | 10.479 | 3 |
| r_forestfires | 466 | pi_width_bartmachine_plain | 151.288 | 6.110 | 3 |
| r_forestfires | 466 | pi_width_stochtree | 84.675 | 7.747 | 3 |
| r_forestfires | 466 | rmse_bartmachine | 36.443 | 2.180 | 3 |
| r_forestfires | 466 | rmse_bartmachine_plain | 48.736 | 10.919 | 3 |
| r_forestfires | 466 | rmse_stochtree | 35.686 | 2.018 | 3 |
| r_forestfires | 466 | seconds_bartmachine | 0.683 | 0.006 | 3 |
| r_forestfires | 466 | seconds_bartmachine_plain | 0.236 | 0.009 | 3 |
| r_forestfires | 466 | seconds_stochtree | 5.208 | 0.154 | 3 |

## Multiclass classification (reported only, never gated)

Methods: bartMachine `sequential` (seq), `probit_independent` (mnpi) and `probit` (mnp), BART's `mbart` and `mbart2`, ranger, and mpbart if installed. Simulations have known class probabilities (`mae_p_*`, `cov_ci_p_*` of the 95% credible intervals); real data are cross-validated. `order_mad_seq` / `ref_mad_mnp`: mean absolute change of the probabilities when the class order is reversed / the reference class is the first instead of the last.

### brier

| component | setting | brier_seq | brier_mnpi | brier_mnp | brier_mbart | brier_mbart2 | brier_ranger | reps |
|---|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.088 ± 0.006 | 0.085 ± 0.005 |  | 0.077 ± 0.006 | 0.046 ± 0.009 | 0.121 ± 0.005 | 10 |
| bench-multiclass | r_glass | 0.436 ± 0.013 | 0.423 ± 0.014 | 0.388 ± 0.015 | 0.432 ± 0.008 | 0.340 ± 0.015 | 0.347 ± 0.013 | 10 |
| bench-multiclass | r_iris | 0.065 ± 0.019 | 0.071 ± 0.020 | 0.069 ± 0.025 | 0.071 ± 0.029 | 0.060 ± 0.045 | 0.060 ± 0.024 | 10 |
| bench-multiclass | r_waveform | 0.211 ± 0.007 | 0.205 ± 0.007 | 0.210 ± 0.006 | 0.214 ± 0.007 | 0.222 ± 0.017 | 0.237 ± 0.006 | 10 |
| bench-multiclass | r_wine_red | 0.504 ± 0.008 | 0.507 ± 0.008 | 0.506 ± 0.009 | 0.511 ± 0.010 | 0.532 ± 0.014 | 0.434 ± 0.009 | 10 |
| bench-multiclass | vehicle | 0.308 ± 0.007 | 0.310 ± 0.008 | 0.278 ± 0.005 | 0.336 ± 0.007 | 0.306 ± 0.026 | 0.294 ± 0.010 | 10 |
| bench-multiclass-letters | c_letterrecognition | 0.477 ± 0.006 | 0.424 ± 0.007 |  | 0.492 ± 0.005 |  | 0.330 ± 0.006 | 10 |
| sim-multiclass | mnp-corr-3 | 0.437 ± 0.002 | 0.442 ± 0.002 | 0.440 ± 0.002 | 0.452 ± 0.004 | 0.484 ± 0.006 | 0.453 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.557 ± 0.002 | 0.559 ± 0.002 | 0.557 ± 0.002 | 0.562 ± 0.005 | 0.599 ± 0.008 | 0.564 ± 0.001 | 100 |
| sim-multiclass | ordinal-4 | 0.634 ± 0.002 | 0.635 ± 0.002 | 0.635 ± 0.001 | 0.635 ± 0.005 | 0.666 ± 0.008 | 0.638 ± 0.001 | 100 |
| sim-multiclass | rare-6 | 0.746 ± 0.001 | 0.747 ± 0.001 | 0.743 ± 0.001 | 0.748 ± 0.004 | 0.790 ± 0.005 | 0.748 ± 0.001 | 100 |
| sim-multiclass | sparse-26 | 0.939 ± 0.000 | 0.937 ± 0.000 |  | 0.943 ± 0.001 |  | 0.947 ± 0.000 | 100 |

### log_loss

| component | setting | log_loss_seq | log_loss_mnpi | log_loss_mnp | log_loss_mbart | log_loss_mbart2 | log_loss_ranger | reps |
|---|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.225 ± 0.010 | 0.214 ± 0.009 |  | 0.218 ± 0.008 | 0.106 ± 0.007 | 0.325 ± 0.009 | 10 |
| bench-multiclass | r_glass | 0.834 ± 0.022 | 0.814 ± 0.024 | 0.746 ± 0.029 | 0.819 ± 0.005 | 0.649 ± 0.034 | 0.668 ± 0.032 | 10 |
| bench-multiclass | r_iris | 0.146 ± 0.023 | 0.160 ± 0.025 | 0.142 ± 0.031 | 0.161 ± 0.044 | 0.098 ± 0.064 | 0.103 ± 0.036 | 10 |
| bench-multiclass | r_waveform | 0.339 ± 0.010 | 0.329 ± 0.009 | 0.335 ± 0.009 | 0.342 ± 0.006 | 0.416 ± 0.046 | 0.398 ± 0.007 | 10 |
| bench-multiclass | r_wine_red | 0.903 ± 0.016 | 0.911 ± 0.016 | 0.911 ± 0.018 | 0.936 ± 0.032 | 1.015 ± 0.047 | 0.808 ± 0.015 | 10 |
| bench-multiclass | vehicle | 0.546 ± 0.011 | 0.552 ± 0.012 | 0.487 ± 0.007 | 0.591 ± 0.005 | 0.511 ± 0.034 | 0.504 ± 0.014 | 10 |
| bench-multiclass-letters | c_letterrecognition | 1.201 ± 0.020 | 1.072 ± 0.021 |  | 1.239 ± 0.036 |  | 0.836 ± 0.014 | 10 |
| sim-multiclass | mnp-corr-3 | 0.738 ± 0.003 | 0.743 ± 0.003 | 0.740 ± 0.003 | 0.762 ± 0.006 | 0.864 ± 0.013 | 0.769 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.930 ± 0.003 | 0.932 ± 0.003 | 0.929 ± 0.003 | 0.938 ± 0.006 | 1.034 ± 0.015 | 0.942 ± 0.002 | 100 |
| sim-multiclass | ordinal-4 | 1.172 ± 0.003 | 1.174 ± 0.003 | 1.171 ± 0.003 | 1.174 ± 0.010 | 1.257 ± 0.018 | 1.178 ± 0.002 | 100 |
| sim-multiclass | rare-6 | 1.494 ± 0.003 | 1.497 ± 0.003 | 1.490 ± 0.003 | 1.498 ± 0.010 | 1.612 ± 0.013 | 1.503 ± 0.003 | 100 |
| sim-multiclass | sparse-26 | 2.916 ± 0.004 | 2.895 ± 0.004 |  | 2.977 ± 0.011 |  | 3.057 ± 0.003 | 100 |

### accuracy

| component | setting | accuracy_seq | accuracy_mnpi | accuracy_mnp | accuracy_mbart | accuracy_mbart2 | accuracy_ranger | reps |
|---|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.962 ± 0.005 | 0.960 ± 0.004 |  | 0.978 ± 0.003 | 0.978 ± 0.008 | 0.978 ± 0.003 | 10 |
| bench-multiclass | r_glass | 0.696 ± 0.025 | 0.752 ± 0.024 | 0.762 ± 0.014 | 0.773 ± 0.000 | 0.795 ± 0.023 | 0.790 ± 0.014 | 10 |
| bench-multiclass | r_iris | 0.960 ± 0.018 | 0.953 ± 0.022 | 0.953 ± 0.022 | 0.967 ± 0.033 | 0.967 ± 0.033 | 0.960 ± 0.018 | 10 |
| bench-multiclass | r_waveform | 0.855 ± 0.008 | 0.859 ± 0.007 | 0.861 ± 0.006 | 0.855 ± 0.015 | 0.860 ± 0.010 | 0.857 ± 0.008 | 10 |
| bench-multiclass | r_wine_red | 0.614 ± 0.010 | 0.614 ± 0.011 | 0.620 ± 0.008 | 0.609 ± 0.022 | 0.603 ± 0.003 | 0.698 ± 0.011 | 10 |
| bench-multiclass | vehicle | 0.748 ± 0.009 | 0.767 ± 0.010 | 0.794 ± 0.009 | 0.706 ± 0.012 | 0.776 ± 0.035 | 0.758 ± 0.014 | 10 |
| bench-multiclass-letters | c_letterrecognition | 0.732 ± 0.009 | 0.762 ± 0.009 |  | 0.718 ± 0.028 |  | 0.844 ± 0.006 | 10 |
| sim-multiclass | mnp-corr-3 | 0.673 ± 0.002 | 0.670 ± 0.002 | 0.671 ± 0.002 | 0.661 ± 0.005 | 0.656 ± 0.005 | 0.667 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.558 ± 0.003 | 0.557 ± 0.002 | 0.558 ± 0.002 | 0.556 ± 0.007 | 0.560 ± 0.007 | 0.551 ± 0.002 | 100 |
| sim-multiclass | ordinal-4 | 0.476 ± 0.002 | 0.475 ± 0.002 | 0.479 ± 0.002 | 0.476 ± 0.008 | 0.472 ± 0.008 | 0.470 ± 0.002 | 100 |
| sim-multiclass | rare-6 | 0.356 ± 0.002 | 0.356 ± 0.002 | 0.359 ± 0.002 | 0.352 ± 0.004 | 0.352 ± 0.004 | 0.350 ± 0.002 | 100 |
| sim-multiclass | sparse-26 | 0.107 ± 0.001 | 0.108 ± 0.001 |  | 0.102 ± 0.004 |  | 0.099 ± 0.001 | 100 |

### mae_p

| component | setting | mae_p_seq | mae_p_mnpi | mae_p_mnp | mae_p_mbart | mae_p_mbart2 | mae_p_ranger | reps |
|---|---|---|---|---|---|---|---|---|
| sim-multiclass | mnp-corr-3 | 0.074 ± 0.001 | 0.079 ± 0.001 | 0.075 ± 0.001 | 0.084 ± 0.002 | 0.108 ± 0.002 | 0.097 ± 0.001 | 100 |
| sim-multiclass | mnp-indep-3 | 0.079 ± 0.001 | 0.081 ± 0.001 | 0.079 ± 0.001 | 0.085 ± 0.002 | 0.125 ± 0.003 | 0.089 ± 0.001 | 100 |
| sim-multiclass | ordinal-4 | 0.072 ± 0.001 | 0.073 ± 0.001 | 0.073 ± 0.001 | 0.074 ± 0.001 | 0.098 ± 0.001 | 0.077 ± 0.000 | 100 |
| sim-multiclass | rare-6 | 0.046 ± 0.000 | 0.047 ± 0.000 | 0.044 ± 0.000 | 0.050 ± 0.001 | 0.075 ± 0.001 | 0.049 ± 0.000 | 100 |
| sim-multiclass | sparse-26 | 0.025 ± 0.000 | 0.024 ± 0.000 |  | 0.028 ± 0.000 |  | 0.030 ± 0.000 | 100 |

### cov_ci_p

| component | setting | cov_ci_p_seq | cov_ci_p_mnpi | cov_ci_p_mnp | cov_ci_p_mbart | cov_ci_p_mbart2 | reps |
|---|---|---|---|---|---|---|---|
| sim-multiclass | mnp-corr-3 | 0.958 ± 0.001 | 0.973 ± 0.001 | 0.988 ± 0.001 | 0.939 ± 0.003 | 0.850 ± 0.008 | 100 |
| sim-multiclass | mnp-indep-3 | 0.991 ± 0.001 | 0.992 ± 0.000 | 0.991 ± 0.001 | 0.984 ± 0.003 | 0.905 ± 0.009 | 100 |
| sim-multiclass | ordinal-4 | 0.988 ± 0.001 | 0.988 ± 0.001 | 0.967 ± 0.001 | 0.984 ± 0.002 | 0.933 ± 0.005 | 100 |
| sim-multiclass | rare-6 | 0.994 ± 0.001 | 0.993 ± 0.001 | 0.988 ± 0.001 | 0.988 ± 0.002 | 0.926 ± 0.006 | 100 |
| sim-multiclass | sparse-26 | 0.972 ± 0.001 | 0.981 ± 0.000 |  | 0.958 ± 0.001 |  | 100 |

### width_ci_p

| component | setting | width_ci_p_seq | width_ci_p_mnpi | width_ci_p_mnp | width_ci_p_mbart | width_ci_p_mbart2 | reps |
|---|---|---|---|---|---|---|---|
| sim-multiclass | mnp-corr-3 | 0.431 ± 0.002 | 0.451 ± 0.001 | 0.468 ± 0.002 | 0.451 ± 0.002 | 0.446 ± 0.004 | 100 |
| sim-multiclass | mnp-indep-3 | 0.506 ± 0.001 | 0.520 ± 0.001 | 0.508 ± 0.002 | 0.501 ± 0.002 | 0.570 ± 0.006 | 100 |
| sim-multiclass | ordinal-4 | 0.454 ± 0.001 | 0.463 ± 0.001 | 0.403 ± 0.002 | 0.448 ± 0.002 | 0.531 ± 0.005 | 100 |
| sim-multiclass | rare-6 | 0.352 ± 0.000 | 0.364 ± 0.001 | 0.328 ± 0.001 | 0.342 ± 0.002 | 0.422 ± 0.002 | 100 |
| sim-multiclass | sparse-26 | 0.156 ± 0.000 | 0.163 ± 0.000 |  | 0.156 ± 0.000 |  | 100 |

### ess_p

| component | setting | ess_p_seq | ess_p_mnpi | ess_p_mnp | ess_p_mbart | ess_p_mbart2 | reps |
|---|---|---|---|---|---|---|---|
| sim-multiclass | mnp-corr-3 | 233.709 ± 3.774 | 239.928 ± 2.335 | 153.998 ± 4.152 | 811.831 ± 11.356 | 737.597 ± 10.365 | 100 |
| sim-multiclass | mnp-indep-3 | 280.379 ± 3.904 | 284.862 ± 2.461 | 241.019 ± 4.268 | 836.695 ± 10.980 | 791.850 ± 19.372 | 100 |
| sim-multiclass | ordinal-4 | 216.107 ± 3.528 | 206.814 ± 2.466 | 84.002 ± 2.654 | 833.504 ± 12.924 | 774.961 ± 10.353 | 100 |
| sim-multiclass | rare-6 | 263.803 ± 4.364 | 254.878 ± 2.278 | 71.299 ± 2.410 | 879.021 ± 12.404 | 815.461 ± 8.276 | 100 |
| sim-multiclass | sparse-26 | 105.939 ± 2.924 | 100.657 ± 2.880 |  | 789.337 ± 22.176 |  | 100 |

### secs

| component | setting | secs_seq | secs_mnpi | secs_mnp | secs_mbart | secs_mbart2 | secs_ranger | reps |
|---|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 3.423 ± 0.117 | 9.475 ± 0.316 |  | 512.359 ± 29.349 | 5826.024 ± 608.821 | 0.184 ± 0.006 | 10 |
| bench-multiclass | r_glass | 1.203 ± 0.007 | 2.263 ± 0.022 | 1.590 ± 0.017 | 31.145 ± 0.339 | 433.333 ± 0.299 | 0.033 ± 0.001 | 10 |
| bench-multiclass | r_iris | 0.394 ± 0.006 | 0.751 ± 0.014 | 0.430 ± 0.004 | 11.034 ± 0.012 | 135.617 ± 0.144 | 0.010 ± 0.000 | 10 |
| bench-multiclass | r_waveform | 1.470 ± 0.009 | 3.570 ± 0.009 | 1.823 ± 0.012 | 152.853 ± 0.605 | 1819.726 ± 3.373 | 0.286 ± 0.006 | 10 |
| bench-multiclass | r_wine_red | 2.796 ± 0.105 | 6.331 ± 0.140 | 4.088 ± 0.108 | 256.346 ± 23.277 | 3063.807 ± 222.803 | 0.206 ± 0.007 | 10 |
| bench-multiclass | vehicle | 1.314 ± 0.008 | 2.861 ± 0.050 | 1.595 ± 0.037 | 118.731 ± 2.179 | 1188.463 ± 3.407 | 0.096 ± 0.002 | 10 |
| bench-multiclass-letters | c_letterrecognition | 10.741 ± 0.060 | 26.474 ± 0.302 |  | 1149.327 ± 1.126 |  | 0.222 ± 0.002 | 10 |
| sim-multiclass | mnp-corr-3 | 0.557 ± 0.014 | 2.455 ± 0.057 | 0.849 ± 0.022 | 52.927 ± 3.189 | 532.479 ± 23.590 | 0.105 ± 0.003 | 100 |
| sim-multiclass | mnp-indep-3 | 0.717 ± 0.003 | 3.266 ± 0.010 | 1.034 ± 0.005 | 59.205 ± 0.268 | 597.482 ± 0.443 | 0.144 ± 0.001 | 100 |
| sim-multiclass | ordinal-4 | 0.946 ± 0.011 | 3.828 ± 0.033 | 1.270 ± 0.015 | 87.801 ± 3.783 | 778.790 ± 32.864 | 0.125 ± 0.002 | 100 |
| sim-multiclass | rare-6 | 1.393 ± 0.018 | 5.682 ± 0.076 | 2.241 ± 0.024 | 101.221 ± 3.309 | 1114.003 ± 35.727 | 0.143 ± 0.002 | 100 |
| sim-multiclass | sparse-26 | 8.051 ± 0.033 | 31.505 ± 0.119 |  | 539.862 ± 4.197 |  | 0.308 ± 0.002 | 100 |

| component | setting | order_mad_seq | ref_mad_mnp | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.026 ± 0.002 |  | 2 |
| bench-multiclass | r_glass | 0.035 ± 0.002 | 0.040 ± 0.006 | 2 |
| bench-multiclass | r_iris | 0.011 ± 0.005 | 0.019 ± 0.001 | 2 |
| bench-multiclass | r_waveform | 0.028 ± 0.001 | 0.025 ± 0.001 | 2 |
| bench-multiclass | r_wine_red | 0.011 ± 0.000 | 0.014 ± 0.001 | 2 |
| bench-multiclass | vehicle | 0.040 ± 0.002 | 0.046 ± 0.002 | 2 |
| bench-multiclass-letters | c_letterrecognition | 0.020 ± 0.001 |  | 2 |
| sim-multiclass | mnp-corr-3 | 0.047 ± 0.002 | 0.033 ± 0.001 | 5 |
| sim-multiclass | mnp-indep-3 | 0.034 ± 0.001 | 0.030 ± 0.001 | 5 |
| sim-multiclass | ordinal-4 | 0.028 ± 0.001 | 0.026 ± 0.002 | 5 |
| sim-multiclass | rare-6 | 0.024 ± 0.001 | 0.017 ± 0.000 | 5 |
| sim-multiclass | sparse-26 | 0.013 ± 0.000 |  | 5 |

## Gate: prediction-interval coverage in the well-specified simulations

| cell | mean coverage | one-sided p | verdict |
|---|---|---|---|

Gate passed (Bonferroni alpha 0.01).
