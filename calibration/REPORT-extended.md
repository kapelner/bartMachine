# bartMachine calibration study

Commit `875387b5a7bc7770f16d0e356f680a9e4f1494f1`, 2026-12-28 18:46 UTC. Cells show mean ± standard error over replicates (simulations) or folds (real data). `rel_rmse_*` is bartMachine's RMSE divided by `lm`'s / `randomForest`'s / `ranger`'s: below 1 means bartMachine is more accurate. Every bartMachine fit uses 200 trees, 250 burn-in and the default `dispersed_starts = FALSE` (each chain starts from stumps). It keeps 1000 draws, and 1500 at the defaults for two classes (since 2.3.0: the package's default with a sampled k).

## Simulations: point accuracy (true f known)

## Simulations: uncertainty calibration, well specified (gated)

Constant-variance Gaussian noise, as BART assumes. Nominal coverage 0.95 for both intervals. `cov_ci_f_ranger` is the coverage of ranger's 95% confidence interval (prediction ± 1.96 infinitesimal-jackknife standard errors).

## Simulations: uncertainty calibration, misspecified (reported only)

`sim-hetero`: noise sd rises with x1, so one sigma should over-cover where the noise is low and under-cover where it is high, whatever the pooled coverage. `sim-heavytail`: t(3) noise.

## Simulations: classification calibration (true P(y = 1 | x) known)

Imbalanced (about 7% positives):

## Models built on the fits (2.3.0; reported only, never gated)

bartMachine's wrappers against the truth of each simulation. The first table of each model is bartMachine at its defaults (`sparse = TRUE`, but FALSE for causal effects, and a sampled k for the probit models), compared with no other package. The packages that fit the same kind of model are compared only with `matched`, bartMachine with their model (`sparse = FALSE, sample_k = FALSE`) on the same replicates: `_bart` for BART's surv.bart and crisk.bart (on bartMachine's time grid) and pbart on bartMachine's person-time records (recur.bart's model), all with bartMachine's probit (no offset); `_bartcause` for bartCause::bartc (the S-learner with a BART propensity score, through dbarts). Near matches: BART never splits a node into a child with fewer than 5 records; bartCause estimates the propensity score with its own fit. `_grf` is a causal forest, a reference that is not BART; `_plain`: bartMachine on y itself, `_log1p`: on log(1 + y). `cov_*` is the coverage of 95% intervals; `time_*` the wall seconds and `cpu_*` the CPU seconds (all threads) of the fit and predictions; `mem_*` the peak MB of the fit in a fresh R process, first replicate only. The competitors run on the first replicates only.

### sim-causal

bartMachine at its defaults:

| component | setting | n | bias_ate | cov_ate | width_ate | cov_att | cov_atc | rmse_cate | cov_cate | width_cate | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.017 ± 0.004 | 0.960 ± 0.020 | 0.172 ± 0.001 | 0.990 ± 0.010 | 0.940 ± 0.024 | 0.091 ± 0.002 | 0.962 ± 0.004 | 0.367 ± 0.002 | 0.641 ± 0.003 | 100 |
| sim-causal | hill | 500 | -0.047 ± 0.010 | 0.980 ± 0.014 | 0.465 ± 0.003 | 0.990 ± 0.010 | 0.950 ± 0.022 | 0.346 ± 0.006 | 0.978 ± 0.002 | 1.634 ± 0.008 | 0.582 ± 0.002 | 100 |
| sim-causal | targeted | 500 | 0.006 ± 0.014 | 0.950 ± 0.022 | 0.571 ± 0.005 | 0.940 ± 0.024 | 0.990 ± 0.010 | 0.352 ± 0.008 | 0.985 ± 0.002 | 1.830 ± 0.012 | 0.577 ± 0.002 | 100 |

bartMachine with the other packages' model (matched):

| component | setting | n | bias_ate_matched | cov_ate_matched | width_ate_matched | cov_att_matched | cov_atc_matched | rmse_cate_matched | cov_cate_matched | width_cate_matched | time_matched | cpu_matched | mem_matched | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.054 ± 0.011 | 0.800 ± 0.133 | 0.175 ± 0.002 | 1.000 ± 0.000 | 0.800 ± 0.133 | 0.101 ± 0.004 | 0.962 ± 0.012 | 0.383 ± 0.004 | 0.541 ± 0.005 | 2.088 ± 0.015 | 65.441 | 10 |
| sim-causal | hill | 500 | -0.043 ± 0.035 | 0.900 ± 0.100 | 0.470 ± 0.010 | 1.000 ± 0.000 | 0.900 ± 0.100 | 0.329 ± 0.020 | 0.976 ± 0.011 | 1.621 ± 0.028 | 0.523 ± 0.004 | 2.004 ± 0.014 | 70.074 | 10 |
| sim-causal | targeted | 500 | 0.065 ± 0.045 | 0.900 ± 0.100 | 0.552 ± 0.007 | 0.900 ± 0.100 | 1.000 ± 0.000 | 0.395 ± 0.031 | 0.969 ± 0.010 | 1.803 ± 0.031 | 0.501 ± 0.002 | 1.939 ± 0.010 | 63.160 | 10 |

bartcause:

| component | setting | n | bias_ate_bartcause | cov_ate_bartcause | width_ate_bartcause | cov_att_bartcause | cov_atc_bartcause | rmse_cate_bartcause | cov_cate_bartcause | width_cate_bartcause | time_bartcause | cpu_bartcause | mem_bartcause | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.048 ± 0.010 | 1.000 ± 0.000 | 0.172 ± 0.002 | 1.000 ± 0.000 | 0.800 ± 0.133 | 0.099 ± 0.004 | 0.929 ± 0.015 | 0.333 ± 0.005 | 2.668 ± 0.024 | 7.673 ± 0.033 | 248.414 | 10 |
| sim-causal | hill | 500 | -0.032 ± 0.036 | 0.900 ± 0.100 | 0.442 ± 0.010 | 0.900 ± 0.100 | 0.900 ± 0.100 | 0.342 ± 0.017 | 0.961 ± 0.015 | 1.426 ± 0.036 | 2.595 ± 0.069 | 7.454 ± 0.067 | 249.914 | 10 |
| sim-causal | targeted | 500 | -0.023 ± 0.044 | 1.000 ± 0.000 | 0.545 ± 0.009 | 1.000 ± 0.000 | 1.000 ± 0.000 | 0.395 ± 0.028 | 0.948 ± 0.016 | 1.561 ± 0.030 | 2.492 ± 0.024 | 7.329 ± 0.041 | 249.898 | 10 |

grf:

| component | setting | n | bias_ate_grf | cov_ate_grf | width_ate_grf | cov_att_grf | cov_atc_grf | rmse_cate_grf | cov_cate_grf | width_cate_grf | time_grf | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-causal | binary | 500 | -0.040 ± 0.009 | 0.900 ± 0.100 | 0.160 ± 0.002 | 1.000 ± 0.000 | 0.700 ± 0.153 | 0.106 ± 0.004 | 0.762 ± 0.022 | 0.263 ± 0.007 | 0.237 ± 0.002 | 10 |
| sim-causal | hill | 500 | -0.011 ± 0.041 | 0.900 ± 0.100 | 0.452 ± 0.006 | 0.900 ± 0.100 | 0.900 ± 0.100 | 0.420 ± 0.015 | 0.708 ± 0.020 | 0.851 ± 0.011 | 0.255 ± 0.016 | 10 |
| sim-causal | targeted | 500 | 0.418 ± 0.049 | 0.100 ± 0.100 | 0.505 ± 0.011 | 0.500 ± 0.167 | 0.400 ± 0.163 | 0.555 ± 0.034 | 0.609 ± 0.050 | 1.010 ± 0.022 | 0.242 ± 0.002 | 10 |

### sim-survival

bartMachine at its defaults:

| component | setting | n | rmse_surv | cov_surv | width_surv | rmse_rmst | cov_rmst | width_rmst | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.085 ± 0.001 | 0.975 ± 0.001 | 0.398 ± 0.001 | 0.463 ± 0.007 | 0.993 ± 0.001 | 2.442 ± 0.009 | 1.091 ± 0.002 | 100 |

bartMachine with the other packages' model (matched):

| component | setting | n | rmse_surv_matched | cov_surv_matched | width_surv_matched | rmse_rmst_matched | cov_rmst_matched | width_rmst_matched | time_matched | cpu_matched | mem_matched | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.097 ± 0.003 | 0.990 ± 0.001 | 0.473 ± 0.005 | 0.530 ± 0.019 | 0.997 ± 0.002 | 2.924 ± 0.034 | 0.989 ± 0.002 | 3.762 ± 0.005 | 82.691 | 10 |

bart:

| component | setting | n | rmse_surv_bart | cov_surv_bart | width_surv_bart | rmse_rmst_bart | cov_rmst_bart | width_rmst_bart | time_bart | cpu_bart | mem_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-survival | survival | 300 | 0.096 ± 0.003 | 0.985 ± 0.002 | 0.456 ± 0.005 | 0.525 ± 0.019 | 0.996 ± 0.002 | 2.828 ± 0.031 | 12.420 ± 0.099 | 12.431 ± 0.098 | 312.600 | 10 |

### sim-competing-risks

bartMachine at its defaults:

| component | setting | n | rmse_cif1 | cov_cif1 | rmse_cif2 | cov_cif2 | rmse_surv | cov_surv | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.080 ± 0.001 | 0.996 ± 0.001 | 0.069 ± 0.001 | 0.994 ± 0.001 | 0.076 ± 0.001 | 0.994 ± 0.001 | 3.007 ± 0.012 | 100 |

bartMachine with the other packages' model (matched):

| component | setting | n | rmse_cif1_matched | cov_cif1_matched | rmse_cif2_matched | cov_cif2_matched | rmse_surv_matched | cov_surv_matched | time_matched | cpu_matched | mem_matched | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.104 ± 0.003 | 0.990 ± 0.003 | 0.084 ± 0.002 | 0.985 ± 0.005 | 0.097 ± 0.004 | 0.995 ± 0.002 | 2.684 ± 0.012 | 10.178 ± 0.029 | 117.707 | 10 |

bart:

| component | setting | n | rmse_cif1_bart | cov_cif1_bart | rmse_cif2_bart | cov_cif2_bart | rmse_surv_bart | cov_surv_bart | time_bart | cpu_bart | mem_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sim-competing-risks | competing-risks | 300 | 0.102 ± 0.004 | 0.992 ± 0.003 | 0.083 ± 0.002 | 0.984 ± 0.005 | 0.096 ± 0.004 | 0.995 ± 0.002 | 35.733 ± 0.074 | 35.753 ± 0.072 | 366.200 | 10 |

### sim-recurrent

bartMachine at its defaults:

| component | setting | n | rmse_intensity | cov_intensity | rmse_events | cov_events | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.025 ± 0.000 | 0.996 ± 0.001 | 0.866 ± 0.019 | 0.996 ± 0.001 | 2.931 ± 0.008 | 100 |

bartMachine with the other packages' model (matched):

| component | setting | n | rmse_intensity_matched | cov_intensity_matched | rmse_events_matched | cov_events_matched | time_matched | cpu_matched | mem_matched | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.039 ± 0.002 | 0.991 ± 0.003 | 1.271 ± 0.058 | 0.994 ± 0.006 | 2.504 ± 0.014 | 9.666 ± 0.049 | 95.562 | 10 |

bart:

| component | setting | n | rmse_intensity_bart | cov_intensity_bart | rmse_events_bart | cov_events_bart | time_bart | cpu_bart | mem_bart | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-recurrent | recurrent | 150 | 0.037 ± 0.001 | 0.989 ± 0.003 | 1.211 ± 0.055 | 0.986 ± 0.007 | 27.747 ± 0.102 | 27.757 ± 0.102 | 236.400 | 10 |

### sim-hurdle

bartMachine at its defaults:

| component | setting | n | rmse_mean | cov_mean | width_mean | cov_pi_y | width_pi_y | mae_pzero | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|---|---|
| sim-hurdle | hurdle | 500 | 0.895 ± 0.014 | 0.996 ± 0.001 | 4.725 ± 0.031 | 0.973 ± 0.001 | 13.433 ± 0.081 | 0.062 ± 0.001 | 0.544 ± 0.005 | 100 |

plain:

| component | setting | n | rmse_mean_plain | cov_mean_plain | width_mean_plain | cov_pi_y_plain | width_pi_y_plain | reps |
|---|---|---|---|---|---|---|---|---|
| sim-hurdle | hurdle | 500 | 1.466 ± 0.029 | 0.983 ± 0.001 | 7.624 ± 0.125 | 0.946 ± 0.001 | 17.360 ± 0.128 | 100 |

### bench-hurdle

bartMachine at its defaults:

| component | setting | n | rmse | mae | cov_pi_y | width_pi_y | time_bartmachine | reps |
|---|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 46.493 ± 14.600 | 19.077 ± 2.750 | 0.965 ± 0.009 | 96.326 ± 2.364 | 0.545 ± 0.015 | 10 |

plain:

| component | setting | n | rmse_plain | mae_plain | cov_pi_y_plain | width_pi_y_plain | reps |
|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 60.324 ± 13.223 | 24.945 ± 3.199 | 0.938 ± 0.015 | 128.266 ± 5.232 | 10 |

log1p:

| component | setting | n | rmse_log1p | mae_log1p | cov_pi_y_log1p | width_pi_y_log1p | reps |
|---|---|---|---|---|---|---|---|
| bench-hurdle | ctr23_forest_fires | 517 | 45.847 ± 15.104 | 13.019 ± 2.920 | 0.946 ± 0.013 | 51.052 ± 0.921 | 10 |

## Other BART packages (reported only, never gated)

The other general-purpose BART implementations on CRAN, fit by `calibration/competitors.R` on the same data (see that file for the settings matched to bartMachine's 200 trees, 250 burn-in and 1000 draws; bartMachine and bartMachineCV start every chain from stumps, the default `dispersed_starts = FALSE`), plus bartMachineCV (bartMachine tuned by cross-validation on the training data, from the -cv shards). Every comparison here is of the same model: bartMachine's column is a fit with `sparse = FALSE, sample_k = FALSE` (uniform split probabilities and a fixed k, as every other package here fits), measured exactly as the other packages are, and bartMachineCV tunes that same model. bartMachine at its own defaults (`sparse = TRUE`, and `sample_k = TRUE` for binary classification) is not compared with other packages; the section after this one compares it with this fit. In the simulations they run on the first replicates only (`--competitor-reps`), and on some real datasets on the first folds only. RMSE ratio is bartMachine's RMSE divided by the package's: below 1 means bartMachine is more accurate. Seconds are wall time for one fit plus prediction (and intervals), on the CI runner's cores. CPU seconds add up all the fit's threads, so CPU / wall seconds is the number of cores it kept busy. Peak memory (MB) is measured on the first replicate of each cell only: that fit is run once more in a fresh R process, whose peak resident memory above its size before the fit (package and data loaded) is the fit's own, R and compiled allocations alike (in the study's process, memory freed by earlier fits would be reused unseen), or R's own exact count of its heap if that is larger; "of which R's heap" is that count, from the same run. The saved model size is that of a model which, saved and read back, predicts new data exactly as the original (checked for each package), without the posterior draws of the fitted values some packages store; BayesTree keeps no model to predict with, so it has none. Effective samples per second divide the median bulk ESS of f(x) over the test rows by the fit's seconds: the speed of useful draws, which a sampler that is fast but mixes slowly does not get credit for. An empty cell means the package does not provide that quantity or was not run there.

Competitor fits: 3898 attempted, 3898 succeeded, **0 timed out** (limit 1200 s per fit), 0 failed otherwise.

| package | attempted | succeeded | timed out | other failures |
|---|---|---|---|---|
| logit | 770 | 770 | 0 | 0 |
| mbart | 84 | 84 | 0 | 0 |
| mnp | 650 | 650 | 0 | 0 |
| mnpi | 770 | 770 | 0 | 0 |
| ranger | 770 | 770 | 0 | 0 |
| seq | 770 | 770 | 0 | 0 |
| seq_matched | 84 | 84 | 0 | 0 |

## Additions to the sampler and second forests (2.3.0)

Metrics carry the fit as a suffix (bartmachine: with the addition, at bartMachine's defaults; bartmachine_plain: without; matched: bartMachine with the model of the package it is compared with, on the same replicates; others: the R package of that name). Other packages are compared only with `matched`; each is set to bartMachine's priors where an argument allows. Near matches: BART's abart never splits a node into a child with fewer than 5 records; stochtree centres at the mean of y (bartMachine: the midrange); dbarts' rbart_vi rescales its leaf prior to the range of y minus the intercepts during burn-in. Not run, as no argument gives them bartMachine's model: stan4bart (its sigma and group-variance priors), stochtree's ordinal model (its leaf and cutpoint priors) and bcf::bcf (its treatment coding). `seconds` and `cpu` (CPU seconds, all threads) are of each fit; `mem` is its peak MB in a fresh R process, first replicate only. Coverage is of 95% intervals against the simulation's truth.

### sim-linear-part

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| linear-plus-nonlinear | 500 | beta_bias_bartmachine | -0.004 | 0.005 | 100 |
| linear-plus-nonlinear | 500 | beta_coverage_bartmachine | 0.950 | 0.015 | 100 |
| linear-plus-nonlinear | 500 | ci_coverage_bartmachine | 0.994 | 0.000 | 100 |
| linear-plus-nonlinear | 500 | ci_coverage_bartmachine_plain | 0.993 | 0.000 | 100 |
| linear-plus-nonlinear | 500 | ci_width_bartmachine | 1.171 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | ci_width_bartmachine_plain | 1.302 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | cpu_bartmachine | 1.127 | 0.003 | 100 |
| linear-plus-nonlinear | 500 | cpu_bartmachine_plain | 0.943 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | pi_coverage_bartmachine | 0.948 | 0.001 | 100 |
| linear-plus-nonlinear | 500 | pi_coverage_bartmachine_plain | 0.947 | 0.001 | 100 |
| linear-plus-nonlinear | 500 | pi_width_bartmachine | 2.111 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | pi_width_bartmachine_plain | 2.140 | 0.007 | 100 |
| linear-plus-nonlinear | 500 | rmse_f_bartmachine | 0.204 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | rmse_f_bartmachine_plain | 0.235 | 0.002 | 100 |
| linear-plus-nonlinear | 500 | seconds_bartmachine | 0.298 | 0.003 | 100 |
| linear-plus-nonlinear | 500 | seconds_bartmachine_plain | 0.250 | 0.002 | 100 |
| linear-plus-nonlinear | 2000 | beta_bias_bartmachine | -0.008 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | beta_coverage_bartmachine | 0.930 | 0.017 | 100 |
| linear-plus-nonlinear | 2000 | ci_coverage_bartmachine | 0.994 | 0.000 | 100 |
| linear-plus-nonlinear | 2000 | ci_coverage_bartmachine_plain | 0.993 | 0.000 | 100 |
| linear-plus-nonlinear | 2000 | ci_width_bartmachine | 0.730 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | ci_width_bartmachine_plain | 0.818 | 0.002 | 100 |
| linear-plus-nonlinear | 2000 | cpu_bartmachine | 2.844 | 0.004 | 100 |
| linear-plus-nonlinear | 2000 | cpu_bartmachine_plain | 2.349 | 0.002 | 100 |
| linear-plus-nonlinear | 2000 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | pi_coverage_bartmachine_plain | 0.949 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | pi_width_bartmachine | 2.021 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | pi_width_bartmachine_plain | 2.040 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | rmse_f_bartmachine | 0.127 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | rmse_f_bartmachine_plain | 0.147 | 0.001 | 100 |
| linear-plus-nonlinear | 2000 | seconds_bartmachine | 0.758 | 0.003 | 100 |
| linear-plus-nonlinear | 2000 | seconds_bartmachine_plain | 0.608 | 0.003 | 100 |
| sim-linear | 500 | beta_bias_bartmachine | 0.001 | 0.004 | 100 |
| sim-linear | 500 | beta_coverage_bartmachine | 0.958 | 0.009 | 100 |
| sim-linear | 500 | ci_coverage_bartmachine | 0.998 | 0.000 | 100 |
| sim-linear | 500 | ci_coverage_bartmachine_plain | 0.998 | 0.000 | 100 |
| sim-linear | 500 | ci_width_bartmachine | 1.098 | 0.005 | 100 |
| sim-linear | 500 | ci_width_bartmachine_plain | 1.202 | 0.005 | 100 |
| sim-linear | 500 | cpu_bartmachine | 1.136 | 0.002 | 100 |
| sim-linear | 500 | cpu_bartmachine_plain | 0.953 | 0.001 | 100 |
| sim-linear | 500 | pi_coverage_bartmachine | 0.950 | 0.001 | 100 |
| sim-linear | 500 | pi_coverage_bartmachine_plain | 0.946 | 0.001 | 100 |
| sim-linear | 500 | pi_width_bartmachine | 2.078 | 0.007 | 100 |
| sim-linear | 500 | pi_width_bartmachine_plain | 2.075 | 0.006 | 100 |
| sim-linear | 500 | rmse_f_bartmachine | 0.172 | 0.002 | 100 |
| sim-linear | 500 | rmse_f_bartmachine_plain | 0.193 | 0.002 | 100 |
| sim-linear | 500 | seconds_bartmachine | 0.299 | 0.003 | 100 |
| sim-linear | 500 | seconds_bartmachine_plain | 0.250 | 0.001 | 100 |
| sim-linear | 2000 | beta_bias_bartmachine | -0.002 | 0.002 | 100 |
| sim-linear | 2000 | beta_coverage_bartmachine | 0.968 | 0.008 | 100 |
| sim-linear | 2000 | ci_coverage_bartmachine | 0.997 | 0.000 | 100 |
| sim-linear | 2000 | ci_coverage_bartmachine_plain | 0.995 | 0.000 | 100 |
| sim-linear | 2000 | ci_width_bartmachine | 0.714 | 0.003 | 100 |
| sim-linear | 2000 | ci_width_bartmachine_plain | 0.761 | 0.003 | 100 |
| sim-linear | 2000 | cpu_bartmachine | 2.913 | 0.003 | 100 |
| sim-linear | 2000 | cpu_bartmachine_plain | 2.386 | 0.003 | 100 |
| sim-linear | 2000 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| sim-linear | 2000 | pi_coverage_bartmachine_plain | 0.947 | 0.001 | 100 |
| sim-linear | 2000 | pi_width_bartmachine | 2.015 | 0.003 | 100 |
| sim-linear | 2000 | pi_width_bartmachine_plain | 2.018 | 0.003 | 100 |
| sim-linear | 2000 | rmse_f_bartmachine | 0.113 | 0.001 | 100 |
| sim-linear | 2000 | rmse_f_bartmachine_plain | 0.127 | 0.001 | 100 |
| sim-linear | 2000 | seconds_bartmachine | 0.776 | 0.004 | 100 |
| sim-linear | 2000 | seconds_bartmachine_plain | 0.617 | 0.003 | 100 |

### sim-grouped

Note of 2026-12-31: these fits have the inverse gamma prior of the variance between groups that 2.4.0 replaced. It is why the interval of tau^2 covers too little here (`tau_sq_covered_bartmachine`); with the
half-Cauchy prior of 2.4.0 it covers 0.925 at n = 500 and 0.945 at n = 2,000 (200 replicates) (`calibration/sampler_additions/group_variance/`).

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| random-intercepts-20-groups | 500 | b_cor_bartmachine | 0.973 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | ci_coverage_bartmachine | 0.983 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | ci_coverage_bartmachine_plain | 0.980 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | ci_coverage_matched | 0.982 | 0.003 | 10 |
| random-intercepts-20-groups | 500 | ci_coverage_rbart_vi | 0.979 | 0.004 | 10 |
| random-intercepts-20-groups | 500 | ci_width_bartmachine | 2.763 | 0.011 | 100 |
| random-intercepts-20-groups | 500 | ci_width_bartmachine_plain | 2.828 | 0.010 | 100 |
| random-intercepts-20-groups | 500 | ci_width_matched | 3.183 | 0.042 | 10 |
| random-intercepts-20-groups | 500 | ci_width_rbart_vi | 3.084 | 0.038 | 10 |
| random-intercepts-20-groups | 500 | cpu_bartmachine | 0.649 | 0.002 | 100 |
| random-intercepts-20-groups | 500 | cpu_bartmachine_plain | 0.560 | 0.002 | 100 |
| random-intercepts-20-groups | 500 | cpu_matched | 0.627 | 0.011 | 10 |
| random-intercepts-20-groups | 500 | cpu_rbart_vi | 3.982 | 0.023 | 10 |
| random-intercepts-20-groups | 500 | mem_matched | 36.816 | NA | 1 |
| random-intercepts-20-groups | 500 | mem_rbart_vi | 125.562 | NA | 1 |
| random-intercepts-20-groups | 500 | pi_coverage_bartmachine | 0.944 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | pi_coverage_bartmachine_plain | 0.945 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | pi_coverage_matched | 0.942 | 0.005 | 10 |
| random-intercepts-20-groups | 500 | pi_coverage_rbart_vi | 0.941 | 0.005 | 10 |
| random-intercepts-20-groups | 500 | pi_width_bartmachine | 4.398 | 0.015 | 100 |
| random-intercepts-20-groups | 500 | pi_width_bartmachine_plain | 4.477 | 0.016 | 100 |
| random-intercepts-20-groups | 500 | pi_width_matched | 4.621 | 0.084 | 10 |
| random-intercepts-20-groups | 500 | pi_width_rbart_vi | 4.637 | 0.080 | 10 |
| random-intercepts-20-groups | 500 | rmse_f_bartmachine | 0.565 | 0.004 | 100 |
| random-intercepts-20-groups | 500 | rmse_f_bartmachine_plain | 0.598 | 0.004 | 100 |
| random-intercepts-20-groups | 500 | rmse_f_matched | 0.653 | 0.017 | 10 |
| random-intercepts-20-groups | 500 | rmse_f_rbart_vi | 0.645 | 0.020 | 10 |
| random-intercepts-20-groups | 500 | seconds_bartmachine | 0.167 | 0.001 | 100 |
| random-intercepts-20-groups | 500 | seconds_bartmachine_plain | 0.145 | 0.002 | 100 |
| random-intercepts-20-groups | 500 | seconds_matched | 0.167 | 0.011 | 10 |
| random-intercepts-20-groups | 500 | seconds_rbart_vi | 3.963 | 0.023 | 10 |
| random-intercepts-20-groups | 500 | tau_sq_covered_bartmachine | 0.820 | 0.039 | 100 |
| random-intercepts-20-groups | 500 | tau_sq_mean_bartmachine | 1.587 | 0.037 | 100 |
| random-intercepts-20-groups | 2000 | b_cor_bartmachine | 0.994 | 0.000 | 100 |
| random-intercepts-20-groups | 2000 | ci_coverage_bartmachine | 0.985 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | ci_coverage_bartmachine_plain | 0.985 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | ci_coverage_matched | 0.987 | 0.001 | 10 |
| random-intercepts-20-groups | 2000 | ci_coverage_rbart_vi | 0.982 | 0.002 | 10 |
| random-intercepts-20-groups | 2000 | ci_width_bartmachine | 1.754 | 0.004 | 100 |
| random-intercepts-20-groups | 2000 | ci_width_bartmachine_plain | 1.784 | 0.004 | 100 |
| random-intercepts-20-groups | 2000 | ci_width_matched | 1.946 | 0.010 | 10 |
| random-intercepts-20-groups | 2000 | ci_width_rbart_vi | 1.853 | 0.007 | 10 |
| random-intercepts-20-groups | 2000 | cpu_bartmachine | 1.609 | 0.004 | 100 |
| random-intercepts-20-groups | 2000 | cpu_bartmachine_plain | 1.359 | 0.004 | 100 |
| random-intercepts-20-groups | 2000 | cpu_matched | 1.611 | 0.015 | 10 |
| random-intercepts-20-groups | 2000 | cpu_rbart_vi | 5.597 | 0.040 | 10 |
| random-intercepts-20-groups | 2000 | mem_matched | 73.066 | NA | 1 |
| random-intercepts-20-groups | 2000 | mem_rbart_vi | 187.055 | NA | 1 |
| random-intercepts-20-groups | 2000 | pi_coverage_bartmachine | 0.950 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | pi_coverage_bartmachine_plain | 0.952 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | pi_coverage_matched | 0.953 | 0.002 | 10 |
| random-intercepts-20-groups | 2000 | pi_coverage_rbart_vi | 0.951 | 0.003 | 10 |
| random-intercepts-20-groups | 2000 | pi_width_bartmachine | 4.153 | 0.006 | 100 |
| random-intercepts-20-groups | 2000 | pi_width_bartmachine_plain | 4.181 | 0.006 | 100 |
| random-intercepts-20-groups | 2000 | pi_width_matched | 4.235 | 0.018 | 10 |
| random-intercepts-20-groups | 2000 | pi_width_rbart_vi | 4.218 | 0.017 | 10 |
| random-intercepts-20-groups | 2000 | rmse_f_bartmachine | 0.345 | 0.002 | 100 |
| random-intercepts-20-groups | 2000 | rmse_f_bartmachine_plain | 0.349 | 0.002 | 100 |
| random-intercepts-20-groups | 2000 | rmse_f_matched | 0.381 | 0.004 | 10 |
| random-intercepts-20-groups | 2000 | rmse_f_rbart_vi | 0.381 | 0.005 | 10 |
| random-intercepts-20-groups | 2000 | seconds_bartmachine | 0.434 | 0.003 | 100 |
| random-intercepts-20-groups | 2000 | seconds_bartmachine_plain | 0.348 | 0.001 | 100 |
| random-intercepts-20-groups | 2000 | seconds_matched | 0.427 | 0.004 | 10 |
| random-intercepts-20-groups | 2000 | seconds_rbart_vi | 5.576 | 0.041 | 10 |
| random-intercepts-20-groups | 2000 | tau_sq_covered_bartmachine | 0.770 | 0.042 | 100 |
| random-intercepts-20-groups | 2000 | tau_sq_mean_bartmachine | 1.598 | 0.036 | 100 |

### sim-aft

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| aft-light-censoring | 500 | ci_coverage_abart | 0.997 | 0.001 | 10 |
| aft-light-censoring | 500 | ci_coverage_bartmachine | 0.994 | 0.001 | 100 |
| aft-light-censoring | 500 | ci_coverage_bartmachine_ignoring_censoring | 0.979 | 0.001 | 100 |
| aft-light-censoring | 500 | ci_coverage_matched | 0.996 | 0.001 | 10 |
| aft-light-censoring | 500 | ci_width_abart | 1.150 | 0.039 | 10 |
| aft-light-censoring | 500 | ci_width_bartmachine | 1.111 | 0.013 | 100 |
| aft-light-censoring | 500 | ci_width_bartmachine_ignoring_censoring | 1.243 | 0.020 | 100 |
| aft-light-censoring | 500 | ci_width_matched | 1.082 | 0.030 | 10 |
| aft-light-censoring | 500 | cpu_abart | 13.024 | 0.047 | 10 |
| aft-light-censoring | 500 | cpu_bartmachine | 0.906 | 0.003 | 100 |
| aft-light-censoring | 500 | cpu_bartmachine_ignoring_censoring | 0.756 | 0.002 | 100 |
| aft-light-censoring | 500 | cpu_matched | 0.881 | 0.005 | 10 |
| aft-light-censoring | 500 | mem_abart | 2614.543 | NA | 1 |
| aft-light-censoring | 500 | mem_matched | 39.965 | NA | 1 |
| aft-light-censoring | 500 | pi_coverage_abart | 0.994 | 0.002 | 10 |
| aft-light-censoring | 500 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| aft-light-censoring | 500 | pi_coverage_bartmachine_ignoring_censoring | 0.983 | 0.001 | 100 |
| aft-light-censoring | 500 | pi_coverage_matched | 0.952 | 0.003 | 10 |
| aft-light-censoring | 500 | pi_width_abart | 2.977 | 0.063 | 10 |
| aft-light-censoring | 500 | pi_width_bartmachine | 2.100 | 0.007 | 100 |
| aft-light-censoring | 500 | pi_width_bartmachine_ignoring_censoring | 2.737 | 0.024 | 100 |
| aft-light-censoring | 500 | pi_width_matched | 2.108 | 0.021 | 10 |
| aft-light-censoring | 500 | rmse_f_abart | 0.174 | 0.004 | 10 |
| aft-light-censoring | 500 | rmse_f_bartmachine | 0.194 | 0.003 | 100 |
| aft-light-censoring | 500 | rmse_f_bartmachine_ignoring_censoring | 0.267 | 0.004 | 100 |
| aft-light-censoring | 500 | rmse_f_matched | 0.184 | 0.005 | 10 |
| aft-light-censoring | 500 | seconds_abart | 13.026 | 0.049 | 10 |
| aft-light-censoring | 500 | seconds_bartmachine | 0.239 | 0.001 | 100 |
| aft-light-censoring | 500 | seconds_bartmachine_ignoring_censoring | 0.205 | 0.001 | 100 |
| aft-light-censoring | 500 | seconds_matched | 0.236 | 0.003 | 10 |
| aft-light-censoring | 500 | share_censored | 0.138 | 0.001 | 100 |
| aft-light-censoring | 2000 | ci_coverage_abart | 0.998 | 0.001 | 10 |
| aft-light-censoring | 2000 | ci_coverage_bartmachine | 0.994 | 0.000 | 100 |
| aft-light-censoring | 2000 | ci_coverage_bartmachine_ignoring_censoring | 0.954 | 0.002 | 100 |
| aft-light-censoring | 2000 | ci_coverage_matched | 0.993 | 0.001 | 10 |
| aft-light-censoring | 2000 | ci_width_abart | 0.838 | 0.011 | 10 |
| aft-light-censoring | 2000 | ci_width_bartmachine | 0.768 | 0.004 | 100 |
| aft-light-censoring | 2000 | ci_width_bartmachine_ignoring_censoring | 0.922 | 0.007 | 100 |
| aft-light-censoring | 2000 | ci_width_matched | 0.787 | 0.008 | 10 |
| aft-light-censoring | 2000 | cpu_abart | 30.491 | 0.110 | 10 |
| aft-light-censoring | 2000 | cpu_bartmachine | 2.152 | 0.005 | 100 |
| aft-light-censoring | 2000 | cpu_bartmachine_ignoring_censoring | 1.865 | 0.005 | 100 |
| aft-light-censoring | 2000 | cpu_matched | 2.125 | 0.011 | 10 |
| aft-light-censoring | 2000 | mem_abart | 5094.969 | NA | 1 |
| aft-light-censoring | 2000 | mem_matched | 64.383 | NA | 1 |
| aft-light-censoring | 2000 | pi_coverage_abart | 0.993 | 0.001 | 10 |
| aft-light-censoring | 2000 | pi_coverage_bartmachine | 0.950 | 0.001 | 100 |
| aft-light-censoring | 2000 | pi_coverage_bartmachine_ignoring_censoring | 0.987 | 0.000 | 100 |
| aft-light-censoring | 2000 | pi_coverage_matched | 0.950 | 0.003 | 10 |
| aft-light-censoring | 2000 | pi_width_abart | 2.872 | 0.038 | 10 |
| aft-light-censoring | 2000 | pi_width_bartmachine | 2.025 | 0.003 | 100 |
| aft-light-censoring | 2000 | pi_width_bartmachine_ignoring_censoring | 2.739 | 0.011 | 100 |
| aft-light-censoring | 2000 | pi_width_matched | 2.030 | 0.012 | 10 |
| aft-light-censoring | 2000 | rmse_f_abart | 0.123 | 0.004 | 10 |
| aft-light-censoring | 2000 | rmse_f_bartmachine | 0.136 | 0.001 | 100 |
| aft-light-censoring | 2000 | rmse_f_bartmachine_ignoring_censoring | 0.233 | 0.002 | 100 |
| aft-light-censoring | 2000 | rmse_f_matched | 0.140 | 0.003 | 10 |
| aft-light-censoring | 2000 | seconds_abart | 30.508 | 0.113 | 10 |
| aft-light-censoring | 2000 | seconds_bartmachine | 0.582 | 0.002 | 100 |
| aft-light-censoring | 2000 | seconds_bartmachine_ignoring_censoring | 0.490 | 0.001 | 100 |
| aft-light-censoring | 2000 | seconds_matched | 0.582 | 0.005 | 10 |
| aft-light-censoring | 2000 | share_censored | 0.141 | 0.001 | 100 |
| aft-right-censored | 500 | ci_coverage_abart | 0.560 | 0.048 | 10 |
| aft-right-censored | 500 | ci_coverage_bartmachine | 0.993 | 0.001 | 100 |
| aft-right-censored | 500 | ci_coverage_bartmachine_ignoring_censoring | 0.517 | 0.008 | 100 |
| aft-right-censored | 500 | ci_coverage_matched | 0.992 | 0.002 | 10 |
| aft-right-censored | 500 | ci_width_abart | 2.848 | 0.137 | 10 |
| aft-right-censored | 500 | ci_width_bartmachine | 1.481 | 0.014 | 100 |
| aft-right-censored | 500 | ci_width_bartmachine_ignoring_censoring | 1.712 | 0.020 | 100 |
| aft-right-censored | 500 | ci_width_matched | 1.504 | 0.041 | 10 |
| aft-right-censored | 500 | cpu_abart | 13.316 | 0.150 | 10 |
| aft-right-censored | 500 | cpu_bartmachine | 0.890 | 0.003 | 100 |
| aft-right-censored | 500 | cpu_bartmachine_ignoring_censoring | 0.778 | 0.002 | 100 |
| aft-right-censored | 500 | cpu_matched | 0.858 | 0.007 | 10 |
| aft-right-censored | 500 | mem_abart | 2614.621 | NA | 1 |
| aft-right-censored | 500 | mem_matched | 35.879 | NA | 1 |
| aft-right-censored | 500 | pi_coverage_abart | 1.000 | 0.000 | 10 |
| aft-right-censored | 500 | pi_coverage_bartmachine | 0.949 | 0.001 | 100 |
| aft-right-censored | 500 | pi_coverage_bartmachine_ignoring_censoring | 0.979 | 0.001 | 100 |
| aft-right-censored | 500 | pi_coverage_matched | 0.947 | 0.004 | 10 |
| aft-right-censored | 500 | pi_width_abart | 10.784 | 0.460 | 10 |
| aft-right-censored | 500 | pi_width_bartmachine | 2.230 | 0.012 | 100 |
| aft-right-censored | 500 | pi_width_bartmachine_ignoring_censoring | 4.324 | 0.027 | 100 |
| aft-right-censored | 500 | pi_width_matched | 2.215 | 0.033 | 10 |
| aft-right-censored | 500 | rmse_f_abart | 1.404 | 0.104 | 10 |
| aft-right-censored | 500 | rmse_f_bartmachine | 0.269 | 0.004 | 100 |
| aft-right-censored | 500 | rmse_f_bartmachine_ignoring_censoring | 0.929 | 0.006 | 100 |
| aft-right-censored | 500 | rmse_f_matched | 0.279 | 0.015 | 10 |
| aft-right-censored | 500 | seconds_abart | 13.308 | 0.151 | 10 |
| aft-right-censored | 500 | seconds_bartmachine | 0.234 | 0.001 | 100 |
| aft-right-censored | 500 | seconds_bartmachine_ignoring_censoring | 0.209 | 0.001 | 100 |
| aft-right-censored | 500 | seconds_matched | 0.227 | 0.003 | 10 |
| aft-right-censored | 500 | share_censored | 0.610 | 0.002 | 100 |
| aft-right-censored | 2000 | ci_coverage_abart | 0.374 | 0.026 | 10 |
| aft-right-censored | 2000 | ci_coverage_bartmachine | 0.992 | 0.000 | 100 |
| aft-right-censored | 2000 | ci_coverage_bartmachine_ignoring_censoring | 0.285 | 0.005 | 100 |
| aft-right-censored | 2000 | ci_coverage_matched | 0.989 | 0.002 | 10 |
| aft-right-censored | 2000 | ci_width_abart | 2.088 | 0.044 | 10 |
| aft-right-censored | 2000 | ci_width_bartmachine | 0.993 | 0.004 | 100 |
| aft-right-censored | 2000 | ci_width_bartmachine_ignoring_censoring | 1.248 | 0.008 | 100 |
| aft-right-censored | 2000 | ci_width_matched | 1.011 | 0.007 | 10 |
| aft-right-censored | 2000 | cpu_abart | 30.967 | 0.077 | 10 |
| aft-right-censored | 2000 | cpu_bartmachine | 2.130 | 0.004 | 100 |
| aft-right-censored | 2000 | cpu_bartmachine_ignoring_censoring | 1.928 | 0.004 | 100 |
| aft-right-censored | 2000 | cpu_matched | 2.102 | 0.012 | 10 |
| aft-right-censored | 2000 | mem_abart | 5095.652 | NA | 1 |
| aft-right-censored | 2000 | mem_matched | 65.262 | NA | 1 |
| aft-right-censored | 2000 | pi_coverage_abart | 1.000 | 0.000 | 10 |
| aft-right-censored | 2000 | pi_coverage_bartmachine | 0.951 | 0.001 | 100 |
| aft-right-censored | 2000 | pi_coverage_bartmachine_ignoring_censoring | 0.982 | 0.001 | 100 |
| aft-right-censored | 2000 | pi_coverage_matched | 0.958 | 0.002 | 10 |
| aft-right-censored | 2000 | pi_width_abart | 9.615 | 0.197 | 10 |
| aft-right-censored | 2000 | pi_width_bartmachine | 2.095 | 0.005 | 100 |
| aft-right-censored | 2000 | pi_width_bartmachine_ignoring_censoring | 4.252 | 0.012 | 100 |
| aft-right-censored | 2000 | pi_width_matched | 2.137 | 0.012 | 10 |
| aft-right-censored | 2000 | rmse_f_abart | 1.225 | 0.042 | 10 |
| aft-right-censored | 2000 | rmse_f_bartmachine | 0.179 | 0.001 | 100 |
| aft-right-censored | 2000 | rmse_f_bartmachine_ignoring_censoring | 0.907 | 0.003 | 100 |
| aft-right-censored | 2000 | rmse_f_matched | 0.184 | 0.005 | 10 |
| aft-right-censored | 2000 | seconds_abart | 30.973 | 0.076 | 10 |
| aft-right-censored | 2000 | seconds_bartmachine | 0.577 | 0.002 | 100 |
| aft-right-censored | 2000 | seconds_bartmachine_ignoring_censoring | 0.506 | 0.001 | 100 |
| aft-right-censored | 2000 | seconds_matched | 0.570 | 0.002 | 10 |
| aft-right-censored | 2000 | share_censored | 0.611 | 0.001 | 100 |

### sim-ordinal

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| cumulative-cloglog-4-levels | 500 | accuracy_bartmachine | 0.438 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | accuracy_bartmachine_cloglog | 0.441 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | brier_bartmachine | 0.653 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | brier_bartmachine_cloglog | 0.649 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 500 | cpu_bartmachine | 1.647 | 0.003 | 100 |
| cumulative-cloglog-4-levels | 500 | cpu_bartmachine_cloglog | 2.882 | 0.003 | 100 |
| cumulative-cloglog-4-levels | 500 | log_loss_bartmachine | 1.180 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | log_loss_bartmachine_cloglog | 1.167 | 0.002 | 100 |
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
| cumulative-cloglog-4-levels | 500 | seconds_bartmachine | 0.438 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 500 | seconds_bartmachine_cloglog | 0.753 | 0.004 | 100 |
| cumulative-cloglog-4-levels | 2000 | accuracy_bartmachine | 0.444 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | accuracy_bartmachine_cloglog | 0.450 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | brier_bartmachine | 0.643 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | brier_bartmachine_cloglog | 0.638 | 0.001 | 100 |
| cumulative-cloglog-4-levels | 2000 | cpu_bartmachine | 4.634 | 0.007 | 100 |
| cumulative-cloglog-4-levels | 2000 | cpu_bartmachine_cloglog | 9.251 | 0.009 | 100 |
| cumulative-cloglog-4-levels | 2000 | log_loss_bartmachine | 1.159 | 0.002 | 100 |
| cumulative-cloglog-4-levels | 2000 | log_loss_bartmachine_cloglog | 1.144 | 0.002 | 100 |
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
| cumulative-cloglog-4-levels | 2000 | seconds_bartmachine | 1.262 | 0.005 | 100 |
| cumulative-cloglog-4-levels | 2000 | seconds_bartmachine_cloglog | 2.442 | 0.010 | 100 |
| cumulative-probit-4-levels | 500 | accuracy_bartmachine | 0.443 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | accuracy_bartmachine_cloglog | 0.434 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | brier_bartmachine | 0.651 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | brier_bartmachine_cloglog | 0.656 | 0.001 | 100 |
| cumulative-probit-4-levels | 500 | cpu_bartmachine | 1.644 | 0.003 | 100 |
| cumulative-probit-4-levels | 500 | cpu_bartmachine_cloglog | 2.869 | 0.003 | 100 |
| cumulative-probit-4-levels | 500 | log_loss_bartmachine | 1.172 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | log_loss_bartmachine_cloglog | 1.184 | 0.002 | 100 |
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
| cumulative-probit-4-levels | 500 | seconds_bartmachine | 0.437 | 0.002 | 100 |
| cumulative-probit-4-levels | 500 | seconds_bartmachine_cloglog | 0.748 | 0.003 | 100 |
| cumulative-probit-4-levels | 2000 | accuracy_bartmachine | 0.456 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | accuracy_bartmachine_cloglog | 0.448 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | brier_bartmachine | 0.639 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | brier_bartmachine_cloglog | 0.644 | 0.001 | 100 |
| cumulative-probit-4-levels | 2000 | cpu_bartmachine | 4.689 | 0.008 | 100 |
| cumulative-probit-4-levels | 2000 | cpu_bartmachine_cloglog | 9.240 | 0.011 | 100 |
| cumulative-probit-4-levels | 2000 | log_loss_bartmachine | 1.147 | 0.002 | 100 |
| cumulative-probit-4-levels | 2000 | log_loss_bartmachine_cloglog | 1.164 | 0.002 | 100 |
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
| cumulative-probit-4-levels | 2000 | seconds_bartmachine | 1.276 | 0.005 | 100 |
| cumulative-probit-4-levels | 2000 | seconds_bartmachine_cloglog | 2.438 | 0.010 | 100 |

### sim-heteroskedastic-forest

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| friedman-300-homoskedastic | 500 | ci_coverage_bartmachine | 0.985 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | ci_coverage_bartmachine_plain | 0.991 | 0.000 | 100 |
| friedman-300-homoskedastic | 500 | ci_coverage_matched | 0.954 | 0.002 | 10 |
| friedman-300-homoskedastic | 500 | ci_coverage_stochtree | 0.871 | 0.006 | 10 |
| friedman-300-homoskedastic | 500 | ci_width_bartmachine | 5.322 | 0.030 | 100 |
| friedman-300-homoskedastic | 500 | ci_width_bartmachine_plain | 4.798 | 0.036 | 100 |
| friedman-300-homoskedastic | 500 | ci_width_matched | 7.354 | 0.092 | 10 |
| friedman-300-homoskedastic | 500 | ci_width_stochtree | 6.273 | 0.110 | 10 |
| friedman-300-homoskedastic | 500 | cpu_bartmachine | 1.771 | 0.003 | 100 |
| friedman-300-homoskedastic | 500 | cpu_bartmachine_plain | 0.856 | 0.002 | 100 |
| friedman-300-homoskedastic | 500 | cpu_matched | 1.710 | 0.007 | 10 |
| friedman-300-homoskedastic | 500 | cpu_stochtree | 8.401 | 0.092 | 10 |
| friedman-300-homoskedastic | 500 | mem_matched | 50.441 | NA | 1 |
| friedman-300-homoskedastic | 500 | mem_stochtree | 419.129 | NA | 1 |
| friedman-300-homoskedastic | 500 | pi_coverage_bartmachine | 0.969 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_bartmachine_plain | 0.965 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_matched | 0.962 | 0.003 | 10 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_bartmachine | 0.969 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_bartmachine_plain | 0.965 | 0.001 | 100 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_matched | 0.962 | 0.003 | 10 |
| friedman-300-homoskedastic | 500 | pi_coverage_noisiest_third_stochtree | 0.904 | 0.006 | 10 |
| friedman-300-homoskedastic | 500 | pi_coverage_stochtree | 0.904 | 0.006 | 10 |
| friedman-300-homoskedastic | 500 | pi_width_bartmachine | 6.369 | 0.030 | 100 |
| friedman-300-homoskedastic | 500 | pi_width_bartmachine_plain | 5.655 | 0.033 | 100 |
| friedman-300-homoskedastic | 500 | pi_width_matched | 8.601 | 0.097 | 10 |
| friedman-300-homoskedastic | 500 | pi_width_stochtree | 7.634 | 0.124 | 10 |
| friedman-300-homoskedastic | 500 | rmse_f_bartmachine | 0.993 | 0.011 | 100 |
| friedman-300-homoskedastic | 500 | rmse_f_bartmachine_plain | 0.815 | 0.010 | 100 |
| friedman-300-homoskedastic | 500 | rmse_f_matched | 1.770 | 0.025 | 10 |
| friedman-300-homoskedastic | 500 | rmse_f_stochtree | 2.055 | 0.037 | 10 |
| friedman-300-homoskedastic | 500 | rmse_s_bartmachine | 0.235 | 0.003 | 100 |
| friedman-300-homoskedastic | 500 | rmse_s_matched | 0.105 | 0.009 | 10 |
| friedman-300-homoskedastic | 500 | rmse_s_stochtree | 0.179 | 0.014 | 10 |
| friedman-300-homoskedastic | 500 | s_ci_coverage_bartmachine | 1.000 | 0.000 | 100 |
| friedman-300-homoskedastic | 500 | seconds_bartmachine | 0.469 | 0.003 | 100 |
| friedman-300-homoskedastic | 500 | seconds_bartmachine_plain | 0.231 | 0.002 | 100 |
| friedman-300-homoskedastic | 500 | seconds_matched | 0.445 | 0.003 | 10 |
| friedman-300-homoskedastic | 500 | seconds_stochtree | 8.383 | 0.092 | 10 |
| friedman-300-homoskedastic | 2000 | ci_coverage_bartmachine | 0.988 | 0.000 | 100 |
| friedman-300-homoskedastic | 2000 | ci_coverage_bartmachine_plain | 0.989 | 0.000 | 100 |
| friedman-300-homoskedastic | 2000 | ci_coverage_matched | 0.920 | 0.007 | 10 |
| friedman-300-homoskedastic | 2000 | ci_coverage_stochtree | 0.867 | 0.011 | 10 |
| friedman-300-homoskedastic | 2000 | ci_width_bartmachine | 2.159 | 0.004 | 100 |
| friedman-300-homoskedastic | 2000 | ci_width_bartmachine_plain | 2.123 | 0.004 | 100 |
| friedman-300-homoskedastic | 2000 | ci_width_matched | 3.770 | 0.030 | 10 |
| friedman-300-homoskedastic | 2000 | ci_width_stochtree | 3.182 | 0.046 | 10 |
| friedman-300-homoskedastic | 2000 | cpu_bartmachine | 5.399 | 0.020 | 100 |
| friedman-300-homoskedastic | 2000 | cpu_bartmachine_plain | 2.170 | 0.005 | 100 |
| friedman-300-homoskedastic | 2000 | cpu_matched | 5.658 | 0.046 | 10 |
| friedman-300-homoskedastic | 2000 | cpu_stochtree | 24.014 | 0.107 | 10 |
| friedman-300-homoskedastic | 2000 | mem_matched | 128.664 | NA | 1 |
| friedman-300-homoskedastic | 2000 | mem_stochtree | 497.148 | NA | 1 |
| friedman-300-homoskedastic | 2000 | pi_coverage_bartmachine | 0.960 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_bartmachine_plain | 0.956 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_matched | 0.979 | 0.002 | 10 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_bartmachine | 0.960 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_bartmachine_plain | 0.956 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_matched | 0.979 | 0.002 | 10 |
| friedman-300-homoskedastic | 2000 | pi_coverage_noisiest_third_stochtree | 0.954 | 0.003 | 10 |
| friedman-300-homoskedastic | 2000 | pi_coverage_stochtree | 0.954 | 0.003 | 10 |
| friedman-300-homoskedastic | 2000 | pi_width_bartmachine | 4.484 | 0.006 | 100 |
| friedman-300-homoskedastic | 2000 | pi_width_bartmachine_plain | 4.343 | 0.006 | 100 |
| friedman-300-homoskedastic | 2000 | pi_width_matched | 6.847 | 0.070 | 10 |
| friedman-300-homoskedastic | 2000 | pi_width_stochtree | 6.057 | 0.085 | 10 |
| friedman-300-homoskedastic | 2000 | rmse_f_bartmachine | 0.399 | 0.002 | 100 |
| friedman-300-homoskedastic | 2000 | rmse_f_bartmachine_plain | 0.393 | 0.002 | 100 |
| friedman-300-homoskedastic | 2000 | rmse_f_matched | 1.238 | 0.043 | 10 |
| friedman-300-homoskedastic | 2000 | rmse_f_stochtree | 1.146 | 0.048 | 10 |
| friedman-300-homoskedastic | 2000 | rmse_s_bartmachine | 0.095 | 0.001 | 100 |
| friedman-300-homoskedastic | 2000 | rmse_s_matched | 0.550 | 0.026 | 10 |
| friedman-300-homoskedastic | 2000 | rmse_s_stochtree | 0.459 | 0.035 | 10 |
| friedman-300-homoskedastic | 2000 | s_ci_coverage_bartmachine | 1.000 | 0.000 | 100 |
| friedman-300-homoskedastic | 2000 | seconds_bartmachine | 1.430 | 0.007 | 100 |
| friedman-300-homoskedastic | 2000 | seconds_bartmachine_plain | 0.571 | 0.002 | 100 |
| friedman-300-homoskedastic | 2000 | seconds_matched | 1.503 | 0.019 | 10 |
| friedman-300-homoskedastic | 2000 | seconds_stochtree | 23.978 | 0.107 | 10 |
| heteroskedastic | 500 | ci_coverage_bartmachine | 0.985 | 0.001 | 100 |
| heteroskedastic | 500 | ci_coverage_bartmachine_plain | 0.982 | 0.001 | 100 |
| heteroskedastic | 500 | ci_coverage_matched | 0.983 | 0.002 | 10 |
| heteroskedastic | 500 | ci_coverage_stochtree | 0.948 | 0.006 | 10 |
| heteroskedastic | 500 | ci_width_bartmachine | 2.244 | 0.011 | 100 |
| heteroskedastic | 500 | ci_width_bartmachine_plain | 2.764 | 0.014 | 100 |
| heteroskedastic | 500 | ci_width_matched | 2.576 | 0.027 | 10 |
| heteroskedastic | 500 | ci_width_stochtree | 2.221 | 0.025 | 10 |
| heteroskedastic | 500 | cpu_bartmachine | 1.568 | 0.003 | 100 |
| heteroskedastic | 500 | cpu_bartmachine_plain | 0.740 | 0.001 | 100 |
| heteroskedastic | 500 | cpu_matched | 1.539 | 0.007 | 10 |
| heteroskedastic | 500 | cpu_stochtree | 7.428 | 0.047 | 10 |
| heteroskedastic | 500 | mem_matched | 47.965 | NA | 1 |
| heteroskedastic | 500 | mem_stochtree | 411.191 | NA | 1 |
| heteroskedastic | 500 | pi_coverage_bartmachine | 0.955 | 0.001 | 100 |
| heteroskedastic | 500 | pi_coverage_bartmachine_plain | 0.926 | 0.001 | 100 |
| heteroskedastic | 500 | pi_coverage_matched | 0.958 | 0.003 | 10 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_bartmachine | 0.945 | 0.002 | 100 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_bartmachine_plain | 0.806 | 0.003 | 100 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_matched | 0.947 | 0.006 | 10 |
| heteroskedastic | 500 | pi_coverage_noisiest_third_stochtree | 0.933 | 0.007 | 10 |
| heteroskedastic | 500 | pi_coverage_stochtree | 0.931 | 0.005 | 10 |
| heteroskedastic | 500 | pi_width_bartmachine | 4.267 | 0.017 | 100 |
| heteroskedastic | 500 | pi_width_bartmachine_plain | 4.468 | 0.024 | 100 |
| heteroskedastic | 500 | pi_width_matched | 4.463 | 0.018 | 10 |
| heteroskedastic | 500 | pi_width_stochtree | 4.190 | 0.034 | 10 |
| heteroskedastic | 500 | rmse_f_bartmachine | 0.436 | 0.004 | 100 |
| heteroskedastic | 500 | rmse_f_bartmachine_plain | 0.569 | 0.005 | 100 |
| heteroskedastic | 500 | rmse_f_matched | 0.506 | 0.011 | 10 |
| heteroskedastic | 500 | rmse_f_stochtree | 0.563 | 0.020 | 10 |
| heteroskedastic | 500 | rmse_s_bartmachine | 0.193 | 0.003 | 100 |
| heteroskedastic | 500 | rmse_s_matched | 0.204 | 0.007 | 10 |
| heteroskedastic | 500 | rmse_s_stochtree | 0.202 | 0.010 | 10 |
| heteroskedastic | 500 | s_ci_coverage_bartmachine | 0.975 | 0.003 | 100 |
| heteroskedastic | 500 | seconds_bartmachine | 0.409 | 0.002 | 100 |
| heteroskedastic | 500 | seconds_bartmachine_plain | 0.194 | 0.001 | 100 |
| heteroskedastic | 500 | seconds_matched | 0.399 | 0.004 | 10 |
| heteroskedastic | 500 | seconds_stochtree | 7.410 | 0.046 | 10 |
| heteroskedastic | 2000 | ci_coverage_bartmachine | 0.984 | 0.001 | 100 |
| heteroskedastic | 2000 | ci_coverage_bartmachine_plain | 0.980 | 0.001 | 100 |
| heteroskedastic | 2000 | ci_coverage_matched | 0.987 | 0.002 | 10 |
| heteroskedastic | 2000 | ci_coverage_stochtree | 0.905 | 0.007 | 10 |
| heteroskedastic | 2000 | ci_width_bartmachine | 1.227 | 0.005 | 100 |
| heteroskedastic | 2000 | ci_width_bartmachine_plain | 1.942 | 0.006 | 100 |
| heteroskedastic | 2000 | ci_width_matched | 1.420 | 0.011 | 10 |
| heteroskedastic | 2000 | ci_width_stochtree | 1.179 | 0.012 | 10 |
| heteroskedastic | 2000 | cpu_bartmachine | 4.730 | 0.010 | 100 |
| heteroskedastic | 2000 | cpu_bartmachine_plain | 1.880 | 0.003 | 100 |
| heteroskedastic | 2000 | cpu_matched | 4.803 | 0.054 | 10 |
| heteroskedastic | 2000 | cpu_stochtree | 22.103 | 0.090 | 10 |
| heteroskedastic | 2000 | mem_matched | 78.078 | NA | 1 |
| heteroskedastic | 2000 | mem_stochtree | 479.031 | NA | 1 |
| heteroskedastic | 2000 | pi_coverage_bartmachine | 0.960 | 0.001 | 100 |
| heteroskedastic | 2000 | pi_coverage_bartmachine_plain | 0.929 | 0.001 | 100 |
| heteroskedastic | 2000 | pi_coverage_matched | 0.961 | 0.002 | 10 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_bartmachine | 0.954 | 0.001 | 100 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_bartmachine_plain | 0.805 | 0.002 | 100 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_matched | 0.955 | 0.002 | 10 |
| heteroskedastic | 2000 | pi_coverage_noisiest_third_stochtree | 0.949 | 0.003 | 10 |
| heteroskedastic | 2000 | pi_coverage_stochtree | 0.937 | 0.003 | 10 |
| heteroskedastic | 2000 | pi_width_bartmachine | 3.934 | 0.010 | 100 |
| heteroskedastic | 2000 | pi_width_bartmachine_plain | 4.337 | 0.011 | 100 |
| heteroskedastic | 2000 | pi_width_matched | 3.966 | 0.024 | 10 |
| heteroskedastic | 2000 | pi_width_stochtree | 3.833 | 0.026 | 10 |
| heteroskedastic | 2000 | rmse_f_bartmachine | 0.232 | 0.001 | 100 |
| heteroskedastic | 2000 | rmse_f_bartmachine_plain | 0.418 | 0.004 | 100 |
| heteroskedastic | 2000 | rmse_f_matched | 0.268 | 0.005 | 10 |
| heteroskedastic | 2000 | rmse_f_stochtree | 0.340 | 0.008 | 10 |
| heteroskedastic | 2000 | rmse_s_bartmachine | 0.106 | 0.001 | 100 |
| heteroskedastic | 2000 | rmse_s_matched | 0.109 | 0.005 | 10 |
| heteroskedastic | 2000 | rmse_s_stochtree | 0.115 | 0.006 | 10 |
| heteroskedastic | 2000 | s_ci_coverage_bartmachine | 0.996 | 0.000 | 100 |
| heteroskedastic | 2000 | seconds_bartmachine | 1.253 | 0.003 | 100 |
| heteroskedastic | 2000 | seconds_bartmachine_plain | 0.490 | 0.001 | 100 |
| heteroskedastic | 2000 | seconds_matched | 1.280 | 0.020 | 10 |
| heteroskedastic | 2000 | seconds_stochtree | 22.081 | 0.090 | 10 |

### sim-bcf

| setting | n | metric | mean | se | reps |
|---|---|---|---|---|---|
| heterogeneous | 500 | ate_bias_bartmachine_bcf | 0.031 | 0.015 | 100 |
| heterogeneous | 500 | ate_bias_bartmachine_slearner | 0.056 | 0.015 | 100 |
| heterogeneous | 500 | ate_bias_stochtree_bcf | -0.002 | 0.057 | 10 |
| heterogeneous | 500 | ate_ci_width_bartmachine_bcf | 0.604 | 0.007 | 100 |
| heterogeneous | 500 | ate_ci_width_bartmachine_slearner | 0.600 | 0.006 | 100 |
| heterogeneous | 500 | ate_ci_width_stochtree_bcf | 0.559 | 0.016 | 10 |
| heterogeneous | 500 | ate_covered_bartmachine_bcf | 0.960 | 0.020 | 100 |
| heterogeneous | 500 | ate_covered_bartmachine_slearner | 0.940 | 0.024 | 100 |
| heterogeneous | 500 | ate_covered_stochtree_bcf | 0.900 | 0.100 | 10 |
| heterogeneous | 500 | cate_coverage_bartmachine_bcf | 0.952 | 0.003 | 100 |
| heterogeneous | 500 | cate_coverage_bartmachine_slearner | 0.968 | 0.002 | 100 |
| heterogeneous | 500 | cate_coverage_stochtree_bcf | 0.872 | 0.017 | 10 |
| heterogeneous | 500 | cate_rmse_bartmachine_bcf | 0.616 | 0.011 | 100 |
| heterogeneous | 500 | cate_rmse_bartmachine_slearner | 0.652 | 0.010 | 100 |
| heterogeneous | 500 | cate_rmse_stochtree_bcf | 0.715 | 0.040 | 10 |
| heterogeneous | 500 | cpu_bartmachine_bcf | 0.895 | 0.002 | 100 |
| heterogeneous | 500 | cpu_bartmachine_slearner | 0.678 | 0.001 | 100 |
| heterogeneous | 500 | cpu_stochtree_bcf | 4.937 | 0.028 | 10 |
| heterogeneous | 500 | mem_bartmachine_bcf | 38.637 | NA | 1 |
| heterogeneous | 500 | mem_stochtree_bcf | 392.973 | NA | 1 |
| heterogeneous | 500 | seconds_bartmachine_bcf | 0.240 | 0.001 | 100 |
| heterogeneous | 500 | seconds_bartmachine_slearner | 0.184 | 0.000 | 100 |
| heterogeneous | 500 | seconds_stochtree_bcf | 4.940 | 0.028 | 10 |
| heterogeneous | 2000 | ate_bias_bartmachine_bcf | 0.002 | 0.006 | 100 |
| heterogeneous | 2000 | ate_bias_bartmachine_slearner | 0.009 | 0.006 | 100 |
| heterogeneous | 2000 | ate_bias_stochtree_bcf | 0.047 | 0.021 | 10 |
| heterogeneous | 2000 | ate_ci_width_bartmachine_bcf | 0.264 | 0.002 | 100 |
| heterogeneous | 2000 | ate_ci_width_bartmachine_slearner | 0.267 | 0.002 | 100 |
| heterogeneous | 2000 | ate_ci_width_stochtree_bcf | 0.263 | 0.006 | 10 |
| heterogeneous | 2000 | ate_covered_bartmachine_bcf | 0.980 | 0.014 | 100 |
| heterogeneous | 2000 | ate_covered_bartmachine_slearner | 0.970 | 0.017 | 100 |
| heterogeneous | 2000 | ate_covered_stochtree_bcf | 0.900 | 0.100 | 10 |
| heterogeneous | 2000 | cate_coverage_bartmachine_bcf | 0.961 | 0.003 | 100 |
| heterogeneous | 2000 | cate_coverage_bartmachine_slearner | 0.974 | 0.001 | 100 |
| heterogeneous | 2000 | cate_coverage_stochtree_bcf | 0.822 | 0.012 | 10 |
| heterogeneous | 2000 | cate_rmse_bartmachine_bcf | 0.308 | 0.004 | 100 |
| heterogeneous | 2000 | cate_rmse_bartmachine_slearner | 0.347 | 0.004 | 100 |
| heterogeneous | 2000 | cate_rmse_stochtree_bcf | 0.402 | 0.011 | 10 |
| heterogeneous | 2000 | cpu_bartmachine_bcf | 2.410 | 0.004 | 100 |
| heterogeneous | 2000 | cpu_bartmachine_slearner | 1.695 | 0.003 | 100 |
| heterogeneous | 2000 | cpu_stochtree_bcf | 13.814 | 0.029 | 10 |
| heterogeneous | 2000 | mem_bartmachine_bcf | 62.609 | NA | 1 |
| heterogeneous | 2000 | mem_stochtree_bcf | 448.992 | NA | 1 |
| heterogeneous | 2000 | seconds_bartmachine_bcf | 0.630 | 0.001 | 100 |
| heterogeneous | 2000 | seconds_bartmachine_slearner | 0.443 | 0.001 | 100 |
| heterogeneous | 2000 | seconds_stochtree_bcf | 13.815 | 0.029 | 10 |
| homogeneous | 500 | ate_bias_bartmachine_bcf | 0.003 | 0.015 | 100 |
| homogeneous | 500 | ate_bias_bartmachine_slearner | 0.022 | 0.014 | 100 |
| homogeneous | 500 | ate_bias_stochtree_bcf | -0.061 | 0.044 | 10 |
| homogeneous | 500 | ate_ci_width_bartmachine_bcf | 0.562 | 0.006 | 100 |
| homogeneous | 500 | ate_ci_width_bartmachine_slearner | 0.572 | 0.006 | 100 |
| homogeneous | 500 | ate_ci_width_stochtree_bcf | 0.546 | 0.013 | 10 |
| homogeneous | 500 | ate_covered_bartmachine_bcf | 0.930 | 0.026 | 100 |
| homogeneous | 500 | ate_covered_bartmachine_slearner | 0.990 | 0.010 | 100 |
| homogeneous | 500 | ate_covered_stochtree_bcf | 1.000 | 0.000 | 10 |
| homogeneous | 500 | cate_coverage_bartmachine_bcf | 0.992 | 0.002 | 100 |
| homogeneous | 500 | cate_coverage_bartmachine_slearner | 0.993 | 0.001 | 100 |
| homogeneous | 500 | cate_coverage_stochtree_bcf | 0.984 | 0.009 | 10 |
| homogeneous | 500 | cate_rmse_bartmachine_bcf | 0.279 | 0.009 | 100 |
| homogeneous | 500 | cate_rmse_bartmachine_slearner | 0.412 | 0.009 | 100 |
| homogeneous | 500 | cate_rmse_stochtree_bcf | 0.296 | 0.027 | 10 |
| homogeneous | 500 | cpu_bartmachine_bcf | 0.892 | 0.002 | 100 |
| homogeneous | 500 | cpu_bartmachine_slearner | 0.667 | 0.002 | 100 |
| homogeneous | 500 | cpu_stochtree_bcf | 4.959 | 0.029 | 10 |
| homogeneous | 500 | mem_bartmachine_bcf | 37.402 | NA | 1 |
| homogeneous | 500 | mem_stochtree_bcf | 389.508 | NA | 1 |
| homogeneous | 500 | seconds_bartmachine_bcf | 0.243 | 0.002 | 100 |
| homogeneous | 500 | seconds_bartmachine_slearner | 0.182 | 0.001 | 100 |
| homogeneous | 500 | seconds_stochtree_bcf | 4.960 | 0.029 | 10 |
| homogeneous | 2000 | ate_bias_bartmachine_bcf | 0.005 | 0.006 | 100 |
| homogeneous | 2000 | ate_bias_bartmachine_slearner | 0.010 | 0.006 | 100 |
| homogeneous | 2000 | ate_bias_stochtree_bcf | 0.006 | 0.015 | 10 |
| homogeneous | 2000 | ate_ci_width_bartmachine_bcf | 0.256 | 0.001 | 100 |
| homogeneous | 2000 | ate_ci_width_bartmachine_slearner | 0.265 | 0.002 | 100 |
| homogeneous | 2000 | ate_ci_width_stochtree_bcf | 0.253 | 0.003 | 10 |
| homogeneous | 2000 | ate_covered_bartmachine_bcf | 0.970 | 0.017 | 100 |
| homogeneous | 2000 | ate_covered_bartmachine_slearner | 0.980 | 0.014 | 100 |
| homogeneous | 2000 | ate_covered_stochtree_bcf | 0.900 | 0.100 | 10 |
| homogeneous | 2000 | cate_coverage_bartmachine_bcf | 0.995 | 0.002 | 100 |
| homogeneous | 2000 | cate_coverage_bartmachine_slearner | 0.992 | 0.002 | 100 |
| homogeneous | 2000 | cate_coverage_stochtree_bcf | 0.994 | 0.004 | 10 |
| homogeneous | 2000 | cate_rmse_bartmachine_bcf | 0.110 | 0.004 | 100 |
| homogeneous | 2000 | cate_rmse_bartmachine_slearner | 0.199 | 0.005 | 100 |
| homogeneous | 2000 | cate_rmse_stochtree_bcf | 0.109 | 0.016 | 10 |
| homogeneous | 2000 | cpu_bartmachine_bcf | 2.412 | 0.005 | 100 |
| homogeneous | 2000 | cpu_bartmachine_slearner | 1.671 | 0.003 | 100 |
| homogeneous | 2000 | cpu_stochtree_bcf | 13.813 | 0.044 | 10 |
| homogeneous | 2000 | mem_bartmachine_bcf | 59.715 | NA | 1 |
| homogeneous | 2000 | mem_stochtree_bcf | 445.211 | NA | 1 |
| homogeneous | 2000 | seconds_bartmachine_bcf | 0.633 | 0.002 | 100 |
| homogeneous | 2000 | seconds_bartmachine_slearner | 0.435 | 0.001 | 100 |
| homogeneous | 2000 | seconds_stochtree_bcf | 13.813 | 0.044 | 10 |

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
| r_forestfires | 465 | seconds_bartmachine | 0.617 | 0.013 | 7 |
| r_forestfires | 465 | seconds_bartmachine_plain | 0.322 | 0.006 | 7 |
| r_forestfires | 465 | seconds_stochtree | 5.803 | 0.101 | 7 |
| r_forestfires | 466 | pi_coverage_bartmachine | 0.895 | 0.028 | 3 |
| r_forestfires | 466 | pi_coverage_bartmachine_plain | 0.961 | 0.011 | 3 |
| r_forestfires | 466 | pi_coverage_stochtree | 0.915 | 0.036 | 3 |
| r_forestfires | 466 | pi_width_bartmachine | 88.944 | 10.479 | 3 |
| r_forestfires | 466 | pi_width_bartmachine_plain | 151.288 | 6.110 | 3 |
| r_forestfires | 466 | pi_width_stochtree | 84.675 | 7.747 | 3 |
| r_forestfires | 466 | rmse_bartmachine | 36.443 | 2.180 | 3 |
| r_forestfires | 466 | rmse_bartmachine_plain | 48.736 | 10.919 | 3 |
| r_forestfires | 466 | rmse_stochtree | 35.686 | 2.018 | 3 |
| r_forestfires | 466 | seconds_bartmachine | 0.592 | 0.003 | 3 |
| r_forestfires | 466 | seconds_bartmachine_plain | 0.315 | 0.002 | 3 |
| r_forestfires | 466 | seconds_stochtree | 5.552 | 0.160 | 3 |

## Multiclass classification (reported only, never gated)

bartMachine's methods at their defaults: `sequential` (seq), `probit_independent` (mnpi), `probit` (mnp) and `logit`, with ranger's probability forest as a reference that is not BART. Simulations have known class probabilities (`mae_p_*`, `cov_ci_p_*` of the 95% credible intervals); real data are cross-validated. `order_mad_seq` / `ref_mad_mnp`: mean absolute change of the probabilities when the class order is reversed / the reference class is the first instead of the last.

### brier

| component | setting | brier_seq | brier_mnpi | brier_mnp | brier_logit | brier_ranger | reps |
|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.088 ± 0.006 | 0.085 ± 0.005 |  | 0.075 ± 0.005 | 0.121 ± 0.005 | 10 |
| bench-multiclass | r_glass | 0.436 ± 0.013 | 0.423 ± 0.014 | 0.388 ± 0.015 | 0.402 ± 0.015 | 0.347 ± 0.013 | 10 |
| bench-multiclass | r_iris | 0.065 ± 0.019 | 0.071 ± 0.020 | 0.069 ± 0.025 | 0.067 ± 0.021 | 0.060 ± 0.024 | 10 |
| bench-multiclass | r_waveform | 0.211 ± 0.007 | 0.205 ± 0.007 | 0.210 ± 0.006 | 0.207 ± 0.007 | 0.237 ± 0.006 | 10 |
| bench-multiclass | r_wine_red | 0.504 ± 0.008 | 0.507 ± 0.008 | 0.506 ± 0.009 | 0.503 ± 0.009 | 0.434 ± 0.009 | 10 |
| bench-multiclass | vehicle | 0.308 ± 0.007 | 0.310 ± 0.008 | 0.278 ± 0.005 | 0.293 ± 0.008 | 0.294 ± 0.010 | 10 |
| bench-multiclass-letters | c_letterrecognition | 0.477 ± 0.006 | 0.424 ± 0.007 |  | 0.388 ± 0.007 | 0.330 ± 0.006 | 10 |
| sim-multiclass | mnl-3 | 0.560 ± 0.002 | 0.562 ± 0.002 | 0.559 ± 0.002 | 0.567 ± 0.002 | 0.567 ± 0.002 | 100 |
| sim-multiclass | mnl-rare-6 | 0.765 ± 0.001 | 0.767 ± 0.001 | 0.761 ± 0.001 | 0.772 ± 0.001 | 0.767 ± 0.001 | 100 |
| sim-multiclass | mnp-corr-3 | 0.437 ± 0.002 | 0.442 ± 0.002 | 0.440 ± 0.002 | 0.445 ± 0.002 | 0.453 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.557 ± 0.002 | 0.559 ± 0.002 | 0.557 ± 0.002 | 0.563 ± 0.002 | 0.564 ± 0.001 | 100 |
| sim-multiclass | ordinal-4 | 0.634 ± 0.002 | 0.635 ± 0.002 | 0.635 ± 0.001 | 0.639 ± 0.002 | 0.638 ± 0.001 | 100 |
| sim-multiclass | rare-6 | 0.746 ± 0.001 | 0.747 ± 0.001 | 0.743 ± 0.001 | 0.753 ± 0.001 | 0.748 ± 0.001 | 100 |
| sim-multiclass | sparse-26 | 0.939 ± 0.000 | 0.937 ± 0.000 |  | 0.937 ± 0.000 | 0.947 ± 0.000 | 100 |

### log_loss

| component | setting | log_loss_seq | log_loss_mnpi | log_loss_mnp | log_loss_logit | log_loss_ranger | reps |
|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.225 ± 0.010 | 0.214 ± 0.009 |  | 0.192 ± 0.009 | 0.325 ± 0.009 | 10 |
| bench-multiclass | r_glass | 0.834 ± 0.022 | 0.814 ± 0.024 | 0.746 ± 0.029 | 0.781 ± 0.027 | 0.668 ± 0.032 | 10 |
| bench-multiclass | r_iris | 0.146 ± 0.023 | 0.160 ± 0.025 | 0.142 ± 0.031 | 0.146 ± 0.026 | 0.103 ± 0.036 | 10 |
| bench-multiclass | r_waveform | 0.339 ± 0.010 | 0.329 ± 0.009 | 0.335 ± 0.009 | 0.333 ± 0.009 | 0.398 ± 0.007 | 10 |
| bench-multiclass | r_wine_red | 0.903 ± 0.016 | 0.911 ± 0.016 | 0.911 ± 0.018 | 0.908 ± 0.018 | 0.808 ± 0.015 | 10 |
| bench-multiclass | vehicle | 0.546 ± 0.011 | 0.552 ± 0.012 | 0.487 ± 0.007 | 0.521 ± 0.010 | 0.504 ± 0.014 | 10 |
| bench-multiclass-letters | c_letterrecognition | 1.201 ± 0.020 | 1.072 ± 0.021 |  | 1.014 ± 0.020 | 0.836 ± 0.014 | 10 |
| sim-multiclass | mnl-3 | 0.937 ± 0.003 | 0.941 ± 0.003 | 0.937 ± 0.003 | 0.948 ± 0.003 | 0.949 ± 0.003 | 100 |
| sim-multiclass | mnl-rare-6 | 1.571 ± 0.004 | 1.577 ± 0.003 | 1.567 ± 0.003 | 1.585 ± 0.004 | 1.577 ± 0.003 | 100 |
| sim-multiclass | mnp-corr-3 | 0.738 ± 0.003 | 0.743 ± 0.003 | 0.740 ± 0.003 | 0.749 ± 0.003 | 0.769 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.930 ± 0.003 | 0.932 ± 0.003 | 0.929 ± 0.003 | 0.939 ± 0.003 | 0.942 ± 0.002 | 100 |
| sim-multiclass | ordinal-4 | 1.172 ± 0.003 | 1.174 ± 0.003 | 1.171 ± 0.003 | 1.180 ± 0.003 | 1.178 ± 0.002 | 100 |
| sim-multiclass | rare-6 | 1.494 ± 0.003 | 1.497 ± 0.003 | 1.490 ± 0.003 | 1.506 ± 0.003 | 1.503 ± 0.003 | 100 |
| sim-multiclass | sparse-26 | 2.916 ± 0.004 | 2.895 ± 0.004 |  | 2.896 ± 0.004 | 3.057 ± 0.003 | 100 |

### accuracy

| component | setting | accuracy_seq | accuracy_mnpi | accuracy_mnp | accuracy_logit | accuracy_ranger | reps |
|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.962 ± 0.005 | 0.960 ± 0.004 |  | 0.962 ± 0.005 | 0.978 ± 0.003 | 10 |
| bench-multiclass | r_glass | 0.696 ± 0.025 | 0.752 ± 0.024 | 0.762 ± 0.014 | 0.748 ± 0.026 | 0.790 ± 0.014 | 10 |
| bench-multiclass | r_iris | 0.960 ± 0.018 | 0.953 ± 0.022 | 0.953 ± 0.022 | 0.960 ± 0.018 | 0.960 ± 0.018 | 10 |
| bench-multiclass | r_waveform | 0.855 ± 0.008 | 0.859 ± 0.007 | 0.861 ± 0.006 | 0.861 ± 0.006 | 0.857 ± 0.008 | 10 |
| bench-multiclass | r_wine_red | 0.614 ± 0.010 | 0.614 ± 0.011 | 0.620 ± 0.008 | 0.617 ± 0.010 | 0.698 ± 0.011 | 10 |
| bench-multiclass | vehicle | 0.748 ± 0.009 | 0.767 ± 0.010 | 0.794 ± 0.009 | 0.775 ± 0.009 | 0.758 ± 0.014 | 10 |
| bench-multiclass-letters | c_letterrecognition | 0.732 ± 0.009 | 0.762 ± 0.009 |  | 0.766 ± 0.008 | 0.844 ± 0.006 | 10 |
| sim-multiclass | mnl-3 | 0.557 ± 0.002 | 0.556 ± 0.002 | 0.557 ± 0.002 | 0.552 ± 0.002 | 0.552 ± 0.002 | 100 |
| sim-multiclass | mnl-rare-6 | 0.336 ± 0.002 | 0.337 ± 0.002 | 0.339 ± 0.002 | 0.333 ± 0.002 | 0.331 ± 0.002 | 100 |
| sim-multiclass | mnp-corr-3 | 0.673 ± 0.002 | 0.670 ± 0.002 | 0.671 ± 0.002 | 0.668 ± 0.002 | 0.667 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.558 ± 0.003 | 0.557 ± 0.002 | 0.558 ± 0.002 | 0.553 ± 0.002 | 0.551 ± 0.002 | 100 |
| sim-multiclass | ordinal-4 | 0.476 ± 0.002 | 0.475 ± 0.002 | 0.479 ± 0.002 | 0.472 ± 0.002 | 0.470 ± 0.002 | 100 |
| sim-multiclass | rare-6 | 0.356 ± 0.002 | 0.356 ± 0.002 | 0.359 ± 0.002 | 0.353 ± 0.002 | 0.350 ± 0.002 | 100 |
| sim-multiclass | sparse-26 | 0.107 ± 0.001 | 0.108 ± 0.001 |  | 0.108 ± 0.001 | 0.099 ± 0.001 | 100 |

### mae_p

| component | setting | mae_p_seq | mae_p_mnpi | mae_p_mnp | mae_p_logit | mae_p_ranger | reps |
|---|---|---|---|---|---|---|---|
| sim-multiclass | mnl-3 | 0.079 ± 0.001 | 0.081 ± 0.001 | 0.078 ± 0.001 | 0.086 ± 0.001 | 0.090 ± 0.001 | 100 |
| sim-multiclass | mnl-rare-6 | 0.047 ± 0.000 | 0.048 ± 0.000 | 0.044 ± 0.000 | 0.052 ± 0.000 | 0.049 ± 0.000 | 100 |
| sim-multiclass | mnp-corr-3 | 0.074 ± 0.001 | 0.079 ± 0.001 | 0.075 ± 0.001 | 0.082 ± 0.001 | 0.097 ± 0.001 | 100 |
| sim-multiclass | mnp-indep-3 | 0.079 ± 0.001 | 0.081 ± 0.001 | 0.079 ± 0.001 | 0.086 ± 0.001 | 0.089 ± 0.001 | 100 |
| sim-multiclass | ordinal-4 | 0.072 ± 0.001 | 0.073 ± 0.001 | 0.073 ± 0.001 | 0.076 ± 0.001 | 0.077 ± 0.000 | 100 |
| sim-multiclass | rare-6 | 0.046 ± 0.000 | 0.047 ± 0.000 | 0.044 ± 0.000 | 0.051 ± 0.000 | 0.049 ± 0.000 | 100 |
| sim-multiclass | sparse-26 | 0.025 ± 0.000 | 0.024 ± 0.000 |  | 0.025 ± 0.000 | 0.030 ± 0.000 | 100 |

### cov_ci_p

| component | setting | cov_ci_p_seq | cov_ci_p_mnpi | cov_ci_p_mnp | cov_ci_p_logit | reps |
|---|---|---|---|---|---|---|
| sim-multiclass | mnl-3 | 0.992 ± 0.001 | 0.992 ± 0.001 | 0.992 ± 0.001 | 0.994 ± 0.000 | 100 |
| sim-multiclass | mnl-rare-6 | 0.995 ± 0.001 | 0.994 ± 0.000 | 0.993 ± 0.001 | 0.994 ± 0.000 | 100 |
| sim-multiclass | mnp-corr-3 | 0.958 ± 0.001 | 0.973 ± 0.001 | 0.988 ± 0.001 | 0.950 ± 0.001 | 100 |
| sim-multiclass | mnp-indep-3 | 0.991 ± 0.001 | 0.992 ± 0.000 | 0.991 ± 0.001 | 0.994 ± 0.000 | 100 |
| sim-multiclass | ordinal-4 | 0.988 ± 0.001 | 0.988 ± 0.001 | 0.967 ± 0.001 | 0.989 ± 0.000 | 100 |
| sim-multiclass | rare-6 | 0.994 ± 0.001 | 0.993 ± 0.001 | 0.988 ± 0.001 | 0.994 ± 0.000 | 100 |
| sim-multiclass | sparse-26 | 0.972 ± 0.001 | 0.981 ± 0.000 |  | 0.902 ± 0.001 | 100 |

### width_ci_p

| component | setting | width_ci_p_seq | width_ci_p_mnpi | width_ci_p_mnp | width_ci_p_logit | reps |
|---|---|---|---|---|---|---|
| sim-multiclass | mnl-3 | 0.505 ± 0.001 | 0.521 ± 0.001 | 0.505 ± 0.002 | 0.580 ± 0.001 | 100 |
| sim-multiclass | mnl-rare-6 | 0.364 ± 0.001 | 0.378 ± 0.001 | 0.332 ± 0.001 | 0.409 ± 0.001 | 100 |
| sim-multiclass | mnp-corr-3 | 0.431 ± 0.002 | 0.451 ± 0.001 | 0.468 ± 0.002 | 0.501 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.506 ± 0.001 | 0.520 ± 0.001 | 0.508 ± 0.002 | 0.579 ± 0.001 | 100 |
| sim-multiclass | ordinal-4 | 0.454 ± 0.001 | 0.463 ± 0.001 | 0.403 ± 0.002 | 0.509 ± 0.001 | 100 |
| sim-multiclass | rare-6 | 0.352 ± 0.000 | 0.364 ± 0.001 | 0.328 ± 0.001 | 0.395 ± 0.001 | 100 |
| sim-multiclass | sparse-26 | 0.156 ± 0.000 | 0.163 ± 0.000 |  | 0.159 ± 0.000 | 100 |

### ess_p

| component | setting | ess_p_seq | ess_p_mnpi | ess_p_mnp | ess_p_logit | reps |
|---|---|---|---|---|---|---|
| sim-multiclass | mnl-3 | 269.914 ± 4.320 | 279.502 ± 2.106 | 242.650 ± 3.956 | 303.482 ± 2.746 | 100 |
| sim-multiclass | mnl-rare-6 | 268.897 ± 3.609 | 258.358 ± 2.720 | 74.319 ± 2.398 | 423.417 ± 5.750 | 100 |
| sim-multiclass | mnp-corr-3 | 233.709 ± 3.774 | 239.928 ± 2.335 | 153.998 ± 4.152 | 272.913 ± 3.290 | 100 |
| sim-multiclass | mnp-indep-3 | 280.379 ± 3.904 | 284.862 ± 2.461 | 241.019 ± 4.268 | 305.961 ± 3.135 | 100 |
| sim-multiclass | ordinal-4 | 216.107 ± 3.528 | 206.814 ± 2.466 | 84.002 ± 2.654 | 399.263 ± 4.963 | 100 |
| sim-multiclass | rare-6 | 263.803 ± 4.364 | 254.878 ± 2.278 | 71.299 ± 2.410 | 428.413 ± 5.555 | 100 |
| sim-multiclass | sparse-26 | 105.939 ± 2.924 | 100.657 ± 2.880 |  | 478.516 ± 21.139 | 100 |

### secs

| component | setting | secs_seq | secs_mnpi | secs_mnp | secs_logit | secs_ranger | reps |
|---|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 4.943 ± 0.107 | 9.713 ± 0.414 |  | 19.100 ± 0.592 | 0.242 ± 0.011 | 10 |
| bench-multiclass | r_glass | 0.986 ± 0.013 | 1.826 ± 0.022 | 1.312 ± 0.031 | 2.577 ± 0.023 | 0.030 ± 0.001 | 10 |
| bench-multiclass | r_iris | 0.351 ± 0.023 | 0.557 ± 0.012 | 0.350 ± 0.012 | 0.811 ± 0.020 | 0.011 ± 0.001 | 10 |
| bench-multiclass | r_waveform | 1.145 ± 0.017 | 2.573 ± 0.062 | 1.483 ± 0.043 | 4.420 ± 0.060 | 0.213 ± 0.002 | 10 |
| bench-multiclass | r_wine_red | 2.940 ± 0.023 | 5.828 ± 0.067 | 4.132 ± 0.064 | 10.642 ± 0.066 | 0.234 ± 0.004 | 10 |
| bench-multiclass | vehicle | 1.193 ± 0.020 | 2.306 ± 0.017 | 1.391 ± 0.008 | 3.680 ± 0.024 | 0.097 ± 0.002 | 10 |
| bench-multiclass-letters | c_letterrecognition | 10.369 ± 0.944 | 24.973 ± 1.498 |  | 47.552 ± 3.581 | 0.330 ± 0.032 | 10 |
| sim-multiclass | mnl-3 | 0.424 ± 0.006 | 1.298 ± 0.021 | 0.546 ± 0.008 | 1.477 ± 0.024 | 0.099 ± 0.001 | 100 |
| sim-multiclass | mnl-rare-6 | 1.237 ± 0.020 | 3.772 ± 0.060 | 2.042 ± 0.041 | 4.315 ± 0.072 | 0.156 ± 0.004 | 100 |
| sim-multiclass | mnp-corr-3 | 0.541 ± 0.006 | 1.712 ± 0.017 | 0.713 ± 0.009 | 1.981 ± 0.022 | 0.118 ± 0.002 | 100 |
| sim-multiclass | mnp-indep-3 | 0.517 ± 0.016 | 1.582 ± 0.050 | 0.712 ± 0.025 | 1.841 ± 0.063 | 0.114 ± 0.003 | 100 |
| sim-multiclass | ordinal-4 | 0.833 ± 0.021 | 2.174 ± 0.048 | 1.067 ± 0.027 | 2.459 ± 0.052 | 0.129 ± 0.003 | 100 |
| sim-multiclass | rare-6 | 1.257 ± 0.017 | 3.674 ± 0.067 | 2.053 ± 0.037 | 4.132 ± 0.084 | 0.153 ± 0.002 | 100 |
| sim-multiclass | sparse-26 | 4.731 ± 0.086 | 14.208 ± 0.069 |  | 16.011 ± 0.102 | 0.231 ± 0.005 | 100 |

### cpu

| component | setting | cpu_seq | cpu_mnpi | cpu_mnp | cpu_logit | reps |
|---|---|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 18.095 ± 0.279 | 35.390 ± 1.410 |  | 74.015 ± 2.227 | 10 |
| bench-multiclass | r_glass | 3.142 ± 0.017 | 5.542 ± 0.036 | 4.251 ± 0.020 | 8.955 ± 0.049 | 10 |
| bench-multiclass | r_iris | 1.063 ± 0.024 | 1.713 ± 0.013 | 1.115 ± 0.011 | 2.843 ± 0.027 | 10 |
| bench-multiclass | r_waveform | 4.294 ± 0.048 | 9.582 ± 0.206 | 5.639 ± 0.155 | 17.109 ± 0.230 | 10 |
| bench-multiclass | r_wine_red | 10.760 ± 0.026 | 20.546 ± 0.124 | 15.163 ± 0.097 | 40.767 ± 0.114 | 10 |
| bench-multiclass | vehicle | 4.188 ± 0.024 | 7.354 ± 0.035 | 4.919 ± 0.025 | 13.893 ± 0.079 | 10 |
| bench-multiclass-letters | c_letterrecognition | 38.730 ± 3.555 | 92.743 ± 5.510 |  | 183.791 ± 13.814 | 10 |
| sim-multiclass | mnl-3 | 1.537 ± 0.022 | 4.866 ± 0.078 | 2.025 ± 0.030 | 5.624 ± 0.092 | 100 |
| sim-multiclass | mnl-rare-6 | 4.282 ± 0.063 | 13.906 ± 0.212 | 7.327 ± 0.148 | 16.174 ± 0.264 | 100 |
| sim-multiclass | mnp-corr-3 | 1.975 ± 0.023 | 6.366 ± 0.063 | 2.613 ± 0.031 | 7.489 ± 0.081 | 100 |
| sim-multiclass | mnp-indep-3 | 1.861 ± 0.057 | 5.883 ± 0.184 | 2.610 ± 0.090 | 6.946 ± 0.235 | 100 |
| sim-multiclass | ordinal-4 | 2.953 ± 0.069 | 8.009 ± 0.173 | 3.838 ± 0.094 | 9.203 ± 0.188 | 100 |
| sim-multiclass | rare-6 | 4.349 ± 0.057 | 13.506 ± 0.243 | 7.375 ± 0.131 | 15.504 ± 0.314 | 100 |
| sim-multiclass | sparse-26 | 16.705 ± 0.296 | 52.865 ± 0.236 |  | 60.501 ± 0.366 | 100 |

### The same model: bartMachine and BART::mbart

The only comparison with another package here, of the same model: BART::mbart fits sequential binary probit models, as bartMachine's `sequential` does, and `seq_matched` is that method with mbart's prior (`sparse = FALSE`, uniform split probabilities; k fixed), the same 4 chains of 250 kept draws after 250 burn-in (mbart's run one after another) and the same trees, on the same replicates or folds (the first ones only). `cpu`: CPU seconds of the fit, all threads (mbart runs its chains one after another on one core, so compare these rather than `secs`); `mem`: peak MB of the fit in a fresh R process, first replicate or fold only. bartMachine's defaults (`sparse = TRUE`) are not compared with mbart. BART::mbart2 (K separate one-against-the-rest logit models) is run only if asked for; mpbart is not run.

#### brier

| component | setting | brier_seq_matched | brier_mbart | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.076 ± 0.007 | 0.077 ± 0.007 | 2 |
| bench-multiclass | r_glass | 0.421 ± 0.012 | 0.434 ± 0.009 | 2 |
| bench-multiclass | r_iris | 0.073 ± 0.029 | 0.070 ± 0.029 | 2 |
| bench-multiclass | r_waveform | 0.215 ± 0.007 | 0.215 ± 0.006 | 2 |
| bench-multiclass | r_wine_red | 0.511 ± 0.007 | 0.511 ± 0.008 | 2 |
| bench-multiclass | vehicle | 0.335 ± 0.010 | 0.336 ± 0.007 | 2 |
| bench-multiclass-letters | c_letterrecognition | 0.490 ± 0.005 | 0.492 ± 0.005 | 2 |
| sim-multiclass | mnl-3 | 0.552 ± 0.006 | 0.552 ± 0.006 | 10 |
| sim-multiclass | mnl-rare-6 | 0.762 ± 0.004 | 0.761 ± 0.004 | 10 |
| sim-multiclass | mnp-corr-3 | 0.453 ± 0.004 | 0.453 ± 0.004 | 10 |
| sim-multiclass | mnp-indep-3 | 0.563 ± 0.005 | 0.562 ± 0.005 | 10 |
| sim-multiclass | ordinal-4 | 0.636 ± 0.005 | 0.636 ± 0.005 | 10 |
| sim-multiclass | rare-6 | 0.748 ± 0.004 | 0.748 ± 0.004 | 10 |
| sim-multiclass | sparse-26 | 0.943 ± 0.001 | 0.943 ± 0.001 | 10 |

#### log_loss

| component | setting | log_loss_seq_matched | log_loss_mbart | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.218 ± 0.008 | 0.218 ± 0.008 | 2 |
| bench-multiclass | r_glass | 0.804 ± 0.018 | 0.821 ± 0.009 | 2 |
| bench-multiclass | r_iris | 0.169 ± 0.043 | 0.160 ± 0.043 | 2 |
| bench-multiclass | r_waveform | 0.343 ± 0.007 | 0.343 ± 0.005 | 2 |
| bench-multiclass | r_wine_red | 0.929 ± 0.024 | 0.937 ± 0.029 | 2 |
| bench-multiclass | vehicle | 0.587 ± 0.009 | 0.590 ± 0.005 | 2 |
| bench-multiclass-letters | c_letterrecognition | 1.236 ± 0.040 | 1.240 ± 0.036 | 2 |
| sim-multiclass | mnl-3 | 0.925 ± 0.010 | 0.925 ± 0.010 | 10 |
| sim-multiclass | mnl-rare-6 | 1.561 ± 0.010 | 1.561 ± 0.010 | 10 |
| sim-multiclass | mnp-corr-3 | 0.764 ± 0.006 | 0.762 ± 0.006 | 10 |
| sim-multiclass | mnp-indep-3 | 0.938 ± 0.007 | 0.937 ± 0.006 | 10 |
| sim-multiclass | ordinal-4 | 1.175 ± 0.010 | 1.174 ± 0.010 | 10 |
| sim-multiclass | rare-6 | 1.498 ± 0.010 | 1.498 ± 0.010 | 10 |
| sim-multiclass | sparse-26 | 2.980 ± 0.010 | 2.977 ± 0.011 | 10 |

#### accuracy

| component | setting | accuracy_seq_matched | accuracy_mbart | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.972 ± 0.013 | 0.978 ± 0.008 | 2 |
| bench-multiclass | r_glass | 0.795 ± 0.023 | 0.750 ± 0.023 | 2 |
| bench-multiclass | r_iris | 0.967 ± 0.033 | 0.967 ± 0.033 | 2 |
| bench-multiclass | r_waveform | 0.853 ± 0.023 | 0.853 ± 0.018 | 2 |
| bench-multiclass | r_wine_red | 0.597 ± 0.003 | 0.609 ± 0.016 | 2 |
| bench-multiclass | vehicle | 0.700 ± 0.006 | 0.694 ± 0.000 | 2 |
| bench-multiclass-letters | c_letterrecognition | 0.720 ± 0.025 | 0.712 ± 0.023 | 2 |
| sim-multiclass | mnl-3 | 0.561 ± 0.006 | 0.562 ± 0.006 | 10 |
| sim-multiclass | mnl-rare-6 | 0.340 ± 0.006 | 0.343 ± 0.006 | 10 |
| sim-multiclass | mnp-corr-3 | 0.658 ± 0.005 | 0.660 ± 0.005 | 10 |
| sim-multiclass | mnp-indep-3 | 0.555 ± 0.006 | 0.557 ± 0.007 | 10 |
| sim-multiclass | ordinal-4 | 0.475 ± 0.009 | 0.476 ± 0.007 | 10 |
| sim-multiclass | rare-6 | 0.352 ± 0.004 | 0.353 ± 0.005 | 10 |
| sim-multiclass | sparse-26 | 0.101 ± 0.003 | 0.100 ± 0.004 | 10 |

#### mae_p

| component | setting | mae_p_seq_matched | mae_p_mbart | reps |
|---|---|---|---|---|
| sim-multiclass | mnl-3 | 0.083 ± 0.002 | 0.083 ± 0.002 | 10 |
| sim-multiclass | mnl-rare-6 | 0.047 ± 0.001 | 0.046 ± 0.001 | 10 |
| sim-multiclass | mnp-corr-3 | 0.085 ± 0.002 | 0.084 ± 0.002 | 10 |
| sim-multiclass | mnp-indep-3 | 0.085 ± 0.002 | 0.085 ± 0.002 | 10 |
| sim-multiclass | ordinal-4 | 0.074 ± 0.001 | 0.074 ± 0.001 | 10 |
| sim-multiclass | rare-6 | 0.050 ± 0.001 | 0.050 ± 0.001 | 10 |
| sim-multiclass | sparse-26 | 0.028 ± 0.000 | 0.028 ± 0.000 | 10 |

#### cov_ci_p

| component | setting | cov_ci_p_seq_matched | cov_ci_p_mbart | reps |
|---|---|---|---|---|
| sim-multiclass | mnl-3 | 0.987 ± 0.003 | 0.985 ± 0.003 | 10 |
| sim-multiclass | mnl-rare-6 | 0.996 ± 0.001 | 0.995 ± 0.001 | 10 |
| sim-multiclass | mnp-corr-3 | 0.946 ± 0.003 | 0.939 ± 0.003 | 10 |
| sim-multiclass | mnp-indep-3 | 0.989 ± 0.002 | 0.985 ± 0.002 | 10 |
| sim-multiclass | ordinal-4 | 0.986 ± 0.002 | 0.984 ± 0.002 | 10 |
| sim-multiclass | rare-6 | 0.991 ± 0.002 | 0.988 ± 0.002 | 10 |
| sim-multiclass | sparse-26 | 0.961 ± 0.001 | 0.958 ± 0.001 | 10 |

#### width_ci_p

| component | setting | width_ci_p_seq_matched | width_ci_p_mbart | reps |
|---|---|---|---|---|
| sim-multiclass | mnl-3 | 0.516 ± 0.004 | 0.498 ± 0.004 | 10 |
| sim-multiclass | mnl-rare-6 | 0.367 ± 0.001 | 0.353 ± 0.001 | 10 |
| sim-multiclass | mnp-corr-3 | 0.467 ± 0.003 | 0.451 ± 0.002 | 10 |
| sim-multiclass | mnp-indep-3 | 0.519 ± 0.002 | 0.500 ± 0.002 | 10 |
| sim-multiclass | ordinal-4 | 0.465 ± 0.002 | 0.448 ± 0.002 | 10 |
| sim-multiclass | rare-6 | 0.356 ± 0.002 | 0.342 ± 0.002 | 10 |
| sim-multiclass | sparse-26 | 0.161 ± 0.000 | 0.156 ± 0.000 | 10 |

#### ess_p

| component | setting | ess_p_seq_matched | ess_p_mbart | reps |
|---|---|---|---|---|
| sim-multiclass | mnl-3 | 338.843 ± 9.232 | 876.819 ± 9.609 | 10 |
| sim-multiclass | mnl-rare-6 | 331.533 ± 4.668 | 915.284 ± 10.436 | 10 |
| sim-multiclass | mnp-corr-3 | 303.002 ± 5.673 | 863.491 ± 9.148 | 10 |
| sim-multiclass | mnp-indep-3 | 350.722 ± 5.980 | 882.880 ± 11.063 | 10 |
| sim-multiclass | ordinal-4 | 260.832 ± 8.486 | 876.692 ± 9.720 | 10 |
| sim-multiclass | rare-6 | 329.572 ± 6.780 | 929.817 ± 2.441 | 10 |
| sim-multiclass | sparse-26 | 139.993 ± 12.296 | 801.251 ± 22.258 | 10 |

#### secs

| component | setting | secs_seq_matched | secs_mbart | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 4.708 ± 0.110 | 741.744 ± 1.749 | 2 |
| bench-multiclass | r_glass | 0.917 ± 0.012 | 33.555 ± 0.327 | 2 |
| bench-multiclass | r_iris | 0.290 ± 0.012 | 11.838 ± 0.130 | 2 |
| bench-multiclass | r_waveform | 1.093 ± 0.052 | 137.704 ± 2.892 | 2 |
| bench-multiclass | r_wine_red | 2.921 ± 0.042 | 300.218 ± 0.367 | 2 |
| bench-multiclass | vehicle | 1.138 ± 0.027 | 125.704 ± 0.423 | 2 |
| bench-multiclass-letters | c_letterrecognition | 10.200 ± 2.711 | 1365.800 ± 282.385 | 2 |
| sim-multiclass | mnl-3 | 0.402 ± 0.020 | 49.328 ± 1.458 | 10 |
| sim-multiclass | mnl-rare-6 | 1.150 ± 0.056 | 106.344 ± 3.336 | 10 |
| sim-multiclass | mnp-corr-3 | 0.533 ± 0.024 | 60.707 ± 2.728 | 10 |
| sim-multiclass | mnp-indep-3 | 0.507 ± 0.049 | 54.526 ± 3.151 | 10 |
| sim-multiclass | ordinal-4 | 0.767 ± 0.067 | 91.678 ± 5.739 | 10 |
| sim-multiclass | rare-6 | 1.225 ± 0.049 | 109.812 ± 2.520 | 10 |
| sim-multiclass | sparse-26 | 4.597 ± 0.244 | 485.230 ± 17.157 | 10 |

#### cpu

| component | setting | cpu_seq_matched | cpu_mbart | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 17.563 ± 0.609 | 741.724 ± 1.743 | 2 |
| bench-multiclass | r_glass | 2.867 ± 0.028 | 33.553 ± 0.327 | 2 |
| bench-multiclass | r_iris | 0.957 ± 0.014 | 11.837 ± 0.129 | 2 |
| bench-multiclass | r_waveform | 4.035 ± 0.009 | 137.719 ± 2.892 | 2 |
| bench-multiclass | r_wine_red | 10.598 ± 0.093 | 300.219 ± 0.368 | 2 |
| bench-multiclass | vehicle | 4.019 ± 0.054 | 125.702 ± 0.423 | 2 |
| bench-multiclass-letters | c_letterrecognition | 38.086 ± 10.282 | 1365.716 ± 282.380 | 2 |
| sim-multiclass | mnl-3 | 1.478 ± 0.075 | 49.335 ± 1.457 | 10 |
| sim-multiclass | mnl-rare-6 | 3.996 ± 0.183 | 106.348 ± 3.334 | 10 |
| sim-multiclass | mnp-corr-3 | 1.907 ± 0.079 | 60.715 ± 2.728 | 10 |
| sim-multiclass | mnp-indep-3 | 1.791 ± 0.178 | 54.532 ± 3.152 | 10 |
| sim-multiclass | ordinal-4 | 2.736 ± 0.221 | 91.682 ± 5.739 | 10 |
| sim-multiclass | rare-6 | 4.139 ± 0.163 | 109.816 ± 2.520 | 10 |
| sim-multiclass | sparse-26 | 16.198 ± 0.830 | 485.222 ± 17.162 | 10 |

#### mem

| component | setting | mem_seq_matched | mem_mbart | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 274.059 | 232.000 | 1 |
| bench-multiclass | r_glass | 158.527 | 62.100 | 1 |
| bench-multiclass | r_iris | 71.305 | 58.100 | 1 |
| bench-multiclass | r_waveform | 87.898 | 120.100 | 1 |
| bench-multiclass | r_wine_red | 175.664 | 124.500 | 1 |
| bench-multiclass | vehicle | 108.598 | 87.500 | 1 |
| bench-multiclass-letters | c_letterrecognition | 737.965 | 432.316 | 1 |
| sim-multiclass | mnl-3 | 83.465 | 113.400 | 1 |
| sim-multiclass | mnl-rare-6 | 164.004 | 125.900 | 1 |
| sim-multiclass | mnp-corr-3 | 79.605 | 113.400 | 1 |
| sim-multiclass | mnp-indep-3 | 87.863 | 113.400 | 1 |
| sim-multiclass | ordinal-4 | 108.816 | 127.316 | 1 |
| sim-multiclass | rare-6 | 175.488 | 126.100 | 1 |
| sim-multiclass | sparse-26 | 735.438 | 535.691 | 1 |

| component | setting | order_mad_seq | ref_mad_mnp | reps |
|---|---|---|---|---|
| bench-multiclass | r_digit_rec | 0.026 ± 0.002 |  | 2 |
| bench-multiclass | r_glass | 0.035 ± 0.002 | 0.040 ± 0.006 | 2 |
| bench-multiclass | r_iris | 0.011 ± 0.005 | 0.019 ± 0.001 | 2 |
| bench-multiclass | r_waveform | 0.028 ± 0.001 | 0.025 ± 0.001 | 2 |
| bench-multiclass | r_wine_red | 0.011 ± 0.000 | 0.014 ± 0.001 | 2 |
| bench-multiclass | vehicle | 0.040 ± 0.002 | 0.046 ± 0.002 | 2 |
| bench-multiclass-letters | c_letterrecognition | 0.020 ± 0.001 |  | 2 |
| sim-multiclass | mnl-3 | 0.035 ± 0.001 | 0.026 ± 0.001 | 5 |
| sim-multiclass | mnl-rare-6 | 0.024 ± 0.000 | 0.019 ± 0.001 | 5 |
| sim-multiclass | mnp-corr-3 | 0.047 ± 0.002 | 0.033 ± 0.001 | 5 |
| sim-multiclass | mnp-indep-3 | 0.034 ± 0.001 | 0.030 ± 0.001 | 5 |
| sim-multiclass | ordinal-4 | 0.028 ± 0.001 | 0.026 ± 0.002 | 5 |
| sim-multiclass | rare-6 | 0.024 ± 0.001 | 0.017 ± 0.000 | 5 |
| sim-multiclass | sparse-26 | 0.013 ± 0.000 |  | 5 |

## Gate: prediction-interval coverage in the well-specified simulations

| cell | mean coverage | one-sided p | verdict |
|---|---|---|---|

Gate passed (Bonferroni alpha 0.01).
