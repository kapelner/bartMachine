# Calibration of bart_machine_causal() against the truth and against bartCause

`run_study.R` (run from a copy: `scripts/dev/run_copy.sh $TMPDIR/causal_runs calibration/causal/run_study.R 100`) simulates 100 data
sets for each of three settings, n = 500, five covariates, with a heterogeneous effect tau(x) = 1 + 0.5 x2 + x5:

- `hill`: a nonlinear response surface, treatment probability Phi(-0.2 + 0.6 x1 - 0.4 x2);
- `targeted`: targeted selection as in Hahn, Murray & Carvalho (2020): the treatment probability rises with the prognostic function, where
  regularization-induced confounding appears;
- `binary`: a probit response, effects on the probability scale.

Methods, each at its package defaults: `bartMachine_ps` (`bart_machine_causal()`, 50 trees, propensity score as a covariate, the default),
`bartMachine_nops` (`propensity = FALSE`) and `bartCause` (`bartc()`, 200 trees, BART propensity score as a covariate). Truth: the
conditional average effects of the sample (mean of tau(x_i) over all units, the treated, the controls) and every unit's tau(x_i).

Results: `results_2026-12-18/` (`results.csv` a row per data set and method, `summary.csv`, `run_info.txt` with the commit and library;
the engine implementation of the wrapper, 4 cores). They are of 2026-12-18, before 2.3.0: the default at the commit of the library was
`sparse = FALSE`, as it is again for `bart_machine_causal()` since `small_effects/` (2.3.0 first made it TRUE in all models). Coverage of 95% intervals with Wilson 95% intervals; means with standard errors.

| setting | method | ATE cov | ATT cov | ATC cov | ATE bias | ATE RMSE | ATE width | PEHE | CATE cov | s per fit |
|---|---|---|---|---|---|---|---|---|---|---|
| hill | bartMachine_ps | 0.93 [0.86, 0.97] | 0.93 | 0.94 | -0.039 (0.012) | 0.123 | 0.457 | 0.371 | 0.951 | 0.19 |
| hill | bartMachine_nops | 0.91 [0.83, 0.96] | 0.92 | 0.94 | -0.012 (0.011) | 0.114 | 0.430 | 0.358 | 0.954 | 0.10 |
| hill | bartCause | 0.95 [0.88, 0.98] | 0.93 | 0.95 | -0.041 (0.012) | 0.121 | 0.448 | 0.364 | 0.958 | 3.47 |
| targeted | bartMachine_ps | 0.89 [0.81, 0.94] | 0.95 | 0.91 | +0.028 (0.015) | 0.156 | 0.538 | 0.369 | 0.962 | 0.18 |
| targeted | bartMachine_nops | 0.79 [0.70, 0.86] | 0.84 | 0.80 | +0.126 (0.013) | 0.180 | 0.482 | 0.365 | 0.956 | 0.10 |
| targeted | bartCause | 0.97 [0.91, 0.99] | 0.96 | 0.96 | -0.037 (0.014) | 0.148 | 0.554 | 0.355 | 0.973 | 3.49 |
| binary | bartMachine_ps | 0.93 [0.86, 0.97] | 0.93 | 0.93 | -0.018 (0.005) | 0.051 | 0.175 | 0.095 | 0.958 | 0.21 |
| binary | bartMachine_nops | 0.93 [0.86, 0.97] | 0.92 | 0.94 | -0.005 (0.005) | 0.047 | 0.167 | 0.093 | 0.964 | 0.12 |
| binary | bartCause | 0.93 [0.86, 0.97] | 0.92 | 0.92 | -0.018 (0.005) | 0.049 | 0.174 | 0.094 | 0.935 | 3.82 |

PEHE: the root mean squared error of the individual effects. bartMachine flagged on average 6.2 (hill) and 8.2 (targeted) of 500 units
by the sd rule with the propensity score, 4.6 and 5.5 without, and none in the binary setting; bartCause flags none at its default
(`commonSup.rule = "none"`), which this study keeps.

What it shows:

- The propensity score matters under targeted selection: without it the ATE is biased by +0.126 (0.013) and its interval covers 0.79; with it
  the bias is +0.028 (0.015) and coverage 0.89. That is why `propensity = TRUE` is the default. In the other two settings it costs a little
  (bias -0.039 against -0.012 in `hill`) and doubles the time, still 18 times faster than bartCause.
- With the propensity score, bartMachine and bartCause are about equally accurate (ATE RMSE 0.123 / 0.121, PEHE 0.371 / 0.364 in `hill`;
  0.156 / 0.148 and 0.369 / 0.355 under targeted selection). bartCause's ATE intervals are a little wider under targeted selection (0.554
  against 0.538) and cover more (0.97 against 0.89; the Wilson intervals overlap only at 0.91 to 0.94). bartCause fits 200 trees and 10 chains
  by default; with `num_trees = 200` bartMachine moves the same way (see the calibration-study component `sim-causal`, which fits both at 200
  trees).
- The individual effects' intervals cover 0.95 to 0.96 for all methods.

An earlier run of the same script (`results.csv` not kept; the first implementation of the wrapper, which called `bartMachine()` from R,
same data and seeds) gave identical numbers for `bartMachine_nops` (ATE coverage 0.91 / 0.79 / 0.93 for hill / targeted / binary, biases
-0.0116, +0.1263, -0.0051): the engine's fit of the response model is the same model as `bartMachine()` with the same seed. With the
propensity score the propensity model's seed has changed (now derived from the seed), and its coverage was 0.93 / 0.93 / 0.93 then; the
difference under targeted selection (0.93 against 0.89, 100 data sets each) is within the noise of the two Wilson intervals.
