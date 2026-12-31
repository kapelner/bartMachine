# The prior of the variance forest as an argument, and a study of its default

## NEWS: New options
* `variance_prior_sd` of `bartMachine()`, for `heteroskedastic = TRUE`: how much the standard deviation s(x) of the noise may vary a priori. It is the prior standard deviation of log s^2(x), for any number of variance trees: with a probability of about 95% s(x) is a priori within a factor of `exp(variance_prior_sd)` of the prior estimate of sigma, 4.5 for the default 1.5 (as before) and 2.1 for 0.75. A smaller value predicts the mean better where a small group of rows has responses far from the rest, which the model may otherwise take for noise, and its prediction intervals follow a noise that varies less well. `k_fold_cv()` and `bartMachineCV()` pass it on, `summary()` and the model file name it where it is not the default, and it is in all 13 languages. By default results do not change.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The prior of the variance forest is an argument, `variance_prior_sd`**, in R, C, C++ and the 13 languages (`test-variance-prior-sd.R`; `heteroskedastic_prior` of `bindings/reference/extended`, `k_fold_hetero_prior` and `cv_hetero_prior` of `studies`).
      Seeded fits are bit-identical with the default.
- [x] **Its default stays 1.5** (`calibration/variance_prior_sd/README.md`; 78 problems, 29,640 fits, the rule fixed beforehand). Against it 0.75 and 1 lower the held-out RMSE by 5.3% (1.3) and 3.1% (0.9), mostly where the mean jumps in a few rows, and lower the coverage of
      y in the noisiest third by about 1.3 and 0.6 points. No value passed the rule on the first 28 problems; 0.75 and 1 passed it on the 50 new ones. Cross-validating the value gains less than 1% of density: not built.

## ROADMAP
- For the maintainer to decide, new item under 2.4.0, the engine and the models: whether to test 1 against 1.5 as the default of `variance_prior_sd` once more, on data not used so far and with a bounded score in the rule (`calibration/variance_prior_sd/README.md`, "The rule").
- `calibration/run_study.R` (`bench-ctr23-*`) and `calibration/stationary_prior/fetch_data.R` cannot read OpenML's tasks any more: since December 2026 the API gives the data set and the response as XML in a text. `calibration/variance_prior_sd/fetch.R` reads both forms (`source_of()`).
