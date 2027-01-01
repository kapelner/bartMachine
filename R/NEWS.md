# bartMachine 2.4.0

## Changes that break code

* The R package is now in the folder `R/` of the repository, as the packages for the other languages are in `python/`, `julia/`, ... To install it from GitHub, give `subdir = "R"`:
  `remotes::install_github("kapelner/bartMachine", subdir = "R")`. For 2.3.0 and older versions (`ref = "v2.3.0"`) it is still `subdir = "bartMachine"`. The package keeps its name, and installing it from CRAN or R-universe does not change.

## Changes in results

* **Models with `random_intercepts` give other results than in 2.3.0, also with the same `seed`**: regression, classification and ordinal models, with or without `linear_covariates`, `censored`, `heteroskedastic`, `quantile` or
  `response_transform`. All other models are unchanged, and saved models predict as before. The standard deviation between the groups, tau, has a half-Cauchy prior now, with the scale `sqrt(sig_sq_est)` (1 for classification and ordinal
  responses), in place of an inverse gamma prior of tau^2 that kept tau^2 too large. What to expect: the draws of `tau_sq` in `get_linear_part()` are lower, much lower if the groups differ little, and their 95% interval covers the true value in 92 to 97 of
  100 simulated data sets. Before, it did so in about 78 of 100 with 20 groups whose variance was that of the noise, and never when it was a tenth of that. Predictions hardly change if the groups differ clearly; with many small
  groups that differ little they are more accurate (an RMSE up to 6% lower in simulations; 14% if the groups do not differ at all). There is no option for the old prior.
* With many small groups that differ little, tau^2 mixes slowly: before you use its interval, look at its effective sample size, which `bart_machine_convergence_diagnostics()` now reports, and draw more samples or use `thin` if it is small.

## New functions and options

* `check_calibration()` checks a model's predictions on records it was not fitted to (out of fold, or new data). For binary, multiclass and ordinal models it plots the observed shares against the predicted probabilities; for
  regression, count and hurdle models it shows where the responses fall in their predictive distributions (the probability integral transform) and the coverage of the central intervals of every level, so one plot says
  whether the intervals are too narrow, too wide or skewed. It takes heteroskedastic, nonparametric, logarithmic, censored and random-intercept models too.
* `check_posterior_predictive()` compares simulated responses with the data on the share of zeros, the variance, the skewness, the maximum or a function of your own. A Poisson model of overdispersed counts shows too few zeros and too small a variance.
* `check_survival_predictions()` gives the concordance index, the Brier score over time with censoring weights, and predicted against Kaplan-Meier survival by risk group, for `bart_machine_survival()` and for models with `censored`.
* `check_causal_assumptions()` checks a model of `bart_machine_causal()`: a plot of the overlap of the propensity scores, the balance of the covariates before and after weighting, and how strong an unmeasured confounder would have to be to
  explain the effect away (VanderWeele and Arah 2011), with the observed covariates for comparison.
* `check_systematic_error_regions()` looks for regions of the predictors with systematic held-out errors, with a small tree and a test by random signs that allows for the search. `check_extrapolation()` flags new rows far from the
  training data (the dissimilarity index of Meyer and Pebesma 2021), where the predictions and intervals of trees cannot be trusted.
* `log_predictive_density()` scores a model by the out-of-fold log density of the responses, which compares models that differ in their noise, such as Poisson and negative binomial.
* `bartMachine()` and `build_bart_machine()` have an argument `wait`. With `wait = FALSE` they return at once and the model is built in the background: `bart_machine_progress()` tells how far it is,
  `bart_machine_stop()` ends it early and `bart_machine_wait()` returns the model. A stopped model keeps the draws made after the burn-in, the same number from every chain (chains that had hardly begun can be left out), and with a `seed` it is
  the model that a run with that many draws and chains gives. The default, `wait = TRUE`, changes nothing.
* `wait = FALSE` builds more kinds of models in the background: `bartMachine()` for more than two classes (every `multiclass_method`) and with `soft_splits = TRUE`, `bartMachineCV()`, `bart_machine_causal()` (both methods),
  `bart_machine_bcf()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`. A stop leaves all forests that belong together with the
  same draws, as in a shorter run. A stop before the propensity scores or the cross-validation are done is an error, as there is nothing to use yet. `bartMachineCV(wait = FALSE)` takes every loss, search and `_cvs` argument, `loss_function = "log_density"` and `heteroskedastic_cvs` included. `k_fold_cv()` and `linearity_test()` refuse `wait = FALSE`. The default, `wait = TRUE`,
  changes nothing.
* In the 13 other languages too, models can be built in the background, with R's `wait = FALSE`, `bart_machine_progress()`, `bart_machine_stop()` and `bart_machine_wait()`: `wait` is an option of the functions that
  fit in Python, Julia, Ruby, JavaScript, MATLAB, PHP and Erlang, `nowait` in Stata, and functions with `no_wait` in their names (`bartMachineNoWait()`) do it in Java, C#, Swift, Rust and Go. In JavaScript
  it needs Node: WebAssembly has no threads for it. The C interface has it as `bart_fit_start()` and `bart_build_*()`.
* `bart_machine_progress()` also tells how well the chains of a model that is built with `wait = FALSE` agree so far: the split R-hat and effective sample size of f(x) at 50 training rows (the R-hat that `summary()` of
  the finished model reports) and of sigma^2, of the draws made after the burn-in, the same number from every chain. With `draws = TRUE` it returns sigma^2 and the number of leaves of every iteration so far.
  The new function `bart_machine_watch()` plots them and renews the plot until the build has ended. They only inform: nothing stops by itself, and the draws are the same whether anybody looks or not.
* `summary()` and `print()` of a model of two chains or more show the sampling error of the mean prediction, as a share of the variance of `y`: the variance between the chains' mean predictions divided by the number of
  chains, averaged over 50 training rows (`sampling_error` in the list that `summary()` returns). `bart_machine_progress()` shows it for a model that is being built. It falls as chains or draws are added. It is
  not a sign of convergence, as it does not see what is left of the burn-in.
* `summary()` and `bart_machine_convergence_diagnostics()` calculate R-hat and the effective sample sizes on all cores that `set_bart_machine_num_cores()` allows, with the same results. This takes many seconds for
  models with a hundred thousand draws or more.
* `bartMachineCV()` and `k_fold_cv()` have the loss `loss_function = "log_density"` for regression: minus the mean log predictive density of the held-out responses, on the scale of `y`. Unlike the RMSE, the default, it judges the whole predictive distribution, so it also sees `nu`, `q` and whether the noise varies. With the same folds, seed and settings it is the number of `log_predictive_density()`. In `cv_stats` the column `% diff with lowest` then compares the exponentials of the errors, as these can have any sign. It works with every `search`; `k_fold_cv()` returns `log_density` and `pointwise_log_density` too.
* `heteroskedastic_cvs = c(FALSE, TRUE)` of `bartMachineCV()` compares models of a constant noise variance with heteroskedastic ones, by the log density unless a loss is given. `heteroskedastic = TRUE` in `k_fold_cv()` and `bartMachineCV()`, which was an error, cross-validates these models alone, and `summary()` and the convergence diagnostics of such a model now name `k_fold_cv()`. `nu` and `q` have no effect on them, so only one pair is tried. All of this is in all 13 languages; `cross_validate` of the MCP servers takes `heteroskedastic` and `log_density`. By default nothing is compared, and results do not change.
* `bartMachineCV()` has two new arguments. `sample_k_cvs = c(FALSE, TRUE)` compares models whose `k` is drawn along with the trees (`sample_k = TRUE`) with those of the fixed values in `k_cvs`: one more setting for each combination of the others. `sparse_cvs = c(TRUE, FALSE)` compares models with and without the sparse prior, which doubles the grid. Both work with every `search` and for ordinal models, and are in all 13 languages. By default neither is compared, and results do not change.
* A short new vignette, `vignette("burn-in")`, tells why bartMachine does not end the burn-in by itself: four rules that were studied and failed, and what to do instead.
* `bart_machine_causal()` has the option `sparse_covariates_only`, off by default. With `TRUE` the sparse prior is used for the covariates, but not for the treatment and the propensity score, which have a fixed
  share of the splits, `1 / (number of covariates + 2)` each: with `sparse = TRUE` the treatment is under that prior too, which shrinks small effects. The option is meant for observational studies with a numeric
  response and many covariates of which few are expected to matter. In simulations the RMSE of the average effect was 5 to 7% lower than with the default for 5 and 20 covariates and about 20% lower for 100, and 14% lower on
  two tables of real covariates with 58 and 99 columns, with intervals that covered about as often. In randomized trials with few covariates it gains little, where half of the covariates matter or the response is binary next to
  nothing, and it takes 7 to 10% longer. It is in the packages for all 13 other languages, the C and C++ interfaces and the MCP servers too.
* `variance_prior_sd` of `bartMachine()`, for `heteroskedastic = TRUE`: how much the standard deviation s(x) of the noise may vary a priori. It is the prior standard deviation of log s^2(x), for any number of variance trees: with a probability of about 95% s(x) is a priori within a factor of `exp(variance_prior_sd)` of the prior estimate of sigma, 4.5 for the default 1.5 (as before) and 2.1 for 0.75. A smaller value predicts the mean better where a small group of rows has responses far from the rest, which the model may otherwise take for noise, and its prediction intervals follow a noise that varies less well. `k_fold_cv()` and `bartMachineCV()` pass it on, `summary()` and the model file name it where it is not the default, and it is in all 13 languages. By default results do not change.
* `bart_machine_convergence_diagnostics()` of a model with `random_intercepts` also checks the variance between the groups (`tau_sq`): R-hat, the effective sample sizes and Geweke's z. In the other languages it is quantity 5 of the results, after the number
  of leaves. `max_rhat` and `converged` count it too.

## Corrections

* The sparse prior (`sparse = TRUE`, the default) drew from a slightly wrong posterior when nearly all of the split probability was on predictors that cannot split a node, as with two-valued predictors that were
  used higher up in the tree. There the sampler added the expected number of times that the prior had drawn a predictor in vain, where a random number is right. The effect is too small to see in ordinary fits, but some
  results with a given seed change.
* `bartMachineCV()` for a response with three or more unordered classes cross-validated other models than the one it returned: those of the folds drew `k` along with the trees and had 1,500 draws, the final one kept `k` fixed and had 1,000 (except with
  `multiclass_method = "logit"`). Now all keep `k` fixed unless `sample_k = TRUE` is given, and without `k_cvs` the values 0.5, 1 and 2 are compared, as documented and as in the other languages. **Seeded results of these cross-validations change**, and the default grid has three times as many settings.
* A package compiled without OpenMP, as on macOS without extra steps, works on one core, but `summary()` and `print()` named the number that `set_bart_machine_num_cores()` had set, e.g. "built in 2.1 secs on 12 cores". They say "1 core" now, with the number of chains, `num_cores` of `summary()`'s
  list is 1, and `set_bart_machine_num_cores()` says that there is no OpenMP. The setting still gives the default number of chains, so results do not change.

## The other languages

* Quantile BART (`quantile = p`) is in all 13 language packages, the C and C++ interfaces and the three MCP servers, under R's name in each language's case style, for `bart_machine`, `bart_machine_extended` and `k_fold_cv`,
  with the same numbers, texts and model files as R (kind 37), and the same default `k` of 5 unless the user gives a `k`.
* Nonparametric errors (`nonparametric_errors = TRUE` with `error_prior`, and `get_error_density()`) are in all 13 language packages and in the C and C++ interfaces, with R's numbers and R's model file; the MCP servers
  have them as options of `fit_model` and as the tool `error_density`.
* Counts (`bart_machine_count()`, Poisson and negative binomial, with exposures) and multinomial logistic classification (`multiclass_method = "logit"`) are in the C and C++ interfaces, the packages
  for the 13 other languages (`bart_machine_count` in each language's case style; `CountModel` or `predict_count` for the expected counts, the prediction intervals of new counts and the
  probability of a zero) and the MCP servers (`fit_count`). For the same data, options and seed they give R's numbers bit for bit, and they read and write R's model files.
* The checks of fitted models (`check_calibration()`, `check_posterior_predictive()`, `check_survival_predictions()`, `check_causal_assumptions()`, `check_systematic_error_regions()`, `check_extrapolation()` and
  `log_predictive_density()`) are in all 13 language packages, with R's numbers, printed texts and plots, for every kind of model but those with soft splits. The MCP servers have each as a tool, and there
  `log_predictive_density` can compare two models of the same responses (`compare_with`).
* The help of some of Stata's commands is a part of the page of a related one (`help bartmachine` links them all), as Stata installs at most 100 files of a package.
* Plots by the packages themselves: Python draws the points over the lines, Octave every line of a title or label, and Julia (Plots.jl) the variables that were not selected as open marks.
* Go stops at once when a progress function cancels the context, not only when the engine next looks.
* The vignettes of the 13 other languages have R's section on checking the predictions, and the checks in the sections on classification, causal effects and survival times. Every number that they print is compared with R's.
* All 13 language packages build every kind of model in the background, as R does: models of several classes, `bart_machine_cv`, causal effects and Bayesian causal forests, survival, competing risks,
  recurrent events, hurdle models and counts have `wait = FALSE` in the form of each language. A stopped model has the same draws in all of its forests; one stopped before its propensity
  scores or its cross-validation were complete is an error that says so.
* `bart_machine_progress` of the 13 language packages also has the convergence of the chains and the sampling error of the mean prediction so far, as R's.
* The summaries of the 13 other languages have the line of R's `summary()` on the sampling error of the mean prediction, and their `summary_values` (in each language's case style; in Stata `r()` of `bartmachine_summary`) have the number, `sampling_error`,
  with R's bits. Where there is none (one chain, a censored response, a loaded model, too few draws) the line gives R's reason and the number is missing.
* `bart_machine_watch()` in all 13 language packages: while a model is built in the background it plots sigma^2, or the number of leaves, of every chain by iteration, with the end of the burn-in and the
  convergence so far, until the build has ended. Python, MATLAB, Octave and Stata renew a window of their own graphics; the other languages give every plot to a function of yours. The result has the draws so far
  (not in Stata).

## Other

* `predict()` and the other functions that use a model's trees are faster when they are called one after the other, most of all for few rows: `predict()` of one row takes about half the time. The engine keeps the unpacked trees of
  the last models in memory, at most 64 MB, also after a model is removed from the session. Saved models are as small as before, and results do not change.
* The package's compiled routines can only be called as R objects, not by their names (`R_forceSymbols()`), as `R CMD check` of R-devel asks for.
* `predict()` has the argument `keep_in_memory`, which is `TRUE` up to 10,000 rows and `FALSE` above. What a prediction prepares stays in memory for the next call on the same data, such as
  `calc_credible_intervals()`: `new_data` and its form for the engine, 8 bytes per row and predictor, which was about 400 MB for 1,000,000 rows and 26 predictors, for as long as nothing else was predicted.
  With `FALSE` nothing stays. The functions for intervals and posterior draws follow the same limit, and use what `predict(keep_in_memory = TRUE)` kept. Results are the same.
* The vignette compares bartMachine's Python package with bartz and pymc-bart, in Python (section "Packages in Python"). The monthly calibration study runs the comparison; its report is `calibration/REPORT-python.md`.

# bartMachine 2.3.0

New models (causal effects, survival, counts, multiclass and ordinal responses, quantiles, noise that is not constant or not normal, ...), and saved models a fraction of their former size, in a file that the
packages for the other languages read too. New defaults: `sparse = TRUE`, and `sample_k = TRUE` for binary classification, so **every seeded result changes**
(see "Changes in results"). `check_bart_error_assumptions()` and six data sets of
`benchmark_datasets` are removed (see "Changes that break code").

## Changes that break code

* `check_bart_error_assumptions()` is removed and split by assumption. Call instead `check_assumption_error_normality()` (the QQ-plot, the
  Shapiro-Wilk test and the t-test of mean zero, returned as a data frame) and `check_assumption_homoskedasticity()` (the residual plot and
  three tests of constant variance). No package on CRAN that uses bartMachine called it. `check_assumption_independence()` checks the third
  assumption.
* `summary()` of a `bartMachine` model returns, invisibly, a list of the numbers it prints (`rmse`, `PseudoRsq`, `sigsq_mean`, `rhat`,
  `confusion_matrix`, ...; see `?summary.bartMachine`) instead of the model, so code that goes on with its value as the model must use the
  model itself. `print()` still returns the model. The printed text changes only in its line of R-hat and a last line on held-out errors (see "Other").
* `benchmark_datasets` no longer has `ankara`, `baseball`, `boston`, `compactiv`, `ozone` and `pole`, whose terms conflict with the package's license or are not stated.
  `triazine`, `wine.red` and `wine.white` stay. `Boston` is in the package MASS.

## New functions and options

* `bart_machine_causal()` estimates the effect of a binary treatment (Hill 2011): posterior draws of the ATE, ATT, ATC and every unit's effect, with credible intervals, the estimated propensity score as a covariate (`propensity = TRUE`, the default, or given scores), the overlap rules of Hill and Su (2013), binary responses on the probability scale, and `tidy()` / `augment()` methods for the generics of broom. `method = "bcf"` estimates the effects with the Bayesian causal forest of `bart_machine_bcf()` instead, with the same outputs. The default method has `sparse = FALSE`, unlike `bartMachine()`: the sparse prior shrinks small average effects towards 0 (over 1,200 simulated data sets with an average effect of 0.5, the estimate was too small by 0.060 and its 95% intervals covered 92.4%, against 0.010 and 95.1% without it). Where there is no effect, `sparse = TRUE` is more accurate (RMSE 0.11 against 0.18).
* `bart_machine_survival()` fits survival times in discrete time (Sparapani et al. 2016); `predict()` gives posterior survival curves, median survival times and restricted mean survival times, and `bart_machine_hazard_ratio()` hazard ratios between two sets of covariates at every time.
* `bart_machine_competing_risks()` gives the cumulative incidence of several competing events (Sparapani et al. 2020), and `bart_machine_recurrent()` the intensity and expected number of recurrent events given each subject's history (Sparapani et al. 2020).
* `bart_machine_hurdle()` fits responses with many zeros by two models, for whether y is zero and for the size of the positive y (Linero, Sinha and Lipsitz 2020), with combined posterior predictive draws.
* `bart_machine_count()` fits Poisson and negative binomial regressions of counts with log-linear BART (Murray 2021), with exposures; `predict()` gives the expected counts with credible intervals, exact prediction
  intervals of new counts and the probability of a zero. In R only so far.
* `bart_machine_save()` writes a model to the engine's file, the one that `bart_save()` writes in Python, Julia, Go, Rust and the other languages, and `bart_machine_load()` reads such a file from any of them: a model built in R predicts there and the other way round, with the same bytes for the same model in every language. It takes the models of `bartMachine()` (regression, classification with two or more classes, ordinal responses and the additions to the sampler), Bayesian causal forests and the models of `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`. The kinds of model that only R has so far (quantiles, nonparametric errors, counts and `multiclass_method = "logit"`) are read by R only. The file holds the trees, the draws of sigma^2, the columns of the training data and the labels of the classes, not the training data; `bart_machine_load(y_levels =)` gives the labels for a file without them. Files of the engine's earlier format still load.
* `bart_machine_export()` and `bart_machine_import()` keep their `.rds` format, and take the models with additions to the sampler, multiclass models and Bayesian causal forests too (version 2 of the format, and version 3 for quantile models, which older versions refuse).
* The models built on the fits (`bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()`) take `cov_prior_vec`, `interaction_constraints`, `use_missing_data` and `missing_indicators` as `bartMachine()` does, in every model they fit (the propensity model and both parts of the hurdle model included). The columns these models add (`treatment` and `propensity_score`; `time`; `time`, `num_previous`, `time_since`) get prior weight 1 unless the vector gives them weights too, and interact with every covariate unless a group of `interaction_constraints` names them; with `use_missing_data = TRUE`, the covariates, and the new data of `predict()`, may have missing values. Their summaries use the cores of `set_bart_machine_num_cores()`, with the same results for any number of cores.
* `bartMachineCV()` has a new argument `num_cuts_cvs`, a list of choices for `num_cuts` (the split point grid) to
  cross-validate over, e.g. `num_cuts_cvs = list(NULL, 100)`. `NULL` stands for the nodes' distinct values. The
  default `list(NULL)` leaves results unchanged. Each value adds the work of a whole grid (or search), and when
  `num_cuts` is cross-validated, `cv_stats` gets a last column `num_cuts`. A `num_cuts` given through `...` is used
  by every model, as before; giving it together with `num_cuts_cvs` is an error.
* `bart_machine_aft_survival()` gives posterior survival curves, median survival times and restricted mean survival times of an accelerated failure time model (a fit with `censored` or `y_upper`).
* `check_assumption_homoskedasticity()` tests whether a regression model's noise has constant variance, with three tests that look for different
  kinds of non-constant variance: Koenker's studentized Breusch-Pagan test (the squared residuals on the predictors), the special form
  of White's test (on the fitted values and their squares: variance that grows with the mean) and a BART permutation test (a BART model of
  the squared residuals against permuted ones: variance that depends on the predictors nonlinearly, or on a predictor that is not in the
  mean). Under constant variance they reject at about their level (`calibration/heteroskedasticity/`). A small p-value suggests
  `heteroskedastic = TRUE`.
* `check_assumption_independence()` tests whether a regression model's noise is independent across rows, along the structure the user gives: an
  `order` (time: Ljung-Box and Durbin-Watson), `groups` (rows that share something unmeasured, such as repeated measures of a person or the
  students of a school: a permutation test of the intraclass correlation of the residuals) or `coordinates` (Moran's I on nearest-neighbour
  weights), each also with a BART permutation test of the residuals on that structure. Each structure is a vector with a value per training
  row or names of columns of the training data. If the group tests reject, `random_intercepts` models the dependence.
* `tidy()` and `glance()` (generics, broom) for models of `bartMachine()`: a row per predictor with its share of the splits (or trees)
  and its count, and one row with the model's size, in-sample fit and largest R-hat of f(x).
* `mcp_serve()` starts the package's MCP server (Model Context Protocol), so that AI assistants that don't write R can fit and use
  bartMachine models: `Rscript -e "bartMachine::mcp_serve()"` in the assistant's configuration, e.g.
  `claude mcp add bartmachine -- Rscript -e "bartMachine::mcp_serve()"`. Installing bartMachine and jsonlite (now in Suggests) is the
  whole setup; nothing needs to be cloned or downloaded from the repository.
* `options(bartMachine.verbose = FALSE)` silences the package's messages for the session (quiet mode): the start-up message, building
  (`bartMachine`, `build_bart_machine`, `bartMachineCV`, `bart_machine_bcf`), predicting, `set_bart_machine_num_cores`,
  `cov_importance_test`, `linearity_test` and variable selection. It is the default of their `verbose` argument, which still wins when
  given; printed output that is asked for (`print`, `summary`, the diagnostics, plots) is unchanged. Results do not depend on it.
* `response_transform = "log"` in `bartMachine()` models `log(y)` for a positive response and predicts on the scale of `y`: `predict()` gives the
  posterior mean of `E(y | x) = exp(f(x) + sigma^2 / 2)`, and the credible and prediction intervals, `bart_machine_get_posterior()` and the errors of
  `k_fold_cv()` are on the scale of `y` too. The checks of the assumptions, tests, variable importance and partial dependence are about `log(y)`. It
  works with `heteroskedastic = TRUE`, `linear_covariates` and `random_intercepts`, not with censoring. Off by default.
* `set_bart_machine_gpu("auto")` (or `"nvidia"`, `"amd"`, `"intel"`, `"apple"`, `"off"`) computes posterior means, posterior draws and credible intervals on a GPU, and on one with double precision also
  prediction intervals, the probabilities and partial dependence of multiclass probit models, causal effects and projection weights. Off by default. It needs a library that is built separately with
  AdaptiveCpp (`gpu/README.md` in the repository), whose path is the environment variable `BARTMACHINE_GPU_LIBRARY`. `bart_machine_gpu_status()` says what the last prediction used, and why, and
  `bart_machine_gpu_devices()` lists the GPUs. The CPU does the work whenever the library or a GPU is missing, for small data, or if the GPU fails; models are always fitted on the CPU. Tested on GPUs by
  NVIDIA (Linux and Windows), Intel (Linux) and Apple (a virtual Mac); it has never been run on one by AMD.

## Smaller models

* A model keeps its trees in the engine's compact format, and no longer keeps the leaves' average responses. A tree with the same splits as in the sample before, as most trees have, is kept as its leaf values only, and the positions of a split's daughters, which follow from the order of the nodes, are not kept. Every number of the trees is kept exactly, so predictions are bit for bit those of before. For the default model of 1,000 rows and 10 predictors (50 trees, 1,000 draws), `serialize()` gives 1.61 MB instead of 5.36 MB with 2.2.0, `saveRDS()` 1.34 MB instead of 2.60 MB, and `bart_machine_save()` writes 1.29 MB (`bart_machine_export()`: 1.47 MB, as before). In return, every call that predicts unpacks the trees first, which takes the same time for any number of rows: for 50 trees and 1,000 draws on one core about 2 to 4 ms more than 2.2.0 for `predict()` and for `calc_credible_intervals()`, and more in proportion to trees and draws. So predict many rows in one call, not one at a time.
* `extract_raw_node_data()` gives `y_avg = NA`, and so the leaves' `posterior_mean`, which is computed from it (`posterior_var` needs only the leaf's count and is still given): the leaves' averages of the response are no longer kept (1.08 MB of the 5.36 MB above; the compact trees account for the rest of the saving). Models saved by bartMachine 2.0 to 2.2 keep theirs, load and predict as before; code that read the trees from `fit$forest` directly gets them from `bartMachine:::forest_arrays()` now.
* `bartMachine(keep_leaf_y_avg = TRUE)` keeps the average response of every leaf, as models did up to 2.2.0, so that `extract_raw_node_data()` gives `y_avg` and `posterior_mean` again. It is off by default, which keeps models about half the size; the draws are the same either way. It works in every function that fits forests (`bartMachineCV()`, the models built on the fits, `bart_machine_bcf()`, multiclass and models with additions to the sampler). `bart_machine_export()` keeps the averages and `bart_machine_import()` restores them; `bart_machine_save()` does not write them, so its file has the same bytes in every language.

## Additions to the sampler and second forests

* `build_bart_machine()` has `linear_covariates` and `random_intercepts`: a linear part with a normal prior and random intercepts per group,
  sampled with the trees by conjugate Gibbs steps, for regression and classification; `get_linear_part()` returns their draws, and every
  prediction function includes them.
* Censored responses: `censored` (right censoring, e.g. an accelerated failure time model of log times) and `y_upper` (interval
  censoring); the sampler imputes the censored responses in every iteration.
* Ordinal responses: an ordered factor with three or more levels gives a cumulative probit model; `predict()` returns class
  probabilities and `get_cutpoints()` the cutpoints. `ordinal_link = "cloglog"` gives the cumulative complementary log-log model instead (Alam & Linero 2025), sampled exactly with
  latent exponential times and gamma leaves; its class-probability intervals are calibrated on cloglog data, where those of the default
  probit link under-cover in the highest level.
* `heteroskedastic = TRUE`: heteroskedastic BART (Pratola et al. 2020) with a variance forest of `num_variance_trees` trees; prediction
  intervals use the noise variance of each row, and `bart_machine_get_sd_posterior()` returns the posterior of s(x).
* `bart_machine_bcf()` fits Bayesian causal forests (Hahn, Murray & Carvalho 2020) with a second, more strongly shrunk forest for the
  treatment effect; `bcf_effects()` returns the effects at new data.
* Ordinal models work with most other functions, also with `linear_covariates` and `random_intercepts` (which go with the probit link). `k_fold_cv()` gives their out-of-fold class probabilities and errors, and
  `bartMachineCV()` tunes them on a grid or by its searches (`search = "random"`, `"halving"`, `"bayesopt"`), by the new `loss_function = "RPS"`, the ranked probability score, which is their
  default; `"Brier"`, `"Log"` and `"misclassification"` can be chosen. `investigate_var_importance()`, `interaction_investigator()`, `var_selection_by_permute()` and `var_selection_by_permute_cv()` work as for
  binary classification, among the predictors of the trees. `cov_importance_test()` compares in-sample ranked probability scores, also for a linear covariate or the groups, and `pd_plot()` shows the partial dependence
  of every level's probability and returns that of the latent mean.
* `quantile = p` in `bartMachine()` models the `p` quantile of the response given the predictors instead of its mean, e.g. `quantile = 0.5` for the median (quantile BART: asymmetric Laplace errors, sampled as a scale
  mixture of normals). `predict()` returns the quantile and `calc_credible_intervals()` intervals for it; two models, e.g. of 0.05 and 0.95, give an interval for a new response that needs no normal
  errors. The in-sample statistics, `bart_predict_for_test_data()` and `k_fold_cv()` give the check loss, Koenker and Machado's pseudo-R^1 and the share of responses below their predictions. It
  works with `linear_covariates`, `random_intercepts`, missing data and the options of the trees; what needs the mean or normal errors (`censored`, `heteroskedastic`, `nonparametric_errors`,
  `response_transform`, `calc_prediction_intervals()`, ...) stops with a message. `k` is 5 by default when `quantile` is given (2 for every other model, as before), since `k = 2` fits noise where
  there are few responses, as near an extreme quantile. The credible intervals are not automatically calibrated, and separately fitted quantiles can cross; see "Quantile regression" in
  `?bartMachine`. Off by default, and in R only so far.
* `nonparametric_errors = TRUE` in `bartMachine()`: the errors of a regression are a Dirichlet-process mixture of normals instead of normal (DPMBART, George et al. 2019), so they may be skewed, have several modes or heavy
  tails. Predictions are E(y | x), prediction intervals the quantiles of the mixture, and `get_error_density()` gives the estimated density of the errors with its credible intervals and the number of
  clusters in every draw. `error_prior` changes the prior, whose defaults are the paper's. It can be combined with `linear_covariates`; other additions to the sampler are refused. See
  "Nonparametric errors" in `?bartMachine`. Off by default, and in R only so far.
* `soft_splits = TRUE` is experimental, a prototype for regression in R only: every split sends each record partly to the left and partly to the right (Linero and Yang 2018), so the fitted function is
  smooth. Only the prediction functions, `get_sigsqs()`, `print()` and `summary()` work with such a model; everything else stops with an error. The default is `FALSE`, which changes no result.

## Multiclass classification

* An unordered factor response with more than two levels gives a multiclass model, chosen by the new argument `multiclass_method`
  of `bartMachine()` / `build_bart_machine()`: `"probit_independent"` (the default; multinomial probit with one forest per class and
  independent utilities), `"sequential"` (K - 1 binary probit models of P(class k | not an earlier class), in the order `class_order`),
  `"probit"` (multinomial probit with K - 1 correlated utilities relative to `reference_class` and their covariance) or `"logit"` (multinomial
  logistic classification with log-linear BART, Murray 2021: one forest per class and no reference class; in R only so far). See `?bartMachine_multiclass` and the vignette's section "More than Two Classes".
* `predict()` returns an n x K matrix of class probabilities (`type = "class"` the most probable class), `bart_machine_get_posterior()`
  also an n x num_samples x K array of draws, `calc_credible_intervals()` an n x 2 x K array; `bart_predict_for_test_data()` adds the
  multiclass Brier score and log loss; `summary()` and `investigate_var_importance()` (per forest) work.
* Multiclass models are saved by `bart_machine_save()` (with the class labels, the method, the class order
  or reference class) and by `bart_machine_export()` (version 2 of the export format with the component `multiclass`).
* `bartMachineCV()` tunes multiclass models: a grid of `num_trees_cvs`, `k_cvs` and `alpha_cvs`, scored by the out-of-fold class
  probabilities (`loss_function`: the multiclass Brier score, the log loss or the misclassification error). `cov_importance_test()`
  tests covariates of multiclass models (the in-sample multiclass Brier score against models fit with them permuted), `pd_plot()` shows the
  partial dependence of every class probability (one panel per class), and `bart_machine_convergence_diagnostics()` reports R-hat and ESS of
  every forest's number of leaves and of every class probability.

## Changes in results

* `sparse = TRUE` (Linero's sparse Dirichlet prior on the split probabilities) is the default, and for binary classification so is `sample_k = TRUE`:
  `sample_k = NULL`, the new default, means TRUE for binary classification and FALSE for regression and for multiclass and ordinal models (where it
  was not studied). In the calibration study the RMSE of f was 0.81 (0.72-0.91) of the old defaults' on simulated regression problems and 0.93
  (0.86-1.01) on real ones, and the Brier score 0.98 on simulated and 0.81 (0.72-0.92) on real classification problems, with prediction intervals
  as well calibrated. **Every seeded result changes**. `sparse = FALSE, sample_k = FALSE` gives the models of 2.2.0. For classification, `bartMachineCV()` therefore no
  longer cross-validates `k` unless `k_cvs` is given.
* Why sigma^2 falls with a longer burn-in (`calibration/sigma_drift/`): it is the posterior, not a fault of the sampler (a new exact check of
  sigma^2 with several trees passes), and on Friedman data a longer burn-in predicted worse. The vignette's section on chains explains it; the
  default burn-in stays at 250. `summary()` and `bart_machine_convergence_diagnostics()` no longer point to a longer burn-in (see "Other").
* With `sample_k` (the default for binary classification), the prior of the leaf variance now has the mean that `k` sets, instead of stochtree's
  smaller one. Credible intervals of P(y = 1 | x) with few useful among many predictors cover 0.98 instead of 0.86 (calibration study, p = 300,
  n = 250, `sparse = TRUE`), with the same Brier score elsewhere (0.998 of before on simulated, 0.993 on real data).
* Binary classification with `sample_k = TRUE` (the default there): `k` now also moves together with all leaf values, and so does the level of the
  fits, with the latent responses integrated out. The posterior is the same, but its draws are less autocorrelated: 4 to 12 times as many effective draws of
  `k`, and with about 7% positives 1.6 to 2.4 times as many of f(x).
* `num_samples = NULL`, the new default of `bartMachine()` and `build_bart_machine()`, means 1,500 draws for binary classification with a sampled `k`
  and 1,000, as before, for every other model. With 1,500 draws f(x) has about as many effective draws as 2.2.0's 1,000 with a fixed `k` had; a
  longer burn-in did not have that effect. These models take about a quarter more time and half more memory; `num_samples = 1000` gives the
  former number. The models built on several fits (causal effects, survival, competing risks, recurrent events, hurdle) keep 1,000 draws.
* Means and sums that the R layer took with R's `mean()`, `colMeans()`, `rowMeans()` and `colSums()` (which add in long double, whose width
  differs between platforms) are now plain double sums in a fixed order in the engine: the averages of `investigate_var_importance()`,
  `pd_plot()`, `rmse_by_num_trees()`, the sigma^2 estimate of `summary()`, the tree-depth and node plots, the sigma^2 histogram, the choice
  of `var_selection_by_permute_cv()` and the normalisation of `mh_prob_steps`. Results can differ from 2.2.0 in the last bits only (at most
  1e-12 relative); seeded fits are unchanged.
* Correction (Windows): the package no longer crashes at its first model fitted with more than one thread. The engine's AVX2 versions of its
  inner loops were compiled with Rtools' GCC, which cannot keep the stack 32-byte aligned on 64-bit Windows (GCC bug 54412); on Windows they
  are now left out, and the other versions give the same results.
* Correction (Windows): regression models fitted on Windows now give the same results, bit for bit, as on every other platform. Without the
  processor's fused multiply-add, the engine's sums of squares used the C library's fma, which MinGW-w64 (R's Rtools) does not round
  correctly, so the sigma^2 draws, and with them every seeded result, differed in the last bits. The engine now rounds it exactly itself there.
* Correction: with `use_missing_data = TRUE`, a missing value of a factor in the new data is missing in the dummy of every level, as in
  the training data. Before, the factor kept only the levels of the rows being predicted, so the value was missing in the dummies of those
  levels and 0 in the others, and a row's prediction depended on which other rows were predicted with it (alone, its value counted as
  "none of the levels"). Predictions of such rows change; all other predictions are unchanged.
* `bart_machine_convergence_diagnostics()` takes the draws of f(x) of a classification model to the probit scale with the engine's normal
  quantile, as every other language does, instead of R's `qnorm()`: the numbers can differ in the last bits, and the tail R-hat of rows
  whose draws tie by a little more.
* With more than 5000 residuals, `summary()` and `check_assumption_error_normality()` give `shapiro.test()` 5000 evenly spaced residuals
  instead of 5000 drawn at random (as `check_bart_error_assumptions()` did). Printing a model no longer moves the random number stream (`.Random.seed`), the p-value is the same every time,
  and the bindings of the other languages print the same one. Only this printed p-value changes; fits and predictions do not.

## Corrections

* `linearity_test()` draws its null differently, which changes its p-values for a fixed seed. BART of the OLS residuals is now compared
  with BART of sign-flipped residuals: draw b is `(I - H) diag(s_b) r / sqrt(1 - h)`, with random signs `s_b`, the leverages `h` and the hat
  matrix `H` of the linear model. Before, the residuals were permuted. Each part fixes a flaw of the permutation null:
  * Under heteroskedastic noise, linear data were rejected too often: 10.5% at the 5% level for n = 500 in the calibration study. The signs
    keep each residual's size on its own record, which makes this a wild bootstrap (Wu 1986; Liu 1988; Mammen 1993) and a sign-flip test
    (Hemerik, Goeman & Finos 2020).
  * The test was conservative: at n = 100 it rejected 0% to 1.5% of linear data sets at the 5% level, and lost power. Permuted residuals were
    no longer orthogonal to the design, so BART could fit their linear trend. Taking residuals on the design again (Freedman & Lane 1983)
    and dividing by `sqrt(1 - h_i)` (Davidson & Flachaire 2008) remove both effects.

  In simulations with 100 data sets and 19 null draws, linear data were rejected in 5% (n = 100) and 3% (n = 500) of data sets. With noise
  whose sd rises threefold along a predictor, 7% and 8% were rejected. Power against the Friedman function at n = 100 doubled, from 20% to
  41%. With `lin_mod`, the projection uses `lin_mod`'s model matrix at `X`.
* `var_selection_by_permute()` and `var_selection_by_permute_cv()` build their models (on the data and on permuted responses) with
  uniform split probabilities, whatever the prior of the model they are given. With `sparse = TRUE`, the default since 2.3.0, they
  found almost nothing: on Friedman's function with 500 rows, the local rule found 1 or 2 of the 5 useful predictors and the global
  rules none, because the sparse prior piles the splits of every model, permuted ones included, onto a few predictors and so raises the
  null cutoffs. Results change only for models fit with `sparse = TRUE`.

## Speed

* Binary classification fits and `get_projection_weights()` are faster: `exp`, `log` and the normal distribution functions are vectorized, with the same results bit for bit.
* Fits with `sparse = TRUE` on many predictors and few rows are faster, with the same results bit for bit: 400 rows and 1,000 predictors take about a third less time than with 2.2.0 and the same setting, on one core.
* With the old settings, fits take about as long as with 2.2.0. The new defaults do more work and so take longer, most of all with many predictors (`sparse = TRUE`) and for binary classification (also `sample_k = TRUE` and 1,500 draws);
  `sparse = FALSE, sample_k = FALSE, num_samples = 1000` gives the former times.

## Other

* The R-hat that `summary()` and `print()` show is the largest split R-hat of f(x) at 50 evenly spaced training rows, those that `bart_machine_convergence_diagnostics()` checks by
  default. It was that of sigma^2 or, for classification, of the number of leaves. sigma^2 drifts for 10,000 and more iterations, and the chains then reach a posterior that can predict
  better or worse, so its R-hat is large and does not say what to do. It is `NA`, and the printed line says why, for a model loaded from a file and with fewer than 4 draws per chain.
  `plot_convergence_diagnostics()` still shows the R-hat of sigma^2.
* Where R-hat is above 1.01, which is common for BART, `summary()` and `bart_machine_convergence_diagnostics()` no longer say only that the chains disagree or advise a longer
  burn-in, but point to the error on held-out data, by which to compare settings.
* `summary(model, new_data = , new_y = )` and `print()` with these arguments give the errors at test data: the RMSE and the coverage of the 95% prediction intervals for regression, the
  misclassification error and the Brier score for classification, multiclass and ordinal models. The list that `summary()` returns has them too. Without test data one line says how to get them. Quantile models
  and models with a censored response have no such errors here; for the former `bart_predict_for_test_data()` gives the check loss.
* Clearer error messages: about thirty messages of building, cross-validation, prediction and plots now name the argument to change and
  say how (`y has 39 values but X has 40 rows`, `new_y has levels the model was not trained on: z`, `Give both new_data and new_y`, ...).
* The help of `check_assumption_homoskedasticity()` and `check_assumption_error_normality()` says what to try when a check fails
  (`heteroskedastic = TRUE`; a model of `log(y)` for a positive, right-skewed response), how to compare the models on the scale of `y`,
  and how to get the conditional mean of `y` from a model of `log(y)`.
* The help pages of `automobile` and `benchmark_datasets` give the source, the terms (CC BY 4.0) and the changes of every data set.
* The packages for the other 13 languages are in the repository and are not released with 2.3.0: their first releases are planned with 2.4.0. They (Python, JavaScript, MATLAB, Julia, Java, Ruby, C#, Rust, Go, PHP, Stata, Erlang and Swift) offer what R's bartMachine offers, with R's numbers for the same seed: also the models built on the fits, multiclass and ordinal
  models, Bayesian causal forests, linear parts, random intercepts, censored responses, heteroskedastic noise, `bartMachineCV()` with its searches, variable selection, the checks of the assumptions
  about the noise, `tidy()`, `glance()`, R's messages and the trees drawn to PNG files (not in a browser). Only R has quantile models, nonparametric errors, count models, `multiclass_method = "logit"` and soft splits.
  Their functions have R's names, in each language's case style (`calc_credible_intervals`, `calcCredibleIntervals`, `CalcCredibleIntervals`), the same in all 13.
  `bindings/LANGUAGES.md` has the table, and what only R has, with the reason. The Julia package also has model types for MLJ, `BartRegressor` and `BartClassifier`.
* `bindings/LANGUAGES.md` says how to install bartMachine in each of its 14 languages, what each can do compared with R, and what each
  calls R's functions and arguments. `llms.txt` lists the 13 packages, every language's README has a section for coding agents, and the
  Agent Skill has tested recipes in all 14 languages.
* The packages for the other languages carry the full text of every license of the code in them: bartMachine's own, those of Eigen, Boost and the plotting font, and
  those of the runtime libraries in the compiled files. Their license fields name all of these. In Stata: `help bartmachine_licenses`.
* The MCP server (`mcp_serve()`) fits, tunes, summarizes, tests, saves and loads the models of 2.3.0 but for those that only R has (quantiles, nonparametric errors, counts, `multiclass_method = "logit"` and soft
  splits), also models of `log(y)`, and returns plots as images with `plot: true`. It writes the engine's model file by default, which every language of bartMachine reads and which cannot run code; RDS files are written with
  `format: "rds"` and read only with `allow_rds: true`. The server also comes in Python and JavaScript (`mcp/python`, `mcp/javascript`), for machines
  without R, and as extensions for Claude Desktop. These two have the same tools, give the same numbers and read each other's and R's model files; only R's
  server reads RDS files. Ordinal models are tuned, cross-validated and tested, their predictors ranked and selected, and their partial dependence shown.
* bartMachine for Stata (`stata/`) has the engine in a plugin, which `net install` chooses for the computer. It needs Stata 14.1 or later and nothing else.
* The MATLAB toolbox comes in two files: `bartmachine-X.Y.Z-full.mltbx`, with the compiled MEX files for Windows, Linux and macOS inside, so that nothing
  needs compiling, and `bartmachine-X.Y.Z-sources-only.mltbx`, which is compiled with `make`. It takes tables
  and categoricals in releases such as R2023b too, and on Linux `make` links GCC's C++ runtime statically, so that those releases load the MEX file.

# bartMachine 2.2.0

In development. Fits take half to four fifths of the time of 2.1.0 and need less memory. New options, all off by default, learn which predictors matter, sample `k`, start the chains from good trees, split factors into
sets of levels and search for hyperparameters. One selection rule is corrected.

## New options

* `bartMachine(sparse = TRUE)` learns which predictors matter, with Linero's (2018) sparse Dirichlet prior: with 5 useful predictors of 200 or 500 the RMSE was 33% and 39% lower, and no higher where all matter.
* `bartMachine(factor_orders = 30)` lets splits separate random subsets of a factor's levels instead of one level from the others. With 200 levels the RMSE was about 40% lower, with few levels about the same.
* `bartMachineCV()` has three searches next to the grid: `search = "random"`, `"halving"` (successive halving) and `"bayesopt"` (Bayesian optimization). The values
  given for the hyperparameters are then the ends of ranges, `search_budget` is the work in settings, and `cv_trials` in the result has every trial. Within the default
  ranges they choose no better than the grid; they help when `alpha_cvs` or wider ranges are searched too (see the help page).
* `bartMachine(sample_k = TRUE)` draws `k` in every iteration instead of fixing it. On real classification data this lowered the Brier score by 11% (50 trees) and 17% (200 trees), about as
  much as `bartMachineCV()` does, in 2% to 9% of its time; for regression it makes little difference.
* `bartMachine(num_warm_start = 5)` draws the trees of the first 5 burn-in iterations from the root down (He and Hahn 2023), which helps where the default burn-in is too short, as with very many predictors.
* `bartMachineCV()`: `cv_chain_share` shortens the chains of the models that only compare settings.
* `cov_importance_test()` and `linearity_test()`: with `stop_alpha`, the test ends as soon as it cannot reject at that level any more (Besag and Clifford 1991).

## Corrections

* The Global SE procedure of `var_selection_by_permute()` and `var_selection_by_permute_cv()` is an exact permutation test now. Before, it could select useless variables
  far more often than `alpha` says (with 100 of them and 100 permutations in about 12% of the cases at `alpha = 0.05`, with 19 permutations in most), and found hardly any useful variable when others
  were almost never split on. Its selections change.

## Speed

* `bartMachineCV()` fits the pairs of `nu` and `q` in `nu_q_cvs` together where it can, by reweighting the draws of one of them: the default grid for regression takes about
  half the time. `share_models = FALSE` builds models for every setting as before.
* Fits need about a third less memory, and `cov_importance_test()` far less (30,000 x 200 on 6 cores: 0.1 GB instead of 1.1 GB above the data, and 1 s instead of 31 s).
* Fits take 0.58 to 0.79 of the time of 2.1.0 on one thread, data with ties (integers, rounded values, factors) 0.47, and 0.12 with 1,000 such predictors. Folds and permuted data no longer need their predictors sorted again.
* With many records and predictors, the error variance is estimated about 4 times as fast with 6 cores, and the predictors are sorted once instead of twice.
* `predict()` for regression is 3 to 5 times as fast. Predictions and fits of classification models take 10% to 30% less time.
* `get_projection_weights()` is 8 to 24 times, `bart_machine_convergence_diagnostics()` 4 times as fast.
* `pd_plot()` is about 6 times as fast for thousands of rows.
* Tests with permuted responses or covariates estimate the error variance without a new regression for each.

## Changes in results

* With a fixed seed, fits differ from 2.1.0 in the last digits, and for classification, with interaction constraints, and for data in which some values of every predictor are tied (such as the dummies of factors) they are other
  draws from the same posterior. In return they no longer depend on the mathematical library of the platform or on the processor.
* `calc_prediction_intervals()` computes the exact quantiles of the posterior predictive distribution by default, instead of those of 1000 simulated responses per row, whose ends were off by about 2% of the width. With
  `num_draws_per_row = 1000` it simulates as before.
* The out-of-fold errors of `bartMachineCV()` for regression change slightly where pairs of `nu` and `q` share their models.

# bartMachine 2.1.0

Everything that is computed is now computed in the C++ engine. The R functions check their arguments, make a call and shape the
result. The model is the same; several arguments have shorter names. Several errors in what is done with models came to light on the way, all
of them also in earlier versions.

## Renamed arguments

Arguments that mean the same now have the same name everywhere. **The old names still work, with a warning once per session, until version
4.0.0, where they become errors.** The components of a model object keep their names (e.g. `bart_machine$num_iterations_after_burn_in`).

| Function | Old name | New name |
|---|---|---|
| `bartMachine()`, `bartMachineCV()` | `num_iterations_after_burn_in` | `num_samples` |
| | `use_missing_data_dummies_as_covars` | `missing_indicators` |
| | `impute_missingness_with_x_j_bar_for_lm` | `impute_for_lm` |
| `bartMachineCV()` | `num_tree_cvs` | `num_trees_cvs` |
| `bart_predict_for_test_data()`, `plot_y_vs_yhat()` | `Xtest`, `ytest` | `new_data`, `new_y` |
| `calc_credible_intervals()` | `ci_conf` | `conf_level` |
| `calc_prediction_intervals()` | `pi_conf`, `num_samples_per_data_point` | `conf_level`, `num_draws_per_row` |
| `plot_y_vs_yhat()` | `interval_confidence_level` | `conf_level` |
| `get_sigsqs()` | `plot_CI` | `conf_level` |
| `pd_plot()` | `lower_ci = 0.025, upper_ci = 0.975` | `conf_level = 0.95` |
| `investigate_var_importance()`, `interaction_investigator()` | `num_replicates_for_avg`, `num_trees_bottleneck` | `num_replicates`, `num_trees` |
| `var_selection_by_permute()`, `var_selection_by_permute_cv()` | `num_reps_for_avg`, `num_permute_samples`, `num_trees_for_permute` | `num_replicates`, `num_permutations`, `num_trees` |
| `var_selection_by_permute_cv()` | `num_trees_pred_cv` | `num_trees_final` |
| `cov_importance_test()`, `linearity_test()` | `num_permutation_samples` | `num_permutations` |
| `rmse_by_num_trees()` | `tree_list`, `holdout_pctg` | `num_trees`, `holdout_share` |

* In `k_fold_cv()`, `bartMachineCV()`, `linearity_test()` and `rmse_by_num_trees()`, the names of all arguments after the data or the model must be
  written: `k_fold_cv(X, y, 10)` is an error that asks for `k_folds = 10`. In return, `k` is always the prior's `k`.
* An argument that does not exist is an error in these functions too, instead of being ignored or passed on.
* The internal argument `covariates_to_permute` of `bartMachine()` is gone.

## Corrections

* **`cov_importance_test()` without `covariates` (the omnibus test) and `linearity_test()` rejected always for regression**,
  since 1.4.2: the models of a permuted response were compared with the original response instead of the permuted one. Results
  of these two tests from versions 1.4.2 to 2.0.0 should be recomputed. Tests of given covariates were not affected by this.
* `interaction_constraints` were applied to the wrong predictors if the data have factors: the number or name of a column of `X`
  was used as the position in the matrix in which factors are expanded to dummies and come last. A factor in a constraint now
  stands for all its dummies.
* `interaction_investigator()` halved the counts of interactions between two different predictors, relative to those of a predictor
  with itself, and gave them standard errors that were far too large.
* With `missing_indicators = TRUE` (before: `use_missing_data_dummies_as_covars`) and factors, the default `cov_prior_vec` gave the weights of the factors' dummies to
  other columns.
* The models on permuted data of `cov_importance_test()` have the same number of chains and draws as the model that they are compared with.
  With few draws the test was biased if the model had several chains.
* `cov_importance_test()` of several covariates permutes their rows together, as a unit, as the article (Kapelner and Bleich 2016) says. Until now each
  covariate was permuted by itself, which also broke the relations between the tested covariates. The p-values of such tests change; those of one
  covariate and of the omnibus test do not change by this.
* The covariate tests of classification models count permuted models that do equally well. Misclassification errors are often equal, and leaving
  ties out made a useless predictor next to a useful one significant at 5% in about 14% of the cases.
* A model built in a forked process (`parallel::mclapply()`) after one was built on several cores no longer waits for ever (2.0.0 only).
* `pd_plot()` with a column number, or the name of a dummy, changed another column if the data have factors.
* The fold models of `k_fold_cv()` and `bartMachineCV()` give factors the same prior weight as the final model does.
* The p-values of `cov_importance_test()` and `linearity_test()` are `(b + 1) / (num_permutations + 1)`, where `b` is the number of permuted
  models that fit at least as well as the model. Until now they were `b / (num_permutations + 1)`, which could be 0 and made the tests reject slightly
  too often (Phipson and Smyth 2010). Every p-value is larger by `1 / (num_permutations + 1)`, about 0.0099 with the default 100 permutations, so results
  just below a significance level can now be above it. The smallest possible p-value is that same `1 / (num_permutations + 1)`.
* `var_selection_by_permute()` and `var_selection_by_permute_cv()` count the observed inclusion proportion among the null ones, as the p-values of
  `cov_importance_test()` now do (Phipson and Smyth 2010). A variable is selected if at most `alpha * (num_permutations + 1) - 1` null values are at least as
  large as its own: at most 4 of 100 with the defaults. Until now the cutoff was the `1 - alpha` quantile of the null values alone (the definition of Bleich et
  al. 2014), so that the Local and the Global Max procedure could select useless variables at up to 5.9% instead of 5%, and more often with
  fewer permutations; a tie with the Global Max cutoff also selected. The constant of the Global SE procedure is now exact instead of
  found by bisection between 1 and 20, but its error rate is still not bounded by `alpha`. Selections can be smaller than before, also for a given `seed`.
* Both functions warn when `num_permutations` is below `1 / alpha - 1` (19 for `alpha = 0.05`): no variable can then be selected.

## New

* `investigate_var_importance()`, `interaction_investigator()`, `rmse_by_num_trees()`, `bartMachineArr()`, `bartMachineCV()`,
  `var_selection_by_permute_cv()`, and the tests and cross-validation of classification models build all their models in
  parallel. `bartMachineCV()` runs all folds of all points of its grid together.
* A model's `seed` makes all of these reproducible, and the random folds of `k_fold_cv()` and `bartMachineCV()`. Without a seed the folds follow
  `set.seed()` as before.
* `cov_importance_test()` permutes all columns that belong to a covariate together: the dummies of a factor and of missing values.
* Long calculations can be stopped with Ctrl+C (Esc in RStudio) within about a tenth of a second, whichever function runs them, and the session goes on.
* The intervals for very many records no longer need the memory for all posterior draws.

## Changes in results

* With a fixed seed, the functions above and the random folds give other random numbers than 2.0.0. Models and predictions do not change, except
  in the cases listed under corrections and for differences in the last digits (the estimate of sigma^2 behind its prior is no longer made with
  `lm()`).
* The columns `avg_interaction` and `se_interaction` of `interaction_investigator()` are numbers, not text.
* The histogram of `cov_importance_test()` has narrower bars (about 25 for 100 permutations) and an axis that fits them.

# bartMachine 2.0.0

The Java engine is replaced by a C++ engine. **Java, rJava and bartMachineJARs are no longer needed**, and
`options(java.parameters = ...)` has no effect. The model is the same: with the random number generator of 1.x, the new
engine gave the same trees, acceptances, counts, cross-validation and permutation results as the Java engine on 32 models
that cover all settings, and the fitted values to 15 digits. Only then was the generator changed.

## Breaking changes

* Results for a fixed seed change: every chain draws from its own stream of the xoshiro256++ generator, with ziggurat
  normals (the generators of the dqrng package). They still do not depend on the number of cores if `num_chains` is set.
* Models saved by 1.x hold Java objects and cannot be read. Write them to a file with `bart_machine_export()` of version
  1.4.5 and read that with the new `bart_machine_import()`, which needs no refitting.
* Interaction constraints apply along the whole path from the root of a tree: a node can be split only on predictors that
  share one component of `interaction_constraints` with every constrained predictor split on above it. Before, only the
  split right above a node counted, so with overlapping components such as `list(c(1, 2), c(1, 3))` the predictors 2 and 3
  could interact through 1. Results change only for models with overlapping components.
* `calc_credible_intervals()` returns the columns `ci_lower` and `ci_upper`, and `calc_prediction_intervals()` `pi_lower` and
  `pi_upper`, instead of the names ending in `_bd`.
* Removed arguments: `replace_missing_data_with_x_j_bar` and `impute_missingness_with_rf_impute` (deprecated in 1.4.5; use
  `use_missing_data = TRUE`) and `num_rand_samps_in_library` (ignored since 1.4.5). randomForest and missForest are no longer
  imported.
* Ignored, with a warning once per session: `use_xoshiro`, `debug_log` and the option `bartMachine.use_gpu`. There is no GPU
  support in this version.
* The component `java_bart_machine` of a model is gone. `fit` holds the trees and draws as plain R vectors, and
  `extract_raw_node_data()` gives the nodes of the trees without the references to Java objects it used to include.
* `var_selection_by_permute()`, `cov_importance_test()` and `k_fold_cv()` use the number of cores set by
  `set_bart_machine_num_cores()`, as documented, for regression too. They used all cores of the machine before.

## New features

* Every model can be saved with `saveRDS()` or `save()` and used in later sessions. `serialize` is still accepted but not
  needed.
* `node_prediction_training_data_indices()` and `get_projection_weights()` work for every model, without
  `flush_indices_to_save_RAM = FALSE`.
* `bart_machine_import()` reads models written by `bart_machine_export()` of this version and of 1.4.5.
* `change_any_node = TRUE` lets the CHANGE step of the sampler give a new rule to any split node, not only to those above two
  leaves, as BayesTree and dbarts do. With 1,000 predictors it lowered the RMSE by about 4% together with more CHANGE steps; on
  eight other datasets it made no difference.
* `bart_machine_build_info()` reports how the installed package was compiled.
* Building a model can be interrupted.

## Other changes

* The default grids of `bartMachineCV()` were checked against a wide grid on 31 problems and stay as they are (see
  `?bartMachineCV`, "The default grids").
* Faster than 1.4.5 on one core: 1.5-2 times for building a model, 3-6 times for predictions and credible intervals (four
  datasets, `scripts/speed`). Starting the package takes no time for a Java virtual machine.
* `bart_machine_upgrade()` returns its argument: there is no old format of models that this version could upgrade.
* A response with infinite values is an error (1.4.5 failed with a Java exception), and a constant one is an error that says so.
* `print_tree_illustrations = TRUE` draws the trees of the kept posterior samples with grid graphics.
* Calling `calc_prediction_intervals()` again on a model with a seed gives the same intervals, not the next random draws.

# bartMachine 1.4.5

## Results for a fixed seed change

* The sampler now targets the posterior under the tree prior of Chipman et al. (1998, 2010). The Metropolis-Hastings
  ratios of the grow, prune and change steps and the tree prior were corrected:
    - grow and prune counted all leaves instead of the leaves that can be split;
    - the factor P(PRUNE) / P(GROW) was left out, so a grow from a stump was accepted 3.6x too often at the defaults;
    - a leaf that cannot be split got the prior factor 1 - alpha (1 + depth)^-beta instead of 1.

  On a one-tree problem whose posterior can be enumerated, the total variation distance to the posterior fell from
  0.18 to 0.004. In an exact simulation-based calibration the ranks of f(x) are now uniform. Accuracy on held-out data
  is unchanged within MCMC noise. The vignette's appendix is updated.
* Normal and chi-squared draws now come directly from each chain's generator, instead of two tables of
  `num_rand_samps_in_library` values drawn in R. The tables had several problems:
    - they reused each value hundreds of times and cut the normal tails off at about ±3.9;
    - they were shared by every model in the session, so one model's prediction intervals could use another model's
      draws;
    - they were empty in a reloaded model (#63).

  The initial σ² is now drawn from its prior, a seeded model no longer depends on R's seed, and serialized models are
  about 150 KB smaller. Calibration and speed are unchanged.
* Faster classification: the normal cdf uses Cody's algorithm, as `pnorm` does, and the probit latent variables are
  drawn by rejection sampling, as in dbarts. This changes classification draws but not regression draws.
* `get_var_counts_over_chain(type = "trees")` now counts the trees that use each predictor; before, every count was
  at most 2. The `"trees"` results of `get_var_props_over_chain()` and `investigate_var_importance()` change with it.
* Some bug fixes below also change results for a fixed seed: cross-validation for regression, the permutation tests,
  the σ² draws used by `get_sigsqs()` and the prediction intervals, and constrained models with
  `mem_cache_for_speed = FALSE`.

## New features

* `num_chains` sets the number of MCMC chains separately from the number of cores. Chain c is seeded with
  `seed + c - 1`, so a seeded fit is the same for any number of cores.
* `dispersed_starts = TRUE` starts each chain from trees drawn from the tree prior instead of from stumps.
* `thin` keeps one of every `thin` sweeps after burn-in.
* `bart_machine_convergence_diagnostics()` reports, for σ², the number of leaves and f(x) at a sample of rows:
    - the rank-normalised split R-hat;
    - the bulk and tail effective sample sizes (Vehtari et al., 2021);
    - the Geweke z-score of each chain.

  It is written in base R and agrees with `posterior` and `coda`. `summary()` and `print()` show the R-hat of σ² (of
  the number of leaves for classification).
* `num_cuts` draws split values from a grid of evenly spaced cuts, as dbarts and BayesTree do. It helps with
  heavy-tailed predictors (1.6x lower RMSE on `cpu`) and is not the default.
* `bart_machine_export()` writes a model to a portable `.rds` file of plain R objects, for bartMachine >= 2.0 to import.
  The format is documented in `export_format.md`. A base-R reference predictor reproduces `predict()` exactly from the
  file.
* Models saved with `serialize = TRUE` by releases 1.3.4 to 1.4.4 load again. `bart_machine_upgrade()` converts an old
  model once, so it loads directly from then on.
* `bartMachineCV()`:
    - new `alpha_cvs`, the values of `alpha` to cross-validate over;
    - new `loss_function` for classification: `"Brier"` (the default), `"Log"` or `"misclassification"`, the old
      behaviour;
    - the default classification grid for `k` is now `c(0.5, 1, 2)`, which lowered the held-out Brier score by up to
      16%. The regression grid stays `c(2, 3, 5)`.
* `k_fold_cv()` also returns `brier_score` and `log_loss` for classification.
* `seed` now also makes `var_selection_by_permute()`, `cov_importance_test()` and `k_fold_cv()` reproducible for
  regression.

## Speed

These results are bit-identical for a fixed seed:

* fitting with many predictors is 1.5-1.9x faster at p = 1000;
* `predict()`, `calc_credible_intervals()` and `calc_prediction_intervals()` on the same data share one evaluation of
  the posterior, about 2.2-2.7x faster together;
* `k_fold_cv()` and `bartMachineCV()` no longer sample a full-data model they never used, about 1.3-2x faster;
* proposed tree changes are made in place, allocating 28-42% less memory and fitting about 10% faster on small data.

## Bug fixes

* Cross-validation for regression (`k_fold_cv()` and `bartMachineCV()`) now evaluates the same model it tunes. Before,
  the fold models:
    - drew σ² with the full data's degrees of freedom, so they overfit;
    - set their σ² prior from the variance of y instead of the OLS MSE;
    - ignored `interaction_constraints`, `num_chains` and `use_xoshiro`.

  The CV errors and the settings `bartMachineCV()` chooses can change.
* A `sig_sq_est` passed to `bartMachine()` is now used.
* `interaction_constraints` now works with `mem_cache_for_speed = FALSE` (before, it gave an error) and gives the
  same draws as with the cache on for a fixed seed. With the cache off, the change step decided whether a node's
  daughters could be split using the split rule it was proposing instead of the node's current rule; with
  constraints, which predictors a daughter may split on depends on its parent's rule, so the move's tree prior factor
  was wrong. Seeded results change only for constrained models with `mem_cache_for_speed = FALSE`.
* The permutation tests `var_selection_by_permute()` and `cov_importance_test()` now build their null models with the
  tested model's settings: its σ² prior for regression, its `interaction_constraints`, and for classification its
  `alpha`, `beta`, `k`, `q`, `nu`, `cov_prior_vec`, `mh_prob_steps` and `dispersed_starts`. Results
  change. The null models do not take the model's `num_chains`: for regression they are built many at a time with
  one chain each, and for classification one after another with one chain per core, so both use all the cores.
* The σ² draws after burn-in now line up with the kept trees in `get_sigsqs()`, `summary()` and
  `calc_prediction_intervals()`. In one example the prediction intervals became 4-6% narrower.
* The Java engine no longer ends the R session. A very small `nu` used to crash the engine or call `System.exit(0)`,
  which closed R; it now gives an R error. The σ² prior's λ now uses an accurate chi-squared quantile. Results are
  bit-identical wherever the old quantile was already accurate, which includes the defaults.
* Smaller fixes:
    - `bartMachineCV()` failed with a one-point grid;
    - `var_selection_by_permute_cv()` failed with missingness dummies;
    - `linearity_test()` failed with factors;
    - the QQ line of `check_bart_error_assumptions()` was drawn wrong;
    - `bartMachineArr()` had a misspelled class name and built three models when `R = 1`;
    - interval columns had lost their names;
    - predictions from `impute_missingness_with_rf_impute` models dropped columns.
    - `predict()` now matches `prob_rule_class` and `verbose` only by their full names (they come after `...`), so
      arguments other packages pass through it no longer partially match them: vivid's default `vivi()` on a
      bartMachine regression model failed because its `prob = TRUE` was taken for `prob_rule_class`.

## Deprecations and bartMachine >= 2.0

* These options are deprecated and will be removed in bartMachine >= 2.0:
    - `replace_missing_data_with_x_j_bar` and `impute_missingness_with_rf_impute`, which warn once per session;
    - `num_rand_samps_in_library`, which is already ignored and warns.
* `use_xoshiro = TRUE` and `options(bartMachine.use_gpu = FALSE)` warn once that bartMachine >= 2.0 ignores them. bartMachine >= 2.0 will no
  longer need `java.parameters`.

## Other

* R 4.1.0 or later is now required.
* The vignette is updated to 1.4.5, with every example rerun and new sections on what changed since the JSS paper.
* New help sections on the length of the burn-in and on using several chains when n is large.
* New notes in the help: `?bartMachineCV` (`k_cvs`) on the under-coverage of the credible intervals for f when
  cross-validation picks k = 5, and `?bartMachine` (`use_missing_data`) on when the native missing-data handling
  helps most. The help no longer recommends `dispersed_starts = TRUE` as a stronger convergence check: in the
  package's study it neither improved accuracy nor made non-convergence easier to see.
* Citations in the help pages are corrected.

# bartMachine 1.4.4
* 1.4.3 was released on GitHub and R-universe only, so this is the first CRAN release since 1.4.2 and also
  includes its changes:
    - Modernize package metadata and declare the MIT license consistently.
    - Add R-universe, CRAN, GitHub Actions, and license badges and current installation instructions.
    - Add a pkgdown site deployed through GitHub Pages Actions.
    - Reconcile third-party Java dependency notices with the JARs distributed by bartMachineJARs.
* Faster fitting with much less memory, with results unchanged: for a fixed seed on one core every posterior quantity
  is bit-identical to 1.4.3, apart from the in-sample fit, which changes because training data now reach Java exactly
  (see below). In our measurements (approximate; timed on a loaded machine) a regression fit is about
  1.5-2x faster and allocates about 85-90% less memory, and wide data no longer runs out of memory (n = 5000, p = 200 now
  fits in a 4 GB heap, with a peak of about 0.3 GB instead of about 5.5 GB). Specifically:
    - The in-sample fit (`y_hat_train`, `p_hat_train`) is accumulated during sampling instead of re-predicting the
      training data for every posterior sample afterwards, and classification's latent-variable step reuses the
      trees' stored predictions instead of re-evaluating every tree.
    - The Gibbs sampler no longer allocates a copy of the responses at every tree node in every iteration, partitions
      nodes without temporary lists, reuses its residual buffer, and avoids a Vector API scatter that is not
      hardware-accelerated on AVX2 machines.
    - Candidate split values are found from per-column ranks computed once per chain instead of per-node hash sets,
      and the remaining split caches are released when the build finishes.
    - Each tree node's response sum is computed once and shared between the current tree and the proposed tree, so a
      rejected proposal reuses it; each leaf's mean is computed once instead of twice; and splitting a node is one pass
      into reusable buffers, so rejected proposals allocate nothing (about 15-28% faster fits, 40-65% less memory
      allocated).
    - The per-tree passes over the data in the Gibbs sampler are merged, and split-value tabulations are cached per
      node while the node's data are unchanged (up to about 20-25% faster fits, mostly on several cores).
    - Posterior draws, credible and prediction intervals, projection weights and variable-inclusion counts are passed
      from Java to R as flat arrays instead of row by row (`bart_machine_get_posterior()` about 30% faster).
    - Building a model no longer always runs R's garbage collector first (about 0.1-0.15 seconds per fit). It runs it
      only when the Java heap is at least half full, which still frees the Java memory of models that are no longer used,
      for example when models are built in a loop. The new option `bartMachine.gc_java_heap_fraction` (default 0.5) sets
      that threshold; `options(bartMachine.gc_java_heap_fraction = 0)` restores collecting before every build.
* Fix `calc_prediction_intervals()` on a model saved with `serialize = TRUE` and loaded into a fresh R session
  (#63). The normal draws came from a lookup table that is only filled while a model is built, so before any model
  was built in that session every draw was 1: the intervals collapsed to the width of the credible intervals and
  shifted up by about one posterior standard deviation. The Java sampler now draws directly when the table is empty.
* Fix `print_tree_illustrations = TRUE` failing with `invalid class "jobjRef" object ... got class "NULL"` when no
  display is reachable (e.g. `DISPLAY` set under WSL or SSH, or unset on servers). The tree images are drawn
  off-screen, so AWT now runs headless unless `java.awt.headless` is set explicitly.
* Fix four bugs found while raising test coverage:
    - `var_selection_by_permute_cv()` failed with `object 'n' not found` whenever `folds_vec` was supplied.
    - `var_selection_by_permute_cv()` failed on classification models. The cross-validation loss is now the number of
      out-of-fold misclassifications (squared error is still used for regression).
    - `var_selection_by_permute()` failed with a missing-value error when a predictor had zero permutation variance
      (e.g. a constant column). Such columns no longer enter the global SE cutoff, and a constant column is never selected.
    - `node_prediction_training_data_indices()` failed when `new_data` was a data frame, and
      `get_projection_weights()` mishandled factor predictors in `new_data`. Both now preprocess `new_data` the same
      way `predict()` does.
* Training data is now sent to the Java engine as exact numbers in one transfer, instead of row by row as 15-digit
  text. Models therefore train on exactly the data you supply, and the in-sample fit (`y_hat_train`, residuals,
  training RMSE / pseudo-R^2, and `predict()` on the training rows) now matches the trees the model was trained
  with: before, hundreds of training rows could be evaluated in a different leaf than the one they were trained in.
  For a given seed, in-sample results therefore change compared with 1.4.3, while predictions on new data change
  only negligibly (on the order of 1e-13). Predictor values that differ only beyond 15 significant digits are no
  longer merged, infinite predictor values are kept as infinite during training (they were treated as missing,
  unlike at prediction), and fitting is faster with many predictors (about 2 seconds saved at n = 5000, p = 200).
* If one of the parallel Gibbs chains (or a parallel prediction, cross-validation or permutation task) fails inside
  Java, for example by running out of memory, bartMachine now stops with a clear error naming the failing chain and
  the original Java error, with a hint on raising `-Xmx` when memory ran out, and stops the other chains right away.
  Before, the failure was printed to the Java console and lost, and R later failed with a misleading
  `invalid class "jobjRef" object ... got class "NULL"` or NullPointerException error. Results of successful runs
  are unchanged.
* Two fixes in the Java engine's public methods, which bartMachine's R functions do not call (they matter only to
  code that calls the Java object directly through rJava): `EvaluateViaSampMed()` returned the posterior mean
  instead of the posterior median, and the debugging method `dumpDataToFile()` crashed with a
  NullPointerException when it could not create its output file instead of returning.
* Remove dead code from the Java engine: `bartMachine_h_eval` no longer has `EvaluateViaSampAvg()`, `EvaluateViaSampMed()`,
  the single-record `getGibbsSamplesForPrediction()` and the two posterior-predictive-interval methods. They belonged to the
  single-chain models, which cannot predict once built (the multithreaded models pool the chains' trees and predict on
  their own), so nothing could reach them. The pooled models' own `EvaluateViaSampAvg()` and `EvaluateViaSampMed()` and
  all R functions are unchanged.
* The testthat suite now runs under `R CMD check` when `NOT_CRAN=true` (previously `tests/testthat.R` ran no tests);
  CRAN checks still skip it. `BART_TEST_JAVA_XMX` sets the test JVM heap and `BART_TEST_JAVA_OPTS` adds JVM flags.
* New tests: a regression test for #63 that reloads a serialized model in a fresh R session, and fast statistical
  calibration tests (RMSE against the truth, prediction- and credible-interval coverage, Brier score, log loss and
  expected calibration error) on simulated data.
* Many more tests (R test coverage rose from about 72% to about 98%): verbose output, argument validation, classification
  branches, every plot option, prediction helpers, summaries and the start-up messages, plus regression tests for the
  four fixes above.
* Direct tests of the Java engine (`test-coverage-java.R`): array and statistics helpers against base R, evaluation and
  in-sample loss against the R-side fit, the training-data round trip, error cases, and the fact that a built single
  chain cannot evaluate.

# bartMachine 1.4.2
* GPU Acceleration via TornadoVM (Quadro T2000, PTX backend — benchmark results at N_TEST=50K, 12 CPU cores):
    - Posterior mean prediction: 15x regression, 20x classification speedup vs 12-core CPU.
    - Credible intervals: 4x–5x speedup.
    - Posterior samples: 2.2x–2.4x speedup (PCIe bandwidth-bound at large N×G output matrices).
    - Geometric mean GPU speedup across all accelerated functions: 5.62x.
    - Fixed TornadoVM GPU kernel compilation under rJava: bart_java.jar now acts as a Java agent
      (-javaagent:) so the JVM adds it to the system classpath before any classes load.
      Updated BartJarAgent to also support loading dependencies (fastutil, trove, etc.)
      to the system classpath via agent arguments, preventing NoClassDefFoundError.
    - KernelContext API (CUDA-style explicit thread IDs) used for all GPU kernels.
    - Full support for both Regression and Classification models on the GPU.
    - GPU-accelerated Posterior Mean predictions and full Posterior Sampling.
    - Massive speedups for Partial Dependence (PD) plots (10x - 50x) by parallelizing grid evaluations directly on hardware.
    - Accelerated Credible Intervals: Added a GPU-native quantile selection kernel to compute uncertainty bounds without CPU-side sorting or large data transfers.
    - Large batch predictions (n > 10,000) are typically 5x - 20x faster than the multi-threaded CPU implementation.
    - Reflection-based Bridge: Decoupled TornadoVM dependencies so the package compiles on all systems; transparently falls back to CPU if no GPU/TornadoVM is found.
    - Safety: Strict memory guards prevent GPU out-of-memory errors on massive prediction requests.
* R -> Java Migrations (for speedup):
    - Parallel K-Fold Cross-Validation: Refactored to call a high-performance Java backend using virtual threads.
    - Variable/Covariate Importance: Permutation-based importance tests now execute in parallel at the Java level.

# bartMachine 1.4.1.1
* fix probability predictions for classification

# bartMachine 1.4.1
* fix onAttach to pass CRAN checks

# bartMachine 1.4
* major speedups throughout Java code using new features in JDK 21 (the java version now required)
* major speedups throughout R code by moving heavy lifting to Java or otherwise using smarter vector operations
* Xoshiro256++ random number generation support in Java (for even greater speed and robust randomness)
* Seed-setting for multiple cores now produces deterministic output
* Speed and accuracy benchmarks against packages BART and dbarts (stochtree is a different architecture which does not explore the full posterior so it is not included)

# bartMachine 1.3.6
* major speedups due to the fastutil implementation (removed dependency on the legacy trove package)

# bartMachine 1.3.5
* exported functions use ggplot2 for graphics instead of legacy base R graphics
* arguments for all functions are now checked using checkmate
* cleaned up verbosity when verbose = FALSE
* cleaned out deprecated functions
* test suite
* benchmarks
* roxygen documentation
* examples in documentation
* cleaned up the vignette compilation
* various clerical changes to have modern cran checks pass

# bartMachine 1.3.4.2
* bartMachineCV with verbose = FALSE now behaves as expected

# bartMachine 1.3.4.1
* Fixed bug for interaction_investigator due to previous release
* We now comply with CRAN policy to not change the user's graphical parameters

# bartMachine 1.3.4
* If you are now doing binary classification for a 0/1 vector, we handle the labeling automatically (message produced)
* For interaction_investigator, there is now a useful long data.frame returned (interaction_counts_avg_and_sd_long) that tabulates the mean and sd of interactions for the variable pair in order of approximate importance

# bartMachine 1.3.3.1
* Fixed bug in bartMachine

# bartMachine 1.3.3
* Gave up on fastutil --- too many reported bugs. The code is reverted to using trove. I have no idea why. If anyone could help that would be great. So we lost the 2x speedup.
* Fixed a scoping problem for the alias of bartMachine which calls build_bart_machine

# bartMachine 1.3.2
* folds_vec param now works for the bartMachineCV and var_selection_by_permute_cv functions as suggested by Paul Rathouz of UT Austin

# bartMachine 1.3.1
* Fixed prediction in classification due to an error in it.unimi.dsi.fastutil.ints.IntArrayList. I've traced the error down to two calls in the bartMachineTreeNode file that are clearly marked. We lost a tiny speedup there.
* Fixed concurrency error by synchronizing the MersenneTwister call. Hope this doesn't impact performance too much.
* Reenabled printing of tree illustrations for those who are crazy enough to use it. Good luck.

# bartMachine 1.3
* fastutil is now used instead of trove for supposedly a 2x speedup of many operations (see https://fastutil.di.unimi.it/) the downside being Java 8 is now required
* Mersenne Twister for randomness which is faster than Java's Random implementation

# bartMachine 1.2.7
* interaction constraints

# bartMachine 1.2.6
* raw node information extraction feature
* posterior mean / variance is now recorded and provided in the raw node information
* much more information is now returned in the pd_plot function for custom plotting, etc

# bartMachine 1.2.5.2
* interaction_investigator was fixed thanks to @bernicecu
* During building, when seed was set and num_cores > 1, a warning is fired saying that you won't get deterministic output (thanks to Dr. Michael H Schwartz).

# bartMachine 1.2.5.1
* Downgraded Java to v7 for Solaris-x86 platform compatibility (a CRAN requirement).
* bartMachineJARs Java version was set to 5 (I checked all its JARs to make sure). No need to release an update there.
* During building, when seed was set, set.seed in R is no longer called (a call to set.seed is unexpected for the user and should only be done by the user consciously).

# bartMachine 1.2.5
* Major speedups to all places where data is passed from Java -> R
* A function that provides the observations in each node for all post-burn-in nodes.
* Sample weight function to see how a prediction is being weighted by the original training data i.e. the approximate projection matrix H where yhatvec \approx H yvec. This function is not currently working properly without a kludge.
* Dependence on package "car" removed.

# bartMachine 1.2.4
* Prints message during classification indicating clearly the level of y = 1 to prevent user confusion
* As pertains to the above, added a verbose FLAG to predict that lets user know which level is y = 1 to prevent user confusion
* Compatibility with the data.table package
* Function "calc_prediction_intervals" returns all prediction samples
* Fixed Java version error (by making it a warning)

# bartMachine 1.2.3
* Fixed bug in label reversals

# bartMachine 1.2.2
* Created test of linearity convenience method
* Created bartMachine model array convenience constructor and predicts method
* Fixed inconsistent label bug: Y = 1 is now coded for the first element in levels(y). Thanks to Lars Kotthoff for pointing this out.
* Added warning message upon startup if less than 1GB RAM is allowed for bartMachine's java implementation
* Added benchmark datasets and fixed replication code for JSS paper
* Updated vignette and citation to reflect published paper in JSS

# bartMachine 1.2.1
* Error message for pathological case with missing data
* Fix for datasets with missing data in some operating systems
* Fix for error checking function (normality test)
* Fix pd_plot function for missing data
* Fix error for sigsq estimate when there are variables consisting entirely of missing data
* More verbose messages for debugging intialization of bartMachine objects
* Ability to pass in an estimate of sigsq. This is important since this step may take a lot of time for datasets with a large number of features
* When creating partial dependence plots, there is now an option for proportion of data to use. The lower the proportion, the lower the resolution but the speedier the plot will generate.
* When creating partial dependence plots, there is now less duplication in the calculations which results in faster plotting.
* Decomped dependencies (the JARs) to package bartMachine JARs thanks to Kurt Hornik.

# bartMachine 1.2.0
* A major memory leak was fixed. bartMachine objects are also generated about 5% faster. Variable importance
  metrics are a tad slower as a result. Thanks to Matt Olson for pointing this out.

# bartMachine 1.1.2
* there is now a seed argument which sets the seed in both R and Java (especially useful for debugging). Only works
  when bartMachine is built with one core
* sigsq convergence plot now easier to read
* plot_y_vs_y_hat plot now easier to read and print in black & white
* pd_plot now has interval shaded for reading ease
* cov_prior_vec bug fixed

# bartMachine 1.1.1
* bartMachine now serializes models for transport in an image file (use serialize = TRUE option)
* bartMachine models are now cleaned up by R's garbage collection (destroy_bart_machine function is removed)
* rmse_by_num_trees no longer throws warnings
* k_fold_cv now has random splits and the y-hats and p-hats are returned
* jpackage is now used for initializing Java and thus "options(java.parameters = '...')" is used instead of set_bart_machine_memory which has been removed
* vignette and documentation are now revamped
* setting verbose flag set to FALSE eliminates Java output as well

# bartMachine 1.0.4
* fixed bug in confusion table creation in the pathological case when only one class is observed and predicted
* fixed small bug off-by-one bug in get_sigsqs function (thanks to Jeff Moser)
* Added Java source files to R package build. Declared authors of JARs which this library depends upon.

# bartMachine 1.0.3
* fixed bug in variable selection via cv where it used to crash if one variable was selected
* bartMachineCV now returns stats for each cross-validation run of hyperparameter sets

# bartMachine 1.0.2
* worked around a rJava 0.9.5 issue that surfaces when setting RAM on some new MACs
* Upon initialization of the JVM there is now a message indicating how much maximum memory is available and a warning is thrown if the user attempts to reinitialize the RAM amount.
* Default JVM memory is now 1.1GB which is the maximum which initializes on 32-bit Windows machines
* Automobile data manual update
* Removed unnecessary verbosity during model construction
* Added a convenience alias method for setting memory
* Added a convenience alias method for building bart machines and building cross-validated bart machines
* Bugs fixed in k_fold_cv function
* Bug fixed in handling of missing data in the absence of missing data
* Prediction intervals now technically correct
* During covariance importance test, covariates are all permuted as a block unit to preserve collinearity structure
* Automatic cov_importance_prior construction by downweighting factors by their number of levels
* Added benchmark datasets
* Bugs fixed during specification of Xy dataframe instead of X, y separately
* Bugs fixed when using bartMachineCV on a numeric x
* Various improvements to printed messages during runtime

# bartMachine 1.0.1
* Updated vignette to load from R
* Better verbose messages in R

# bartMachine 1.0
* Initial Release
