#!/usr/bin/env Rscript
# bartMachine calibration study (tier 2 of 2; tier 1 is R/tests/testthat/test-calibration.R).
# Run by .github/workflows/calibration-study.yml monthly and by hand. Never a required check.
#
# Usage: Rscript calibration/run_study.R --component <name> [--reps 30] [--out results.csv] [--cores 4]
#          [--competitor-reps 10] [--competitors all|none|BART,dbarts,...] [--options "sparse = TRUE"]
#          [--class-options "sample_k = TRUE"]
#   <name> may carry a suffix: <sim>-regression / <sim>-classification runs half a simulation, <component>-cv only
#   bartMachineCV (see below).
#
# Every fit uses 200 trees (NUM_TREES), the default of the other BART packages, not bartMachine's default of 50, and
# starts its chains from stumps, the package default (dispersed_starts = FALSE, DISPERSED_STARTS). Until 2026-12 the
# study used dispersed_starts = TRUE; calibration/investigate_dispersed_starts/ found it no better, and about 3% worse
# on r_treemodel_high_p, so results from the run after that change are not bit-comparable with earlier runs.
# The defaults study (calibration/defaults_study.sh) varies these through BART_STUDY_* variables (see NUM_TREES below).
#
# Every row written is (component, setting, n, rep, metric, value). Components, one per CI shard:
#
# Simulations (sim-*): a known f and, for classification, a known P(y = 1 | x).
#   Well specified (constant-variance Gaussian noise, the model BART assumes):
#     sim-friedman, sim-linear, sim-step, sim-sparse  10 uniform predictors
#     sim-correlated                                  Friedman #1 with AR(1)-correlated predictors (rho = 0.8)
#     sim-highdim                                     Friedman #1 in p = 300 predictors, 5 of them active
#   Misspecified (setting "regression-misspecified"; reported, never gated, since BART's single sigma cannot fit):
#     sim-hetero                                      noise sd rising from 0.2 to 2.2 with x1; prediction-interval
#                                                     coverage is also reported by tercile of the true noise sd
#     sim-heavytail                                   t(3) noise scaled to variance 1
#   Metrics: rmse_f; rel_rmse_lm / rel_rmse_rf / rel_rmse_ranger (ratio of bartMachine's RMSE to lm's /
#   randomForest's / ranger's; lm is NA when p >= n); cov_ci_f and cov_pi_y (95% credible-interval coverage of f(x),
#   95% prediction-interval coverage of a new y); width_ci, width_pi; for sim-hetero cov_pi_y_low/mid/high.
#   cov_ci_f_ranger and width_ci_ranger: ranger's 95% confidence interval, prediction +- 1.96 standard errors from the
#   infinitesimal jackknife (predict(type = "se")). randomForest has no interval for f.
#   Each replicate also fits two classification problems from the same f: "classification" (balanced) and
#   "classification-imbalanced" (about 7% positives). Metrics: brier, log_loss, ece (10-bin expected calibration
#   error), mae_p (vs the true probability), cov_ci_p and width_ci_p (95% credible interval of P(y = 1 | x)), and the same for a constant predictor (*_const) and a ranger
#   probability forest (*_ranger).
#
# sbc: simulation-based-calibration-style check. f is drawn from the BART tree prior itself and the rank of each true
#   f(x*) among thinned posterior draws is recorded (rank_f in 0..99). Approximate, not exact SBC: bartMachine
#   rescales y and sets the sigma^2 prior from the data. Reported, never gated.
#
# Real data (bench-*), 10-fold cross-validation on the repository's datasets/:
#   bench-small    8 regression datasets (n 186-1609) and 2 classification datasets
#   bench-large    r_compactiv (n 8192) and r_pole (n 5000)
#   bench-highdim  r_friedman_hd (n 100, p 100) and r_treemodel_high_p (n 1000, p 1000)
#   bench-missing  datasets with missing predictor values (see bench_missing() for sources and shares missing):
#                  synthetic missingness in complete data: r_boston with RM, LSTAT and NOX removed completely at random
#                  (MCAR), at random given other covariates (MAR), not at random by their own value (MNAR_self) and not
#                  at random by the response (MNAR_y); r_concretedata and r_ozone MNAR_self. Real missing values, from
#                  R's base and recommended packages and randomForest (no download): r_airquality, r_pbc,
#                  r_imports85 and c_pima_tr2 (classification). Every method, bartMachine included, gets training-fold
#                  mean imputation (factors dummy-coded first), since no other method handles missing values;
#                  bartMachine's own handling (use_missing_data = TRUE) is measured separately:
#                  rel_rmse_missing_handling (its RMSE / bartMachine's on the imputed data) and
#                  cov_pi_y_missing_handling, or for classification rel_brier_missing_handling and
#                  rel_log_loss_missing_handling; the same with the suffix _dummies for a second variant that also
#                  adds the missingness dummies (use_missing_data_dummies_as_covars = TRUE)
#   sim-multiclass, bench-multiclass, bench-multiclass-letters: multiclass classification, see study_multiclass.R
#   sim-multiclass-<setting>, bench-multiclass-<dataset>: one setting or dataset per CI shard (study_multiclass.R)
#   bench-letters  c_letterrecognition as one-vs-rest tasks for 4 letters (about 4% positives each), 2000 rows each
#   bench-ctr23-1..4  OpenML-CTR23, the curated suite of 35 regression tasks (OpenML study 353), downloaded at run
#                  time, split over 4 shards, each dataset capped at 3000 rows
#   bench-pmlb-1..4   PMLB binary classification datasets with 100-5000 rows and at most 100 features (58), split
#                  over 4 shards, capped at 3000 rows
#   bench-tabarena-1..8  the 51 tasks of TabArena-v0.1 on OpenML's splits, against the errors that TabArena publishes for other methods; bench-genes-1..2  gene
#                  expression and other data with more predictors than records: see study_tabarena.R
#   Regression metrics: rel_rmse_lm / rel_rmse_rf / rel_rmse_ranger, cov_pi_y. Classification: as above.
#   A dataset whose fit fails (e.g. out of memory) records metric "error" instead of stopping the shard.
#
# Models built on the fits (2.3.0): sim-causal, sim-survival, sim-competing-risks, sim-recurrent, sim-hurdle and
#   bench-hurdle, with their own competitors (bartCause, grf, BART's surv.bart / crisk.bart / pbart); see study_wrappers.R.
#
# Other BART packages fitting the same model (calibration/competitors.R): BART, dbarts, BayesTree, stochtree and
#   flexBART, whichever are installed, are fit on the same data in the simulations (first
#   --competitor-reps replicates of each n) and in the repository bench-* components (the first 5 folds of bench-small
#   and bench-letters, 3 of bench-large, all of bench-highdim and bench-missing; see competitors.R), recording
#   rmse_f_<pkg> / rmse_<pkg>, rel_rmse_<pkg> (bartMachine's RMSE / the package's), cov_ci_f_<pkg>, width_ci_<pkg>, cov_pi_y_<pkg>,
#   width_pi_<pkg>, cov_ci_p_<pkg>, width_ci_p_<pkg>, brier_<pkg>, log_loss_<pkg>, ece_<pkg>, secs_<pkg> and mem_<pkg>, the
#   fit's peak memory in MB, mem_r_<pkg> its part in R's heap, cpu_<pkg>, model_mb_<pkg>, model_file_mb_<pkg>, export_mb_<pkg>, engine_file_mb_<pkg> (see competitors.R; bartMachine's own:
#   secs_bartmachine, mem_bartmachine, cpu_bartmachine, mem_r_bartmachine, model_mb_bartmachine, model_file_mb_bartmachine,
#   export_mb_bartmachine, engine_file_mb_bartmachine).
#   A package that fails records error_<pkg> and the shard carries on. --competitors none turns them off; a comma list
#   picks some. Reported only, never gated. Not run in sbc or the downloaded collections (cost).
#   <component>-cv shards (any component above that has competitors) fit bartMachineCV instead, tuned by 5-fold
#   cross-validation on the training data, on the same replicates / folds and data, and record only its _bartmachinecv
#   metrics. In bench-missing it gets, like every other method, the mean-imputed design.

suppressPackageStartupMessages({
  library(bartMachine)
  library(randomForest)
  library(ranger)
})

args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) default else args[i + 1]
}
component <- arg("component", stop("--component is required"))
# Component suffixes, for extra CI shards (the rows are recorded under the base component's name):
#   <sim>-regression / <sim>-classification  only that half of a simulation (sim-highdim is split this way so that
#                                            neither half outlasts the 6-hour job limit at 200 trees)
#   <component>-cv                           only bartMachineCV, on the replicates / folds the other BART packages
#                                            run on, recording only its own metrics (see competitors.R)
cv_shard <- grepl("-cv$", component)
if (cv_shard) component <- sub("-cv$", "", component)
sim_part <- "all"
split_part <- regmatches(component, regexec("^(sim-.+)-(regression|classification)$", component))[[1]]
if (length(split_part)) { component <- split_part[2]; sim_part <- split_part[3] }
reps <- as.integer(arg("reps", "30"))
out <- arg("out", paste0("calibration-", component, ".csv"))
cores <- as.integer(arg("cores", "4"))
datasets_dir <- arg("datasets", "datasets")
competitor_reps <- as.integer(arg("competitor-reps", "10"))
competitor_arg <- arg("competitors", "all")
set_bart_machine_num_cores(cores, verbose = FALSE)

# The defaults study (calibration/defaults_study.sh) overrides NUM_TREES, BURN_IN, DISPERSED_STARTS, NUM_CHAINS and THIN
# from the environment; unset, they are the calibration study's values below. These globals are also what
# competitors.R reads, so the other BART packages follow them. BART_STUDY_CONFIG, when set, labels every row written
# (an extra "config" column, absent otherwise so the calibration study's CSVs are unchanged).
NUM_TREES <- as.numeric(Sys.getenv("BART_STUDY_NUM_TREES", "200"))  # 200: the default of BART, dbarts, BayesTree and stochtree (bartMachine's own default is 50)
BURN_IN <- as.numeric(Sys.getenv("BART_STUDY_BURN_IN", "250"))
ITER <- 1000  # total kept draws, shared among the chains (bartMachine at its defaults: competitors.R's DEFAULT_DRAWS, 1500 for two classes)
DISPERSED_STARTS <- as.logical(Sys.getenv("BART_STUDY_DISPERSED_STARTS", "FALSE"))  # FALSE (the package default): chains start from stumps; TRUE: from prior-drawn trees
NUM_CHAINS <- as.integer(Sys.getenv("BART_STUDY_NUM_CHAINS", "4"))  # chains per bartMachine fit, whatever --cores is, so that the R-hat values mean the same everywhere
THIN <- as.integer(Sys.getenv("BART_STUDY_THIN", "1"))  # MCMC thinning: each chain runs THIN sweeps per kept draw after burn-in (the ITER kept draws are unchanged); 1 = none
if (is.na(NUM_TREES) || is.na(BURN_IN) || is.na(DISPERSED_STARTS) || is.na(NUM_CHAINS) || is.na(THIN) || THIN < 1) stop("bad BART_STUDY_* setting")
CONFIG <- Sys.getenv("BART_STUDY_CONFIG", "")
CONV_ROWS <- 20L  # training rows at which the between-chain diagnostics check f(x)
FOLDS <- as.integer(Sys.getenv("BART_STUDY_FOLDS", "10"))  # lower it only for smoke tests

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
CALIBRATION_DIR <- dirname(normalizePath(script_file))  # also where competitors.R's mem_probe() finds mem_probe.R
source(file.path(CALIBRATION_DIR, "competitors.R"))
source(file.path(CALIBRATION_DIR, "study_wrappers.R"))  # sim-causal, sim-survival, sim-competing-risks, sim-recurrent, sim-hurdle, bench-hurdle
source(file.path(CALIBRATION_DIR, "study_sampler.R"))  # the components of the additions to the sampler of 2.3.0
source(file.path(CALIBRATION_DIR, "study_multiclass.R"))  # sim-multiclass, bench-multiclass, bench-multiclass-letters
source(file.path(CALIBRATION_DIR, "study_tabarena.R"))  # bench-tabarena-1..8, bench-genes-1..2
competitors <- if (competitor_arg == "none") character() else if (competitor_arg == "all") COMPETITORS else
  strsplit(competitor_arg, ",")[[1]]
competitors_here <- competitors_for(component, competitors)
competitor_folds <- competitor_folds_for(component)
if (cv_shard) {
  if (!component %in% COMPETITOR_COMPONENTS)
    stop("no -cv shard for ", component, ": the other BART packages don't run there")
  competitors_here <- c("bartMachineMatched", "bartMachineCV")  # bartMachineMatched for the ratios only (record() keeps _bartmachinecv)
  reps <- min(reps, competitor_reps)
}
elapsed <- function() proc.time()[["elapsed"]]

# bartMachine's model sizes (competitors.R model_sizes()) as metrics model_mb_bartmachine, model_file_mb_bartmachine,
# export_mb_bartmachine and (2.3.0 on) engine_file_mb_bartmachine
bartmachine_sizes <- function(m) {
  v <- model_sizes("bartMachine", m)
  as.list(setNames(v, paste0(names(v), "_bartmachine")))
}

# --options / --class-options: more bartMachine arguments, as comma-separated name = value pairs read as R, for every
# fit / for classification fits only (y a factor), e.g. --options "sparse = TRUE" --class-options "sample_k = TRUE".
# Unset (the default), no argument is added. Used to compare candidate defaults on the study's seeded data.
parse_options <- function(s) if (!nzchar(s)) list() else eval(parse(text = paste0("list(", s, ")")), baseenv())
EXTRA_OPTIONS <- parse_options(arg("options", ""))
CLASS_OPTIONS <- parse_options(arg("class-options", ""))

fit_bart <- function(X, y, seed, ...) {
  extra <- c(EXTRA_OPTIONS, if (is.factor(y)) CLASS_OPTIONS)
  if (!length(extra))
    return(bartMachine(X, y, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = DEFAULT_DRAWS,
      dispersed_starts = DISPERSED_STARTS, num_chains = NUM_CHAINS, thin = THIN, seed = seed, verbose = FALSE, ...))
  do.call(bartMachine, c(list(X, y, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = DEFAULT_DRAWS,
    dispersed_starts = DISPERSED_STARTS, num_chains = NUM_CHAINS, thin = THIN, seed = seed, verbose = FALSE),
    extra, list(...)))
}

# Between-chain convergence of one bartMachine fit (reported only, never gated): rank-normalised split R-hat and bulk
# ESS (Vehtari et al. 2021) from bart_machine_convergence_diagnostics(), for sigma^2 (regression), the number of leaves
# per sweep and f(x) at CONV_ROWS training rows. Skipped in the -cv shards, which record only bartMachineCV. A failure
# here is reported and leaves the fit's other metrics in place.
convergence_metrics <- function(m) {
  if (cv_shard) return(list())
  tryCatch({
    cd <- bart_machine_convergence_diagnostics(m, num_rows = CONV_ROWS, verbose = FALSE)
    dg <- cd$diagnostics
    f <- dg[startsWith(dg$quantity, "f(x_"), ]
    out <- list(rhat_max = cd$max_rhat, rhat_leaves = dg$rhat[dg$quantity == "num_leaves"],
      rhat_f_median = median(f$rhat, na.rm = TRUE), share_f_rhat_over_1.01 = mean(f$rhat > 1.01, na.rm = TRUE),
      ess_bulk_leaves = dg$ess_bulk[dg$quantity == "num_leaves"], ess_bulk_f_median = median(f$ess_bulk, na.rm = TRUE),
      # Geweke (1992): the largest |z| over the chains, first 10% of each chain's draws against its last 50%
      geweke_leaves = dg$geweke_z_max[dg$quantity == "num_leaves"],
      geweke_f_median = median(f$geweke_z_max, na.rm = TRUE),
      share_f_geweke_over_1.96 = mean(f$geweke_z_max > 1.96, na.rm = TRUE))
    if (any(dg$quantity == "sigsq")) {
      out$rhat_sigsq <- dg$rhat[dg$quantity == "sigsq"]
      out$ess_bulk_sigsq <- dg$ess_bulk[dg$quantity == "sigsq"]
      out$geweke_sigsq <- dg$geweke_z_max[dg$quantity == "sigsq"]
    }
    out
  }, error = function(e) { message("convergence diagnostics failed: ", conditionMessage(e)); list() })
}

# The same between-chain quantities the other BART packages are measured on (competitors.R's convergence_from_draws(),
# names without a package suffix): f(x) at the same CONV_TEST_ROWS test rows, from bartMachine's kept draws split
# into its chains (on the probit scale for classification). Its sigma^2 R-hat is rhat_sigsq from convergence_metrics().
bartMachine_test_convergence <- function(m, X_test) {
  if (cv_shard) return(list())
  tryCatch({
    rows <- conv_test_rows(nrow(X_test))
    draws <- bart_machine_get_posterior(m, X_test[rows, , drop = FALSE])$y_hat_posterior_samples
    if (m$pred_type == "classification") draws <- qnorm(pmin(pmax(draws, 1e-15), 1 - 1e-15))
    ns <- asNamespace("bartMachine")
    layout <- get("kept_draws_chain_layout", envir = ns)(m)
    stats_of <- get("convergence_stats", envir = ns)
    to_chains <- get("kept_draws_to_chains", envir = ns)
    fs <- t(vapply(seq_along(rows), function(i) stats_of(to_chains(draws[i, ], layout)), numeric(3)))
    gz <- vapply(seq_along(rows), function(i) geweke_max_abs(to_chains(draws[i, ], layout)), numeric(1))
    c(list(rhat_f_test_median = median(fs[, "rhat"], na.rm = TRUE),
      share_f_test_rhat_over_1.01 = mean(fs[, "rhat"] > 1.01, na.rm = TRUE),
      ess_bulk_f_test_median = median(fs[, "ess_bulk"], na.rm = TRUE)), geweke_summary(gz))
  }, error = function(e) { message("test-row convergence failed: ", conditionMessage(e)); list() })
}

rows <- list()
record <- function(setting, n, rep, metrics) {
  # a -cv shard records only bartMachineCV; bartMachine's own rows come from the main shard
  if (cv_shard) metrics <- metrics[grepl("_bartmachinecv$", names(metrics))]
  if (!length(metrics)) return(invisible())
  row <- data.frame(component = component, setting = setting, n = n, rep = rep,
    metric = names(metrics), value = unname(unlist(metrics)), stringsAsFactors = FALSE)
  if (nzchar(CONFIG)) row$config <- CONFIG  # defaults study only
  rows[[length(rows) + 1]] <<- row
}

classification_metrics <- function(p_hat, y01, p_train, p_true = NULL, p_ranger = NULL) {
  clip <- function(p) pmin(pmax(p, 1e-6), 1 - 1e-6)
  ll <- function(p) -mean(y01 * log(clip(p)) + (1 - y01) * log(1 - clip(p)))
  bins <- cut(p_hat, seq(0, 1, by = 0.1), include.lowest = TRUE)
  ece <- sum(tapply(seq_along(y01), bins, function(i) length(i) * abs(mean(y01[i]) - mean(p_hat[i]))),
    na.rm = TRUE) / length(y01)
  m <- list(brier = mean((p_hat - y01)^2), brier_const = mean((p_train - y01)^2),
    log_loss = ll(p_hat), log_loss_const = ll(rep(p_train, length(y01))), ece = ece)
  if (!is.null(p_true)) m$mae_p <- mean(abs(p_hat - p_true))
  if (!is.null(p_ranger)) {
    m$brier_ranger <- mean((p_ranger - y01)^2)
    m$log_loss_ranger <- ll(p_ranger)
  }
  m
}

ranger_fit <- function(X, y, seed) {
  ranger(x = X, y = y, num.threads = cores, seed = seed)
}

# ranger's 95% confidence interval for f(X_new). Same forest as ranger_fit() with the same seed (keep.inbag only stores
# the bootstrap counts that the standard errors need). Points whose standard error is not available are left out.
ranger_ci <- function(X, y, X_new, seed) {
  fit <- ranger(x = X, y = y, num.threads = cores, seed = seed, keep.inbag = TRUE)
  p <- suppressWarnings(predict(fit, X_new, type = "se", se.method = "infjack", num.threads = cores))
  p$predictions + outer(p$se, c(-1, 1) * qnorm(0.975))
}

ranger_prob_of_one <- function(X, y, X_new, seed) {
  fit <- ranger(x = X, y = y, probability = TRUE, num.threads = cores, seed = seed)
  predict(fit, X_new)$predictions[, "1"]
}

prob_of_one <- function(model, X) {
  p_first <- predict(model, X, type = "prob", verbose = FALSE)
  if (model$y_levels[1] == "1") p_first else 1 - p_first
}

# bartMachine's 95% credible interval for P(y = 1 | x) (its intervals are for the first level of y)
ci_of_prob_of_one <- function(model, X) {
  ci <- calc_credible_intervals(model, X)
  if (model$y_levels[1] == "1") ci else 1 - ci[, 2:1, drop = FALSE]
}

# lm's RMSE, or NA when lm cannot be fit meaningfully (p >= n)
lm_predict <- function(X, y, X_new) {
  if (ncol(X) >= nrow(X)) return(rep(NA_real_, nrow(X_new)))
  suppressWarnings(predict(lm(y ~ ., data = cbind(X, y = y)), X_new))
}

# ---- simulated data-generating processes -------------------------------------------------------------------
friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
uniform_X <- function(n, p) data.frame(matrix(runif(n * p), n))
correlated_X <- function(n, p, rho = 0.8) {
  Z <- matrix(rnorm(n * p), n)
  for (j in 2:p) Z[, j] <- rho * Z[, j - 1] + sqrt(1 - rho^2) * Z[, j]
  data.frame(pnorm(Z))  # AR(1) Gaussian copula with U[0,1] margins
}
t3_noise <- function(n) rt(n, df = 3) / sqrt(3)  # variance 1

# f, sd (a number, or a function of X for heteroskedastic noise), noise (standardised), p, X generator
dgps <- list(
  "sim-friedman"   = list(f = friedman, sd = 1),
  "sim-linear"     = list(f = function(X) 3 * X[, 1] - 2 * X[, 2] + X[, 3] + 0.5 * X[, 4], sd = 0.5),
  "sim-step"       = list(f = function(X) 4 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.3) * (X[, 3] < 0.7) - 2 * (X[, 4] > 0.8), sd = 1),
  "sim-sparse"     = list(f = function(X) 5 * X[, 1] * X[, 2] + 3 * cos(2 * pi * X[, 3]), sd = 0.5),
  "sim-correlated" = list(f = friedman, sd = 1, gen_X = correlated_X),
  "sim-highdim"    = list(f = friedman, sd = 1, p = 300),
  "sim-hetero"     = list(f = friedman, sd = function(X) 0.2 + 2 * X[, 1], misspecified = TRUE),
  "sim-heavytail"  = list(f = friedman, sd = 1, noise = t3_noise, misspecified = TRUE)
)

run_simulation <- function(dgp) {
  p <- if (is.null(dgp$p)) 10L else dgp$p
  gen_X <- if (is.null(dgp$gen_X)) uniform_X else dgp$gen_X
  noise <- if (is.null(dgp$noise)) rnorm else dgp$noise
  sd_of <- function(X) if (is.function(dgp$sd)) dgp$sd(X) else rep(dgp$sd, nrow(X))
  regression_setting <- if (isTRUE(dgp$misspecified)) "regression-misspecified" else "regression"
  for (n in c(250L, 1000L)) for (r in seq_len(reps)) {
    seed <- 100000L * match(component, names(dgps)) + 1000L * (n == 1000L) + r
    set.seed(seed)
    n_test <- 500L
    X <- gen_X(n, p); X_test <- gen_X(n_test, p)
    f <- dgp$f(X); f_test <- dgp$f(X_test)
    sd_test <- sd_of(X_test)
    y <- f + sd_of(X) * noise(n); y_test <- f_test + sd_test * noise(n_test)

    # timed like the competitors: the fit plus one set of test-set posterior draws (they produce test draws while
    # sampling and their intervals are computed outside the timer)
    run_comp <- r <= competitor_reps && length(competitors_here)
    if (sim_part != "classification") {
      meter0_bm <- meter_start()  # CPU seconds of the fit, as for the competitors (competitors.R)
      t_bm <- elapsed()
      m <- fit_bart(X, y, seed)
      invisible(bart_machine_get_posterior(m, X_test))
      secs_bm <- elapsed() - t_bm
      met_bm <- meter_stop(meter0_bm)
      pred <- predict(m, X_test)
      ci <- calc_credible_intervals(m, X_test)
      pi <- calc_prediction_intervals(m, X_test)
      lm_pred <- lm_predict(X, y, X_test)
      rf_pred <- predict(randomForest(X, y), X_test)
      ranger_pred <- predict(ranger_fit(X, y, seed), X_test)$predictions
      ranger_int <- ranger_ci(X, y, X_test, seed)
      rmse <- function(a) sqrt(mean((a - f_test)^2))
      covered <- y_test >= pi[, 1] & y_test <= pi[, 2]
      metrics <- list(
        rmse_f = rmse(pred), rel_rmse_lm = rmse(pred) / rmse(lm_pred), rel_rmse_rf = rmse(pred) / rmse(rf_pred),
        rel_rmse_ranger = rmse(pred) / rmse(ranger_pred),
        cov_ci_f = mean(f_test >= ci[, 1] & f_test <= ci[, 2]), cov_pi_y = mean(covered),
        width_ci = mean(ci[, 2] - ci[, 1]), width_pi = mean(pi[, 2] - pi[, 1]),
        cov_ci_f_ranger = mean(f_test >= ranger_int[, 1] & f_test <= ranger_int[, 2], na.rm = TRUE),
        width_ci_ranger = mean(ranger_int[, 2] - ranger_int[, 1], na.rm = TRUE), secs_bartmachine = secs_bm,
        cpu_bartmachine = met_bm$cpu)
      metrics <- c(metrics, bartmachine_sizes(m), convergence_metrics(m), bartMachine_test_convergence(m, X_test))
      if (is.function(dgp$sd)) {
        # coverage where the true noise is low / middling / high; a single sigma over-covers the first, under-covers the last
        tercile <- cut(sd_test, quantile(sd_test, c(0, 1/3, 2/3, 1)), include.lowest = TRUE, labels = c("low", "mid", "high"))
        for (lvl in levels(tercile)) metrics[[paste0("cov_pi_y_", lvl)]] <- mean(covered[tercile == lvl])
      }
      record(regression_setting, n, r, metrics)
      # peak memory (competitors.R's mem_probe, a fresh process per fit): first replicate only, every package alike
      probe <- run_comp && r == 1
      if (probe) record(regression_setting, n, r,
        probe_metrics(mem_probe("bartMachine", X, y, X_test, seed, "regression", cores), "bartmachine"))
      if (run_comp) record(regression_setting, n, r, competitor_regression(X, y, X_test, y_test, seed, cores, rmse(pred),
        truth = f_test, packages = competitors_here, probe = probe))
      rm(m)
    }
    if (sim_part == "regression") { gc(verbose = FALSE); next }

    # classification: P(y = 1 | x) is a logistic function of the standardised f, balanced and ~7% positives
    z <- function(v) (v - mean(f)) / sd(f)
    shift_imbalanced <- uniroot(function(b) mean(plogis(2 * z(f) + b)) - 0.07, c(-30, 5))$root
    for (setting in c("classification", "classification-imbalanced")) {
      # labels from their own seed, so they don't depend on which fits ran before (regression, competitors, a split shard)
      set.seed(seed + if (setting == "classification") 50000L else 60000L)
      b <- if (setting == "classification") 0 else shift_imbalanced
      p_true <- plogis(2 * z(f) + b); p_true_test <- plogis(2 * z(f_test) + b)
      yc <- factor(rbinom(n, 1, p_true), levels = 0:1); yc_test <- rbinom(n_test, 1, p_true_test)
      if (length(unique(yc)) < 2) next  # a training sample with one class cannot be fit
      meter0_bm <- meter_start()  # CPU seconds of the fit, as for the competitors (competitors.R)
      t_bm <- elapsed()
      mc <- fit_bart(X, yc, seed)
      p_bm <- prob_of_one(mc, X_test)
      secs_bm <- elapsed() - t_bm
      met_bm <- meter_stop(meter0_bm)
      ci_p <- ci_of_prob_of_one(mc, X_test)
      record(setting, n, r, list(cov_ci_p = mean(p_true_test >= ci_p[, 1] & p_true_test <= ci_p[, 2]),
        width_ci_p = mean(ci_p[, 2] - ci_p[, 1])))
      record(setting, n, r, c(classification_metrics(p_bm, yc_test, mean(yc == "1"), p_true_test,
        ranger_prob_of_one(X, yc, X_test, seed)), secs_bartmachine = secs_bm, cpu_bartmachine = met_bm$cpu,
        bartmachine_sizes(mc), convergence_metrics(mc),
        bartMachine_test_convergence(mc, X_test)))
      probe <- run_comp && r == 1
      if (probe) record(setting, n, r, probe_metrics(mem_probe("bartMachine", X, yc, X_test, seed, "classification", cores),
        "bartmachine"))
      if (run_comp) record(setting, n, r, competitor_classification(X, as.integer(yc == "1"), X_test, yc_test, seed, cores,
        packages = competitors_here, p_true = p_true_test, probe = probe))
      rm(mc)
    }
    gc(verbose = FALSE)
  }
}

# ---- approximate SBC: f drawn from the BART tree prior ---------------------------------------------------
draw_prior_tree <- function(X, alpha = 0.95, beta = 2, sigma_mu) {
  out <- numeric(nrow(X))
  grow <- function(idx, depth) {
    splittable <- which(vapply(X[idx, , drop = FALSE], function(col) length(unique(col)) > 1, logical(1)))
    if (length(splittable) > 0 && runif(1) < alpha * (1 + depth)^(-beta)) {
      j <- splittable[sample.int(length(splittable), 1)]
      vals <- sort(unique(X[idx, j]))
      split <- vals[sample.int(length(vals) - 1, 1)]
      grow(idx[X[idx, j] <= split], depth + 1)
      grow(idx[X[idx, j] > split], depth + 1)
    } else {
      out[idx] <<- rnorm(1, 0, sigma_mu)
    }
  }
  grow(seq_len(nrow(X)), 0)
  out
}

run_sbc <- function() {
  L <- 99  # thinned posterior draws per point; ranks take values 0..L
  p <- 10L
  for (r in seq_len(reps)) {
    set.seed(500000L + r)
    n <- 250L; n_test <- 50L
    X_all <- uniform_X(n + n_test, p)
    # bartMachine's prior on the rescaled response: leaf sd 0.5 / (k sqrt(m)), k = 2
    sigma_mu <- 0.5 / (2 * sqrt(NUM_TREES))
    f_all <- Reduce(`+`, lapply(seq_len(NUM_TREES), function(t) draw_prior_tree(X_all, sigma_mu = sigma_mu)))
    sigma <- sd(f_all) * runif(1, 0.2, 1)
    X <- X_all[seq_len(n), ]; X_test <- X_all[n + seq_len(n_test), ]
    y <- f_all[seq_len(n)] + rnorm(n, sd = sigma)
    m <- fit_bart(X, y, 500000L + r)
    draws <- bart_machine_get_posterior(m, X_test)$y_hat_posterior_samples
    draws <- draws[, round(seq(1, ncol(draws), length.out = L)), drop = FALSE]
    f_test <- f_all[n + seq_len(n_test)]
    ranks <- rowSums(draws < f_test)
    record("prior-trees", n, r, setNames(as.list(ranks), rep("rank_f", length(ranks))))
    rm(m); gc(verbose = FALSE)
  }
}

# ---- real benchmark datasets ------------------------------------------------------------------------------
source(file.path(datasets_dir, "download_data.R"))  # ensure_datasets(): some data sets are downloaded when they are needed
read_regression <- function(name) {
  ensure_datasets(name, datasets_dir)
  d <- read.csv(file.path(datasets_dir, paste0(name, ".csv")), check.names = TRUE)
  d <- d[complete.cases(d), ]
  # levels from the whole dataset, so a rare level missing from a training fold doesn't break lm / randomForest
  d[] <- lapply(d, function(col) if (is.character(col)) factor(col) else col)
  list(X = d[, -ncol(d), drop = FALSE], y = d[[ncol(d)]])
}

# The baselines' design for data with missing values: factors dummy-coded over the whole dataset (as for complete
# data), keeping missing values (a missing factor value is missing in all its dummies); all-numeric X is unchanged
missing_design <- function(X) {
  if (all(vapply(X, is.numeric, logical(1)))) return(X)
  old <- options(na.action = "na.pass"); on.exit(options(old))
  mm <- as.data.frame(model.matrix(~ ., data = X))[, -1, drop = FALSE]
  names(mm) <- make.names(names(mm), unique = TRUE)
  mm
}

# Mean imputation from the training rows, for the baselines on data with missing values
impute_means <- function(X_train, X_new) {
  mu <- colMeans(X_train, na.rm = TRUE)
  fill <- function(X) { for (j in seq_along(X)) X[is.na(X[[j]]), j] <- mu[j]; X }
  list(train = fill(X_train), new = fill(X_new))
}

cv_regression <- function(name, X, y, use_missing_data = FALSE) {
  # (data without factors are their own design, and thousands of columns are too many for a formula)
  # lm and the forests get a dummy-encoded design built from the whole dataset (lm drops factor levels missing from
  # a training fold and then cannot predict them); bartMachine dummifies X itself
  X_mm <- if (use_missing_data) missing_design(X) else if (all(vapply(X, is.numeric, NA))) X else {
    mm <- as.data.frame(model.matrix(~ ., data = X))[, -1, drop = FALSE]
    names(mm) <- make.names(names(mm), unique = TRUE)
    mm
  }
  set.seed(700000L)
  fold <- sample(rep_len(seq_len(FOLDS), length(y)))
  for (k in seq_len(FOLDS)) {
    if (cv_shard && k > competitor_folds) next
    tr <- fold != k
    base <- if (use_missing_data) impute_means(X_mm[tr, , drop = FALSE], X_mm[!tr, , drop = FALSE])
      else list(train = X_mm[tr, , drop = FALSE], new = X_mm[!tr, , drop = FALSE])
    # With missing data, every comparison uses bartMachine on the same mean-imputed design the other methods get
    # (none of them handles missing values); bartMachine's own missing-data handling is measured separately below
    X_bm_tr <- if (use_missing_data) base$train else X[tr, , drop = FALSE]
    X_bm_te <- if (use_missing_data) base$new else X[!tr, , drop = FALSE]
    meter0_bm <- meter_start()  # CPU seconds of the fit, as for the competitors (competitors.R)
    t_bm <- elapsed()  # fit plus one set of test-set posterior draws, as the competitors are timed
    m <- fit_bart(X_bm_tr, y[tr], 700000L + k)
    invisible(bart_machine_get_posterior(m, X_bm_te))
    secs_bm <- elapsed() - t_bm
    met_bm <- meter_stop(meter0_bm)
    pred <- predict(m, X_bm_te); pi <- calc_prediction_intervals(m, X_bm_te)
    lm_pred <- lm_predict(base$train, y[tr], base$new)
    rf_pred <- predict(randomForest(base$train, y[tr]), base$new)
    ranger_pred <- predict(ranger_fit(base$train, y[tr], 700000L + k), base$new)$predictions
    rmse <- function(a) sqrt(mean((a - y[!tr])^2))
    metrics <- list(rel_rmse_lm = rmse(pred) / rmse(lm_pred), rel_rmse_rf = rmse(pred) / rmse(rf_pred),
      rel_rmse_ranger = rmse(pred) / rmse(ranger_pred), cov_pi_y = mean(y[!tr] >= pi[, 1] & y[!tr] <= pi[, 2]),
      secs_bartmachine = secs_bm, cpu_bartmachine = met_bm$cpu)
    metrics <- c(metrics, bartmachine_sizes(m), convergence_metrics(m), bartMachine_test_convergence(m, X_bm_te))
    if (use_missing_data) {
      # the value of bartMachine's missing-data handling: the same model fit on the raw data with use_missing_data
      # = TRUE, against its fit on the imputed data (below 1 = the handling helps)
      m_na <- fit_bart(X[tr, , drop = FALSE], y[tr], 700000L + k, use_missing_data = TRUE)
      pi_na <- calc_prediction_intervals(m_na, X[!tr, , drop = FALSE])
      metrics$rel_rmse_missing_handling <- rmse(predict(m_na, X[!tr, , drop = FALSE])) / rmse(pred)
      metrics$cov_pi_y_missing_handling <- mean(y[!tr] >= pi_na[, 1] & y[!tr] <= pi_na[, 2])
      rm(m_na)
      # a second variant: also the missingness dummies (use_missing_data_dummies_as_covars = TRUE, the setting of the
      # missing-data paper), which can help when whether a value is missing carries information (MNAR)
      m_dum <- fit_bart(X[tr, , drop = FALSE], y[tr], 700000L + k, use_missing_data = TRUE,
        use_missing_data_dummies_as_covars = TRUE)
      pi_dum <- calc_prediction_intervals(m_dum, X[!tr, , drop = FALSE])
      metrics$rel_rmse_missing_handling_dummies <- rmse(predict(m_dum, X[!tr, , drop = FALSE])) / rmse(pred)
      metrics$cov_pi_y_missing_handling_dummies <- mean(y[!tr] >= pi_dum[, 1] & y[!tr] <= pi_dum[, 2])
      rm(m_dum)
    }
    record(name, length(y), k, metrics)
    # competitors get the baselines' design (dummy-coded, training-mean imputed)
    if (length(competitors_here) && k <= competitor_folds) record(name, length(y), k, competitor_regression(base$train, y[tr], base$new, y[!tr],
      700000L + k, cores, rmse(pred), packages = competitors_here))
    rm(m); gc(verbose = FALSE)
  }
}

cv_classification <- function(name, X, y, use_missing_data = FALSE) {
  X_mm <- if (use_missing_data) missing_design(X) else X
  set.seed(800000L)
  fold <- sample(rep_len(seq_len(FOLDS), length(y)))
  for (k in seq_len(FOLDS)) {
    if (cv_shard && k > competitor_folds) next
    tr <- fold != k
    # with missing data every method, bartMachine included, gets the training-fold mean-imputed design (as in
    # cv_regression); bartMachine's own handling is measured separately below
    base <- if (use_missing_data) impute_means(X_mm[tr, , drop = FALSE], X_mm[!tr, , drop = FALSE])
      else list(train = X[tr, , drop = FALSE], new = X[!tr, , drop = FALSE])
    y01_te <- as.integer(y[!tr] == "1")
    meter0_bm <- meter_start()  # CPU seconds of the fit, as for the competitors (competitors.R)
    t_bm <- elapsed()
    m <- fit_bart(base$train, y[tr], 800000L + k)
    p_bm <- prob_of_one(m, base$new)
    secs_bm <- elapsed() - t_bm
    met_bm <- meter_stop(meter0_bm)
    metrics <- c(classification_metrics(p_bm, y01_te, mean(y[tr] == "1"),
      p_ranger = ranger_prob_of_one(base$train, y[tr], base$new, 800000L + k)), secs_bartmachine = secs_bm,
      cpu_bartmachine = met_bm$cpu,
        bartmachine_sizes(m),
      convergence_metrics(m), bartMachine_test_convergence(m, base$new))
    if (use_missing_data) {
      # bartMachine with use_missing_data = TRUE on the raw data against its fit on the imputed data (below 1 = the
      # handling helps)
      m_na <- fit_bart(X[tr, , drop = FALSE], y[tr], 800000L + k, use_missing_data = TRUE)
      m_hand <- classification_metrics(prob_of_one(m_na, X[!tr, , drop = FALSE]), y01_te, mean(y[tr] == "1"))
      metrics$rel_brier_missing_handling <- m_hand$brier / metrics$brier
      metrics$rel_log_loss_missing_handling <- m_hand$log_loss / metrics$log_loss
      rm(m_na)
      # the second variant, with the missingness dummies (see cv_regression)
      m_dum <- fit_bart(X[tr, , drop = FALSE], y[tr], 800000L + k, use_missing_data = TRUE,
        use_missing_data_dummies_as_covars = TRUE)
      m_hand_dum <- classification_metrics(prob_of_one(m_dum, X[!tr, , drop = FALSE]), y01_te, mean(y[tr] == "1"))
      metrics$rel_brier_missing_handling_dummies <- m_hand_dum$brier / metrics$brier
      metrics$rel_log_loss_missing_handling_dummies <- m_hand_dum$log_loss / metrics$log_loss
      rm(m_dum)
    }
    record(name, length(y), k, metrics)
    if (length(competitors_here) && k <= competitor_folds) record(name, length(y), k, competitor_classification(base$train,
      as.integer(y[tr] == "1"), base$new, y01_te, 800000L + k, cores,
      packages = competitors_here))
    rm(m); gc(verbose = FALSE)
  }
}

# A failure on one dataset (e.g. out of memory) is recorded and the shard carries on
guarded <- function(name, expr) {
  tryCatch(expr, error = function(e) {
    message(sprintf("%s failed: %s", name, conditionMessage(e)))
    record(name, NA, 0L, list(error = 1))
  })
}

bench_regression <- function(names) {
  for (name in names) guarded(name, { d <- read_regression(name); cv_regression(name, d$X, d$y) })
}

bench_classification <- function(names) {
  for (name in names) guarded(name, {
    d <- read.csv(file.path(datasets_dir, paste0(name, ".csv")), header = FALSE)
    y <- factor(d[[ncol(d)]]); levels(y) <- c("0", "1")
    cv_classification(name, d[, -ncol(d), drop = FALSE], y)
  })
}

# Synthetic missingness in the listed predictors of a complete dataset. Each value is removed independently with
# probability p_miss; the mechanisms other than MCAR put a logistic centred on 20% on a score:
#   MCAR       0.2
#   MAR        r_boston only: higher in high-crime, older-housing tracts (both observed covariates),
#              logit(0.2) + 1.5 (z(log(1 + CRIM)) + z(AGE))
#   MNAR_self  self-masking: logit(0.2) + 1.5 s(the value itself), so high values go missing most
#   MNAR_y     by the response: logit(0.2) + 1.5 s(y), the same score for every listed predictor
# z() standardises; s() is the normal score of the rank, so that skewed predictors (age in r_concretedata) get the same
# spread of p_miss as the others. Shares of the listed predictors' values removed (all predictors' cells in brackets):
# r_boston (n 506, p 17) MCAR 21% (3.7%), MAR 33% (5.8%), MNAR_self 28% (4.9%), MNAR_y 26% (4.6%); r_concretedata
# (n 1030, p 8) MNAR_self 26% (9.9%); r_ozone (n 330, p 8) MNAR_self 26% (9.6%). One seed per dataset, so each dataset's missingness doesn't depend on the others.
MISSING_SYNTHETIC <- list(
  r_boston_MCAR            = list(data = "r_boston", vars = c("RM", "LSTAT", "NOX"), mechanism = "MCAR", seed = 910000L),
  r_boston_MAR             = list(data = "r_boston", vars = c("RM", "LSTAT", "NOX"), mechanism = "MAR", seed = 920000L),
  r_boston_MNAR_self       = list(data = "r_boston", vars = c("RM", "LSTAT", "NOX"), mechanism = "MNAR_self", seed = 921000L),
  r_boston_MNAR_y          = list(data = "r_boston", vars = c("RM", "LSTAT", "NOX"), mechanism = "MNAR_y", seed = 922000L),
  # the three most important predictors by randomForest permutation importance: age, cement, water
  r_concretedata_MNAR_self = list(data = "r_concretedata", vars = c("x_8", "x_1", "x_4"), mechanism = "MNAR_self", seed = 923000L),
  # among the most important (ibt is left complete: it nearly duplicates temp)
  r_ozone_MNAR_self        = list(data = "r_ozone", vars = c("temp", "dpg", "ibh"), mechanism = "MNAR_self", seed = 924000L)
)

add_missingness <- function(X, y, vars, mechanism, seed) {
  set.seed(seed)
  s <- function(v) qnorm((rank(v) - 0.5) / length(v))
  for (v in vars) {
    p_miss <- switch(mechanism,
      MCAR = rep(0.2, nrow(X)),
      MAR = plogis(qlogis(0.2) + 1.5 * as.numeric(scale(log1p(X$CRIM)) + scale(X$AGE))),
      MNAR_self = plogis(qlogis(0.2) + 1.5 * s(X[[v]])),
      MNAR_y = plogis(qlogis(0.2) + 1.5 * s(y)),
      stop("unknown missingness mechanism: ", mechanism))
    X[runif(nrow(X)) < p_miss, v] <- NA
  }
  X
}

# Datasets with real missing values, all from packages every study run already has (R's base and recommended
# packages, and randomForest, which the study loads anyway), so nothing is downloaded. Missing responses are dropped.
#   r_airquality  datasets::airquality, daily New York air quality May-September 1973; n 153, p 5 (Ozone, Solar.R,
#                 Wind, Month, Day), y = Temp. 5.8% of cells missing, in 27.5% of rows (Ozone 37, Solar.R 7)
#   r_pbc         survival::pbc, Mayo Clinic primary biliary cirrhosis; n 418, p 16, y = log(bili) (id, time and
#                 status, the follow-up outcomes, are dropped). 15.4% of cells missing, in 34.0% of rows: the 106
#                 patients outside the randomised trial lack trt, ascites, hepato, spiders, copper, alk.phos, ast
#                 (and most chol, trig); one factor (sex)
#   r_imports85   randomForest::imports85, the UCI 1985 automobile data; n 201 (4 cars without a price dropped), p 25
#                 (10 factors), y = log(price). 1.0% of cells missing, in 20.9% of rows (normalizedLosses 37, bore
#                 and stroke 4, numOfDoors, horsepower and peakRpm 2)
#   c_pima_tr2    MASS::Pima.tr2, diabetes in Pima Indian women; n 300 (106 positive), p 7, y = type. 5.4% of cells
#                 missing, in 33.3% of rows (skin 98, bp 13, bmi 3)
read_real_missing <- function(name) {
  switch(name,
    r_airquality = list(X = datasets::airquality[, c("Ozone", "Solar.R", "Wind", "Month", "Day")],
      y = datasets::airquality$Temp),
    r_pbc = {
      d <- survival::pbc
      list(X = d[, setdiff(names(d), c("id", "time", "status", "bili"))], y = log(d$bili))
    },
    r_imports85 = {
      e <- new.env()
      utils::data("imports85", package = "randomForest", envir = e)
      d <- e$imports85[!is.na(e$imports85$price), ]
      list(X = d[, names(d) != "price"], y = log(d$price))
    },
    c_pima_tr2 = {
      d <- MASS::Pima.tr2
      list(X = d[, names(d) != "type"], y = factor(as.integer(d$type == "Yes"), levels = 0:1))
    },
    stop("unknown dataset: ", name))
}

bench_missing <- function() {
  for (name in names(MISSING_SYNTHETIC)) guarded(name, {
    spec <- MISSING_SYNTHETIC[[name]]
    d <- read_regression(spec$data)
    X <- add_missingness(d$X, d$y, spec$vars, spec$mechanism, spec$seed)
    cv_regression(name, X, d$y, use_missing_data = TRUE)
  })
  for (name in c("r_airquality", "r_pbc", "r_imports85")) guarded(name, {
    d <- read_real_missing(name)
    cv_regression(name, d$X, d$y, use_missing_data = TRUE)
  })
  guarded("c_pima_tr2", {
    d <- read_real_missing("c_pima_tr2")
    cv_classification("c_pima_tr2", d$X, d$y, use_missing_data = TRUE)
  })
}

bench_letters <- function() {
  d <- read.csv(file.path(datasets_dir, "c_letterrecognition.csv"), header = FALSE)
  set.seed(930000L)
  d <- d[sample.int(nrow(d), 2000L), ]
  X <- d[, -ncol(d), drop = FALSE]
  for (letter in c(0L, 4L, 12L, 25L)) {  # A, E, M, Z
    name <- paste0("c_letter_", LETTERS[letter + 1], "_vs_rest")
    guarded(name, cv_classification(name, X, factor(as.integer(d[[ncol(d)]] == letter), levels = 0:1)))
  }
}

# ---- external collections: OpenML-CTR23 (regression) and PMLB (binary classification) ----------------------
# Downloaded at run time, each collection split over 4 shards (component bench-ctr23-1..4, bench-pmlb-1..4).
# Each dataset is capped at EXTERNAL_MAX_N rows; missing values are mean- (numeric) or "missing"-level (factor)
# imputed over the whole dataset, and factors are capped at 30 levels (the rest pooled into "other") so that
# randomForest can fit them. These collections measure accuracy and calibration, not missing-data handling.
EXTERNAL_MAX_N <- 3000L
EXTERNAL_SHARDS <- 4L
CTR23_STUDY <- 353L  # https://www.openml.org/search?type=study&study_type=task&id=353
PMLB_RAW <- "https://raw.githubusercontent.com/EpistasisLab/pmlb/master"
PMLB_DATA <- "https://github.com/EpistasisLab/pmlb/raw/master/datasets"

with_retries <- function(expr, tries = 3) {
  for (i in seq_len(tries)) {
    out <- tryCatch(expr, error = function(e) e)
    if (!inherits(out, "error")) return(out)
    if (i < tries) Sys.sleep(5 * i)
  }
  stop(out)
}

download_to_temp <- function(url, ext) {
  f <- tempfile(fileext = ext)
  with_retries(utils::download.file(url, f, mode = "wb", quiet = TRUE))
  f
}

# foreign::read.arff knows numeric, real, string, date and nominal but not the ARFF type "integer" (it stops with
# "Invalid type specification", e.g. CTR23's Moneyball), so read integer attributes as numeric.
read_arff <- function(path) {
  lines <- readLines(path, warn = FALSE)
  header <- seq_len(grep("^[[:space:]]*@(?i)data", lines, perl = TRUE)[1L])
  attr_lines <- header[grepl("^[[:space:]]*@(?i)attribute", lines[header], perl = TRUE)]
  lines[attr_lines] <- sub("(?i)[[:space:]]+integer[[:space:]]*$", " NUMERIC", lines[attr_lines], perl = TRUE)
  # nor does it know quotes and percent signs with a backslash, as in 'Dinki\'s'
  lines <- gsub("\\%", "%", gsub("\\'", "", lines, fixed = TRUE), fixed = TRUE)
  con <- textConnection(lines)
  on.exit(close(con))
  foreign::read.arff(con)
}

clean_external <- function(X, y, seed) {
  keep <- !is.na(y)
  X <- X[keep, , drop = FALSE]; y <- y[keep]
  if (length(y) > EXTERNAL_MAX_N) {
    set.seed(seed)
    idx <- sample.int(length(y), EXTERNAL_MAX_N)
    X <- X[idx, , drop = FALSE]; y <- y[idx]
  }
  X[] <- lapply(X, function(col) {
    if (is.character(col) || is.logical(col)) col <- factor(col)
    if (is.factor(col)) {
      col <- addNA(droplevels(col), ifany = TRUE)
      levels(col)[is.na(levels(col))] <- "missing"
      if (nlevels(col) > 30) {
        top <- names(sort(table(col), decreasing = TRUE))[1:29]
        col <- factor(ifelse(col %in% top, as.character(col), "other"))
      }
      col
    } else {
      col[is.na(col)] <- mean(col, na.rm = TRUE)
      col
    }
  })
  X <- X[, vapply(X, function(col) length(unique(col)) > 1, logical(1)), drop = FALSE]  # drop constant columns
  names(X) <- make.names(names(X), unique = TRUE)
  list(X = X, y = y)
}

shard_of <- function(items) {
  k <- as.integer(sub(".*-", "", component))
  items <- items[(seq_along(items) - 1L) %% EXTERNAL_SHARDS == k - 1L]
  max_datasets <- as.integer(Sys.getenv("BART_STUDY_MAX_DATASETS", "0"))  # smoke tests only
  if (max_datasets > 0) head(items, max_datasets) else items
}

# OpenML's answer about a study, task or data set ("data"); now and then the server sends a page that is not JSON
openml <- function(what, id) with_retries(jsonlite::fromJSON(sprintf("https://www.openml.org/api/v1/json/%s/%s", what, id)))

# The data set and the response of a task. Since December 2026 each input of a task is XML in a text (value); before, task$input
# was a data frame whose data_set column is itself a data frame. Anything else is an error, not a wrong data set.
openml_source <- function(task) {
  at <- which(task$input$name == "source_data")
  fields <- c("data_set_id", "target_feature")
  out <- if (!is.null(task$input$data_set)) lapply(task$input$data_set[at, fields], as.character) else
    sapply(fields, function(f) {
      found <- regmatches(task$input$value[at], regexec(sprintf("<oml:%s>([^<]*)</oml:%s>", f, f), task$input$value[at]))
      text <- if (length(found) == 1L) found[[1L]][2L] else NA_character_
      for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&"))) text <- gsub(e[1L], e[2L], text, fixed = TRUE)
      trimws(text)
    }, simplify = FALSE)
  if (!all(lengths(out) == 1L) || anyNA(out) || !all(nzchar(unlist(out)))) stop("OpenML's description of task ", task$task_id, " has an unknown format")
  out
}

# A task of OpenML-CTR23, cleaned: the predictors X, the response y and the name
read_ctr23 <- function(task_id) {
  source <- openml_source(openml("task", task_id)$task)
  desc <- openml("data", source$data_set_id)$data_set_description
  d <- read_arff(download_to_temp(desc$url, ".arff"))
  target <- source$target_feature
  if (!target %in% names(d)) stop("no column ", target, " in ", desc$name)
  d <- d[, setdiff(names(d), c(desc$ignore_attribute, desc$row_id_attribute)), drop = FALSE]
  c(clean_external(d[, setdiff(names(d), target), drop = FALSE], as.numeric(d[[target]]), 940000L + task_id), name = paste0("ctr23_", desc$name))
}

bench_ctr23 <- function() {
  study <- openml("study", CTR23_STUDY)$study
  for (task_id in shard_of(sort(as.integer(study$tasks$task_id)))) {
    guarded(paste0("ctr23_task_", task_id), {
      d <- read_ctr23(task_id)
      guarded(d$name, cv_regression(d$name, d$X, d$y))
    })
  }
}

bench_pmlb <- function() {
  stats <- utils::read.delim(download_to_temp(file.path(PMLB_RAW, "pmlb", "all_summary_stats.tsv"), ".tsv"))
  chosen <- subset(stats, task == "classification" & n_classes == 2 & n_instances >= 100 & n_instances <= 5000 &
    n_features <= 100 & !startsWith(dataset, "_deprecated"))
  for (ds in shard_of(sort(chosen$dataset))) {
    name <- paste0("pmlb_", ds)
    guarded(name, {
      d <- utils::read.delim(gzfile(download_to_temp(sprintf("%s/%s/%s.tsv.gz", PMLB_DATA, ds, ds), ".tsv.gz")))
      y_raw <- d$target
      cleaned <- clean_external(d[, setdiff(names(d), "target"), drop = FALSE], y_raw, 950000L + match(ds, chosen$dataset))
      y <- factor(as.integer(cleaned$y == sort(unique(cleaned$y))[2]), levels = 0:1)
      cv_classification(name, cleaned$X, y)
    })
  }
}

t0 <- Sys.time()
switch(component,
  "sbc"           = run_sbc(),
  "bench-small"   = {
    bench_regression(c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary",
      "r_triazine", "r_ankara"))
    bench_classification(c("c_breastcancer", "c_ionosphere"))
  },
  "bench-large"   = bench_regression(c("r_compactiv", "r_pole")),
  "bench-highdim" = bench_regression(c("r_friedman_hd", "r_treemodel_high_p")),
  "bench-missing" = bench_missing(),
  "bench-letters" = bench_letters(),
  "sim-multiclass" = run_sim_multiclass(),
  "bench-multiclass" = run_bench_multiclass(),
  "bench-multiclass-letters" = run_bench_multiclass_letters(),
  if (run_multiclass_shard(component)) invisible(NULL)
  else if (startsWith(component, "bench-ctr23-")) bench_ctr23()
  else if (startsWith(component, "bench-pmlb-")) bench_pmlb()
  else if (startsWith(component, "bench-tabarena-")) bench_tabarena()
  else if (startsWith(component, "bench-genes-")) bench_genes()
  else if (component %in% SAMPLER_COMPONENTS) run_sampler_component(component)
  else if (component %in% names(dgps)) run_simulation(dgps[[component]])
  else if (component %in% names(WRAPPER_COMPONENTS)) WRAPPER_COMPONENTS[[component]]() else stop("unknown --component: ", component)
)
results <- do.call(rbind, rows)
write.csv(results, out, row.names = FALSE)
cat(sprintf("%s: %d rows in %.1f min -> %s\n", component, nrow(results), as.numeric(difftime(Sys.time(), t0, units = "mins")), out))
