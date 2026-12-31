# Shared by trajectory.R, screen.R and confirm.R: the arms (candidate default priors), the data of the calibration study and one fit with its metrics.
# The definitions of the calibration study (data-generating processes, missingness, cleaning of the downloaded data) are read from
# ../run_study.R, not copied: every top-level assignment named in STUDY_NAMES is evaluated here, and nothing of it is run.
suppressPackageStartupMessages(library(bartMachine))
suppressPackageStartupMessages(library(parallel))
WORKERS <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4"))  # the threads of the compute slot: that many R processes with one thread each

STUDY_NAMES <- c("friedman", "uniform_X", "correlated_X", "t3_noise", "dgps", "read_regression", "missing_design", "impute_means",
  "MISSING_SYNTHETIC", "add_missingness", "read_real_missing", "EXTERNAL_MAX_N", "with_retries", "download_to_temp", "read_arff", "clean_external",
  "CTR23_STUDY", "openml", "openml_source", "read_ctr23", "PMLB_RAW", "PMLB_DATA")
load_study_definitions <- function(root) {
  for (e in as.list(parse(file.path(root, "calibration", "run_study.R"))))
    if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% STUDY_NAMES) eval(e, globalenv())
  missing <- STUDY_NAMES[!vapply(STUDY_NAMES, exists, logical(1), envir = globalenv())]
  if (length(missing)) stop("not found in run_study.R: ", paste(missing, collapse = ", "))
}

# Every arm is today's default (50 trees, nu 3, q 0.9, k 2, all data values as split values, sparse = TRUE, and for binary classification a
# sampled k and 1,500 draws) with these arguments changed.
ARMS <- list(
  base        = list(),
  m200        = list(num_trees = 200),
  nu10        = list(nu = 10, q = 0.75),
  cuts100     = list(num_cuts = 100),
  cuts10      = list(num_cuts = 10),
  k3          = list(k = 3),
  nu10_cuts10 = list(nu = 10, q = 0.75, num_cuts = 10),
  m200_nu10   = list(num_trees = 200, nu = 10, q = 0.75),
  m200_cuts10 = list(num_trees = 200, num_cuts = 10),
  m200_a30    = list(num_trees = 200, alpha = 0.3))
# nu, q belong to sigma^2 and k = 3 to a fixed k: they change nothing, or something else, in binary classification
CLASS_ARMS <- c("base", "m200", "cuts100", "cuts10", "m200_cuts10", "m200_a30")

fit_arm <- function(X, y, arm, burn_in, seed, ...) {
  a <- list(X, y, num_burn_in = burn_in, seed = seed, verbose = FALSE, num_chains = 4, run_in_sample = FALSE)
  extra <- list(...)
  a[names(ARMS[[arm]])] <- ARMS[[arm]]
  a[names(extra)] <- extra
  do.call(bartMachine, a)
}
interval_score <- function(lo, hi, y, a = 0.05) mean((hi - lo) + 2 / a * (pmax(lo - y, 0) + pmax(y - hi, 0)))

# One fit and its test metrics. f_test is the true f (or P(y = 1 | x)) where it is known.
regression_metrics <- function(X, y, Xt, yt, ft, arm, burn_in, seed, thin = 1L) {
  t0 <- proc.time()[["elapsed"]]
  m <- fit_arm(X, y, arm, burn_in, seed, thin = thin)
  secs <- proc.time()[["elapsed"]] - t0
  yhat <- predict(m, Xt)
  pint <- calc_prediction_intervals(m, Xt)
  sig <- matrix(m$fit$kept_sigsqs, ncol = 4)
  out <- c(rmse_y = sqrt(mean((yhat - yt)^2)), cov_pi = mean(yt >= pint[, 1] & yt <= pint[, 2]), width_pi = mean(pint[, 2] - pint[, 1]),
    iscore_pi = interval_score(pint[, 1], pint[, 2], yt), sigsq = mean(sig), sigsq_chain_sd = sd(colMeans(sig)), secs = secs)
  if (!is.null(ft)) {
    ci <- calc_credible_intervals(m, Xt)
    out <- c(out, rmse_f = sqrt(mean((yhat - ft)^2)), cov_ci = mean(ft >= ci[, 1] & ft <= ci[, 2]), width_ci = mean(ci[, 2] - ci[, 1]))
  }
  out
}
classification_metrics <- function(X, y01, Xt, yt, pt, arm, burn_in, seed, thin = 1L) {
  t0 <- proc.time()[["elapsed"]]
  m <- fit_arm(X, factor(y01, levels = 0:1), arm, burn_in, seed, thin = thin)
  secs <- proc.time()[["elapsed"]] - t0
  first_is_one <- m$y_levels[1] == "1"
  p <- predict(m, Xt, type = "prob", verbose = FALSE); if (!first_is_one) p <- 1 - p
  pc <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  bins <- cut(p, seq(0, 1, by = 0.1), include.lowest = TRUE)
  # the scores of the constant prediction, the share of ones in the training data: the scale on which scores of real data sets are compared
  p0 <- min(max(mean(y01), 1e-6), 1 - 1e-6)
  out <- c(brier_const = mean((p0 - yt)^2), log_loss_const = -mean(yt * log(p0) + (1 - yt) * log(1 - p0)), brier = mean((p - yt)^2), log_loss = -mean(yt * log(pc) + (1 - yt) * log(1 - pc)),
    ece = sum(tapply(seq_along(yt), bins, function(i) length(i) * abs(mean(yt[i]) - mean(p[i]))), na.rm = TRUE) / length(yt), secs = secs)
  if (!is.null(pt)) {
    ci <- calc_credible_intervals(m, Xt); if (!first_is_one) ci <- 1 - ci[, 2:1]
    out <- c(out, mae_p = mean(abs(p - pt)), rmse_p = sqrt(mean((p - pt)^2)), cov_ci = mean(pt >= ci[, 1] & pt <= ci[, 2]), width_ci = mean(ci[, 2] - ci[, 1]))
  }
  out
}

# A simulated data set as in run_study.R's run_simulation(): regression, or a classification problem from the same f
simulate <- function(name, n, seed, n_test, setting = "regression") {
  dgp <- dgps[[name]]
  p <- if (is.null(dgp$p)) 10L else dgp$p
  gen_X <- if (is.null(dgp$gen_X)) uniform_X else dgp$gen_X
  noise <- if (is.null(dgp$noise)) rnorm else dgp$noise
  sd_of <- function(X) if (is.function(dgp$sd)) dgp$sd(X) else rep(dgp$sd, nrow(X))
  set.seed(seed)
  X <- gen_X(n, p); Xt <- gen_X(n_test, p)
  f <- dgp$f(X); ft <- dgp$f(Xt)
  y <- f + sd_of(X) * noise(n); yt <- ft + sd_of(Xt) * noise(n_test)
  if (setting == "regression") return(list(X = X, y = y, Xt = Xt, yt = yt, ft = ft))
  z <- function(v) (v - mean(f)) / sd(f)
  b <- if (setting == "classification") 0 else uniroot(function(b) mean(plogis(2 * z(f) + b)) - 0.07, c(-30, 5))$root
  set.seed(seed + 500000L * (1L + (setting == "classification")))
  p_true <- plogis(2 * z(f) + b); pt <- plogis(2 * z(ft) + b)
  list(X = X, y = rbinom(n, 1, p_true), Xt = Xt, yt = rbinom(n_test, 1, pt), ft = pt)
}

# Runs unit(u) for every element of units that has no result file yet, WORKERS at a time and in the order given, one file per unit. All arms of a data
# set belong to one unit, so they run in one go. After CHUNK_SECONDS (environment) no further unit is started, and the script exits with status 75
# if units are left: run_chunks.sh then releases the compute slot, waits and calls it again.
CHUNK_SECONDS <- as.numeric(Sys.getenv("CHUNK_SECONDS", "Inf"))
run_units <- function(units, unit, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  todo <- Filter(function(u) !file.exists(file.path(dir, paste0(u$id, ".csv"))), units)
  cat(length(units), "units,", length(todo), "to do,", WORKERS, "workers\n")
  if (!length(todo)) return(invisible())
  now <- function() proc.time()[["elapsed"]]
  t0 <- now()
  status <- mclapply(seq_along(todo), function(i) {
    if (now() - t0 > CHUNK_SECONDS) return("later")
    set_bart_machine_num_cores(1, verbose = FALSE)
    u <- todo[[i]]
    t1 <- now()
    ok <- tryCatch({
      d <- unit(u)
      tmp <- file.path(dir, paste0(u$id, ".part")); write.csv(d, tmp, row.names = FALSE); file.rename(tmp, file.path(dir, paste0(u$id, ".csv")))
      "ok"
    }, error = function(e) paste("FAILED", conditionMessage(e)))
    cat(sprintf("%6.0f s  %d/%d %s %s (%.0f s)\n", now() - t0, i, length(todo), u$id, ok, now() - t1))
    ok
  }, mc.cores = WORKERS, mc.preschedule = FALSE)
  is <- function(s) vapply(status, identical, logical(1), s)
  bad <- which(!is("ok") & !is("later"))
  if (length(bad)) { cat("failed units:\n"); for (i in bad) cat(" ", todo[[i]]$id, as.character(status[[i]]), "\n"); quit(status = 1) }
  if (any(is("later"))) quit(status = 75)
}
