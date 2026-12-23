#!/usr/bin/env Rscript
# Depth-decaying tree prior study: Chipman et al.'s split probability alpha (1 + d)^-beta vs the exponentially
# decaying alpha * gamma^d of Rockova & Saha (2019) / Jeong & Rockova (2023).
#
# Usage: Rscript study.R <task_id> <out_dir>    one task = one data set (a simulation replicate or a real-data split),
#                                               fit by every arm with the same seed (paired); each arm's result is
#                                               written to its own file at once and skipped when it exists (resumable)
#        Rscript study.R NA order               prints the task ids in run order (tiers, then replicate)
# The DGPs and the classification construction are those of calibration/run_study.R.
options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector"))
args <- commandArgs(TRUE)
task_id <- suppressWarnings(as.integer(args[1])); out_dir <- args[2]
W <- "/home/kapelner/workspace/bartMachine/.agent_work/depth_prior"

ARMS <- list(
  cgm      = list(tree_prior = "cgm", alpha = 0.95, depth_decay = 0.5),          # the default (beta = 2)
  exp95_50 = list(tree_prior = "exponential", alpha = 0.95, depth_decay = 0.5),  # R&S boundary gamma = 1/2
  exp95_25 = list(tree_prior = "exponential", alpha = 0.95, depth_decay = 0.25), # = CGM at d = 0, 1, faster after
  exp30_30 = list(tree_prior = "exponential", alpha = 0.3, depth_decay = 0.3),   # Jeong & Rockova's nu^(d+1), nu = 0.3
  cgm30    = list(tree_prior = "cgm", alpha = 0.3, beta = 2)                     # control: J&R's CGM comparator (same root
)                                                                                 # split probability as exp30_30)
friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
uniform_X <- function(n, p) data.frame(matrix(runif(n * p), n))
t3_noise <- function(n) rt(n, df = 3) / sqrt(3)
dgps <- list(
  "sim-friedman"  = list(f = friedman, sd = 1),
  "sim-linear"    = list(f = function(X) 3 * X[, 1] - 2 * X[, 2] + X[, 3] + 0.5 * X[, 4], sd = 0.5),
  "sim-step"      = list(f = function(X) 4 * (X[, 1] > 0.5) + 3 * (X[, 2] > 0.3) * (X[, 3] < 0.7) - 2 * (X[, 4] > 0.8), sd = 1),
  "sim-sparse"    = list(f = function(X) 5 * X[, 1] * X[, 2] + 3 * cos(2 * pi * X[, 3]), sd = 0.5),
  "sim-highdim"   = list(f = friedman, sd = 1, p = 300),
  "sim-heavytail" = list(f = friedman, sd = 1, noise = t3_noise)
)
REAL_REG <- c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara")
REAL_CLS <- c("c_breastcancer", "c_ionosphere")
g <- function(...) expand.grid(..., stringsAsFactors = FALSE)
tasks <- rbind(
  # tier 1: the simulations most likely to show a difference
  g(tier = 1, kind = "sim", what = c("sim-friedman", "sim-sparse", "sim-highdim", "sim-linear"), n = c(250L, 1000L),
    rep = 1:20, m = 200L, setting = "regression"),
  # tier 2: real data, 8 random 70/30 splits
  g(tier = 2, kind = "real", what = c(REAL_REG, REAL_CLS), n = NA_integer_, rep = 1:8, m = 200L, setting = "real"),
  # tier 3: classification, the other simulations, 50 trees
  g(tier = 3, kind = "sim", what = "sim-friedman", n = c(250L, 1000L), rep = 1:15, m = 200L, setting = "classification"),
  g(tier = 3, kind = "sim", what = c("sim-step", "sim-heavytail"), n = c(250L, 1000L), rep = 1:15, m = 200L, setting = "regression"),
  g(tier = 3, kind = "sim", what = c("sim-friedman", "sim-sparse"), n = 1000L, rep = 1:10, m = 50L, setting = "regression"))
if (is.na(task_id)) {
  if (identical(out_dir, "order")) {
    # within the time budget: tier-1 replicates 1-8, then real data splits 1-4, then tier-1 replicates 9-20, then the
    # rest of tier 2, then tier 3
    phase <- ifelse(tasks$tier == 1, ifelse(tasks$rep <= 8, 1, 3), ifelse(tasks$tier == 2, ifelse(tasks$rep <= 4, 2, 4), 5))
    cat(order(phase, tasks$rep, -ifelse(is.na(tasks$n), 0, tasks$n)), sep = "\n")
  }
  else print(table(tasks$tier))
  quit(save = "no")
}
task <- tasks[task_id, ]
out_file <- function(a) file.path(out_dir, sprintf("task_%04d_%s.rds", task_id, a))
todo <- names(ARMS)[!file.exists(vapply(names(ARMS), out_file, ""))]
if (!length(todo)) quit(save = "no")
suppressPackageStartupMessages(library(bartMachine, lib.loc = file.path(W, "lib_new")))
set_bart_machine_num_cores(1, verbose = FALSE)
ns <- asNamespace("bartMachine")

fit_arm <- function(X, y, seed, arm) {
  do.call(bartMachine, c(list(X = X, y = y, num_trees = task$m, num_burn_in = 250, num_iterations_after_burn_in = 1000,
    seed = seed, verbose = FALSE, run_in_sample = FALSE), arm))
}
mh_rate <- function(mod) tryCatch(mean(unlist(ns$get_mh_acceptance_reject(mod)$a_r_after_burn_in)), error = function(e) NA_real_)
tstats <- function(mod) {
  d <- ns$get_tree_depths(mod); nn <- ns$get_tree_num_nodes_and_leaves(mod)
  list(depth = mean(d), max_depth = mean(apply(d, 1, max)), leaves = mean((nn + 1) / 2), stump_frac = mean(d == 0),
    mh_accept = mh_rate(mod))
}
prob_of_one <- function(model, X) {
  p_first <- predict(model, X, type = "prob", verbose = FALSE)
  if (model$y_levels[1] == "1") p_first else 1 - p_first
}
cls_metrics <- function(p, y01, p_true = NULL) {
  clip <- function(p) pmin(pmax(p, 1e-6), 1 - 1e-6)
  m <- list(brier = mean((p - y01)^2), log_loss = -mean(y01 * log(clip(p)) + (1 - y01) * log(1 - clip(p))))
  if (!is.null(p_true)) m$mae_p <- mean(abs(p - p_true))
  m
}
save_arm <- function(setting, a, metrics) {
  df <- data.frame(task = task_id, tier = task$tier, kind = task$kind, what = task$what, n = task$n, rep = task$rep,
    m = task$m, setting = setting, arm = a, metric = names(metrics), value = unname(unlist(metrics)), stringsAsFactors = FALSE)
  saveRDS(df, paste0(out_file(a), ".tmp")); file.rename(paste0(out_file(a), ".tmp"), out_file(a))
}
reg_eval <- function(setting, X, y, X_test, y_test, f_test, seed) {
  for (a in todo) {
    t0 <- proc.time()[["elapsed"]]
    mod <- fit_arm(X, y, seed, ARMS[[a]])
    invisible(bart_machine_get_posterior(mod, X_test))
    secs <- proc.time()[["elapsed"]] - t0
    pred <- predict(mod, X_test, verbose = FALSE)
    pi <- calc_prediction_intervals(mod, X_test)
    met <- list(rmse_y = sqrt(mean((pred - y_test)^2)), cov_pi_y = mean(y_test >= pi[, 1] & y_test <= pi[, 2]),
      width_pi = mean(pi[, 2] - pi[, 1]), sigma_hat = mean(sqrt(get_sigsqs(mod, verbose = FALSE))), secs = secs)
    if (!is.null(f_test)) {
      ci <- calc_credible_intervals(mod, X_test)
      met <- c(met, list(rmse_f = sqrt(mean((pred - f_test)^2)), cov_ci_f = mean(f_test >= ci[, 1] & f_test <= ci[, 2]),
        width_ci = mean(ci[, 2] - ci[, 1])))
    }
    save_arm(setting, a, c(met, tstats(mod)))
    rm(mod); gc(verbose = FALSE)
  }
}
cls_eval <- function(setting, X, yc, X_test, yc_test, seed, p_true_test = NULL) {
  for (a in todo) {
    t0 <- proc.time()[["elapsed"]]
    mod <- fit_arm(X, yc, seed, ARMS[[a]])
    p <- prob_of_one(mod, X_test)
    secs <- proc.time()[["elapsed"]] - t0
    save_arm(setting, a, c(cls_metrics(p, yc_test, p_true_test), secs = secs, tstats(mod)))
    rm(mod); gc(verbose = FALSE)
  }
}

if (task$kind == "sim") {
  dgp <- dgps[[task$what]]; n <- task$n; p <- if (is.null(dgp$p)) 10L else dgp$p
  noise <- if (is.null(dgp$noise)) rnorm else dgp$noise
  seed <- 100000L * match(task$what, names(dgps)) + 1000L * (n == 1000L) + 500L * (task$m == 50L) + task$rep
  set.seed(seed)
  X <- uniform_X(n, p); X_test <- uniform_X(500L, p)
  f <- dgp$f(X); f_test <- dgp$f(X_test)
  y <- f + dgp$sd * noise(n); y_test <- f_test + dgp$sd * noise(500L)
  if (task$setting == "regression") {
    reg_eval("regression", X, y, X_test, y_test, f_test, seed)
  } else {
    set.seed(seed + 50000L)
    z <- function(v) (v - mean(f)) / sd(f)
    p_true <- plogis(2 * z(f)); p_true_test <- plogis(2 * z(f_test))
    yc <- factor(rbinom(n, 1, p_true), levels = 0:1); yc_test <- rbinom(500L, 1, p_true_test)
    cls_eval("classification", X, yc, X_test, yc_test, seed, p_true_test)
  }
} else {
  seed <- 700000L + 1000L * match(task$what, c(REAL_REG, REAL_CLS)) + task$rep
  set.seed(seed)
  if (task$what %in% REAL_REG) {
    source(file.path(W, "datasets", "download_data.R"), local = TRUE); ensure_datasets(task$what, file.path(W, "datasets"))
    d <- read.csv(file.path(W, "datasets", paste0(task$what, ".csv")), check.names = TRUE)
    d <- d[complete.cases(d), ]
    d[] <- lapply(d, function(col) if (is.character(col)) factor(col) else col)
    X <- d[, -ncol(d), drop = FALSE]; y <- d[[ncol(d)]]
    te <- sample.int(nrow(d), round(0.3 * nrow(d)))
    reg_eval("real-regression", X[-te, , drop = FALSE], y[-te], X[te, , drop = FALSE], y[te], NULL, seed)
  } else {
    d <- read.csv(file.path(W, "datasets", paste0(task$what, ".csv")), header = FALSE)
    y <- factor(d[[ncol(d)]]); levels(y) <- c("0", "1"); X <- d[, -ncol(d), drop = FALSE]
    te <- sample.int(nrow(d), round(0.3 * nrow(d)))
    cls_eval("real-classification", X[-te, , drop = FALSE], y[-te], X[te, , drop = FALSE], as.integer(y[te] == "1"), seed)
  }
}
