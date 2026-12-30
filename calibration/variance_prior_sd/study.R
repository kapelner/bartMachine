#!/usr/bin/env Rscript
# What the prior standard deviation of log s^2(x) (variance_prior_sd) of heteroskedastic models should be: every value on every problem, against the default 1.5 and against a
# constant variance. analyze.R holds the rule, which was fixed before any result.
#
# Problems, in two parts. "choice": what the question came from, i.e. the simulations and the 10 real data sets of calibration/cv_log_density and
# calibration/investigate_hetero_mean, whose results at 0.75 and 0.3 were partly known. "confirm": simulations with other functions and other shapes of the
# noise, and the data sets of OpenML-CTR23 but for the three that are among the 10. Simulations: 10 uniform predictors, 250 and 1000 training rows, 1000 test rows.
# Real data: random splits, 75% training, at most 2000 rows.
#
# Fits (4 chains, 250 burn-in, 1000 draws, k = 2, one thread), all with the same seed and rows within a replicate:
#   50 mean trees (the default): the constant variance, and the values 0.3, 0.5, 0.75, 1, 1.5, 2 with 50, 20 and 5 variance trees
#   200 mean trees: the constant variance, and the six values with 50 variance trees
#   cross-validation in 5 folds (as bartMachineCV: one chain) of the seven settings with 50 mean and 50 variance trees: the out-of-fold log density and RMSE
#
# Usage, from the root of the repository: study.R <library> <data directory of fetch.R> <out directory> <shard> <shards> [processes] [replicates of a simulation, 20]
# [splits of a data set, 10]. Shard i of n (from 1) does every n-th replicate from the i-th on. One .rds per problem and replicate.
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; data_dir <- args[2]; out_dir <- args[3]; shard <- as.integer(args[4]); shards <- as.integer(args[5])
number <- function(i, otherwise) if (length(args) >= i) as.integer(args[i]) else otherwise
processes <- number(6, 4L); reps_sim <- number(7, 20L); reps_real <- number(8, 10L)
stopifnot(shard >= 1, shard <= shards)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths())))
engine <- asNamespace("bartMachine")
set_bart_machine_num_cores(1, verbose = FALSE)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

friedman <- function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5]
step_f <- function(x) 5 * (x[, 1] > 0.5) + 5 * (x[, 2] > 0.3) * (x[, 3] > 0.6)
smooth_f <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
linear_f <- function(x) 4 * (x[, 1] + 2 * x[, 2] - x[, 3] + 0.5 * x[, 4])
wave_f <- function(x) 6 * sin(2 * pi * x[, 1]) * x[, 2] + 4 * abs(x[, 3] - 0.4) + 3 * x[, 4] * x[, 5]
corner <- function(x, share, i, j) x[, i] > 1 - sqrt(share) & x[, j] > 1 - sqrt(share)  # that share of the rows
one <- function(x) rep(1, nrow(x))
sims <- list(
  choice = list(
    constant = list("constant", friedman, one),
    linear = list("varying", friedman, function(x) 0.2 + 2 * x[, 1]),
    step = list("varying", friedman, function(x) ifelse(x[, 6] > 0.7, 3, 0.6)),
    smooth = list("varying", step_f, function(x) exp(1.5 * (x[, 2] + x[, 7] - 1))),
    weak = list("weak", friedman, function(x) 0.8 + 0.4 * x[, 1]),                              # 1.5 to 1
    jump1 = list("jump", function(x) smooth_f(x) + 20 * corner(x, 0.01, 6, 7), one),
    jump4 = list("jump", function(x) smooth_f(x) + 20 * corner(x, 0.04, 6, 7), one),
    jump10 = list("jump", function(x) smooth_f(x) + 20 * corner(x, 0.1, 6, 7), one),
    noise4 = list("local noise", smooth_f, function(x) ifelse(corner(x, 0.04, 6, 7), 8, 1))),
  confirm = list(
    constant2 = list("constant", linear_f, one),
    mean2 = list("varying", linear_f, function(x) 0.3 + 0.2 * (linear_f(x) + 4)),               # grows with the mean: 0.3 to 3.1
    valley2 = list("varying", wave_f, function(x) 0.5 + 6 * (x[, 4] - 0.5)^2),                  # 0.5 to 2, not monotone
    many2 = list("varying", friedman, function(x) exp(0.7 * (x[, 1] + x[, 3] + x[, 6] + x[, 8] - 2))),  # four predictors
    weak2 = list("weak", wave_f, function(x) ifelse(x[, 5] > 0.5, 1.25, 1 / 1.2)),              # 1.5 to 1, a step
    jump1_2 = list("jump", function(x) linear_f(x) - 15 * corner(x, 0.01, 2, 9), one),
    jump4_2 = list("jump", function(x) linear_f(x) - 15 * corner(x, 0.04, 2, 9), one),
    jump10_2 = list("jump", function(x) linear_f(x) - 15 * corner(x, 0.1, 2, 9), one),
    noise4_2 = list("local noise", wave_f, function(x) ifelse(corner(x, 0.04, 1, 9), 5, 0.8))))
real <- list(choice = c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara", "r_forestfires", "r_parkinsonstotal"),
  confirm = sub("[.]rds$", "", list.files(data_dir, "^ctr23_.*[.]rds$")))
among_the_ten <- c("ctr23_concrete_compressive_strength", "ctr23_forest_fires", "ctr23_red_wine")
stopifnot(length(real$confirm) == 35, among_the_ten %in% real$confirm)
real$confirm <- setdiff(real$confirm, among_the_ten)

jobs <- do.call(rbind, lapply(c("choice", "confirm"), function(part) rbind(
  expand.grid(rep = seq_len(reps_sim), n = c(250, 1000), problem = names(sims[[part]]), part = part, kind = "sim", stringsAsFactors = FALSE),
  expand.grid(rep = seq_len(reps_real), n = NA, problem = real[[part]], part = part, kind = "real", stringsAsFactors = FALSE))))
jobs$id <- ifelse(jobs$kind == "sim", paste0("sim-", jobs$problem, "-", jobs$n), paste0("real-", jobs$problem))
stopifnot(!anyDuplicated(jobs[c("id", "rep")]))
jobs <- jobs[seq(shard, nrow(jobs), by = shards), ]

make_data <- function(job) {
  set.seed(100000L + 1000L * job$rep + sum(utf8ToInt(job$id)))
  if (job$kind == "sim") {
    s <- sims[[job$part]][[job$problem]]; n <- job$n + 1000
    x <- matrix(runif(n * 10), ncol = 10); f <- s[[2]](x); sd <- s[[3]](x)
    return(list(group = s[[1]], x = x, y = f + sd * rnorm(n), truth = f, noise_sd = sd, train = seq_len(job$n)))
  }
  if (job$part == "choice") {
    d <- read.csv(file.path("datasets", paste0(job$problem, ".csv")), header = TRUE, stringsAsFactors = TRUE)
    response <- if ("y" %in% names(d)) "y" else names(d)[ncol(d)]
    d <- d[!is.na(d[[response]]), ]
    d <- list(x = unname(engine$pre_process_training_data(d[setdiff(names(d), response)])$data), y = as.numeric(d[[response]]))
  } else d <- readRDS(file.path(data_dir, paste0(job$problem, ".rds")))
  keep <- sample(length(d$y), min(length(d$y), 2000))
  list(group = "real", x = d$x[keep, , drop = FALSE], y = d$y[keep], train = sort(sample(length(keep), round(0.75 * length(keep)))))
}

VALUES <- c(0.3, 0.5, 0.75, 1, 1.5, 2)
settings <- rbind(data.frame(num_trees = c(50, 200), variance_trees = 0, sd = NA), expand.grid(num_trees = 50, variance_trees = c(50, 20, 5), sd = VALUES),
  expand.grid(num_trees = 200, variance_trees = 50, sd = VALUES))
settings$cv <- settings$num_trees == 50 & settings$variance_trees %in% c(0, 50)

evaluate <- function(d, s, seed) {
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X)))
  train <- d$train; test <- setdiff(seq_along(d$y), train); y <- d$y[test]
  given <- c(list(X[train, , drop = FALSE], d$y[train], num_trees = s$num_trees, seed = seed, verbose = FALSE),
    if (s$variance_trees > 0) list(heteroskedastic = TRUE, num_variance_trees = s$variance_trees, variance_prior_sd = s$sd))
  secs <- system.time(m <- do.call(bartMachine, c(given, list(num_chains = 4, run_in_sample = FALSE))))[["elapsed"]]
  at <- engine$prepare_prediction_data(m, X[test, , drop = FALSE])
  if (s$variance_trees > 0) {
    p <- engine$additions_posterior(m, at); f <- p$draws; v <- p$noise_variance
  } else {
    f <- engine$posterior_draws(m, at); v <- matrix(m$fit$kept_sigsqs, nrow(f), ncol(f), byrow = TRUE)
  }
  pred <- rowMeans(f); sd_hat <- rowMeans(sqrt(v))
  l <- dnorm(y, f, sqrt(v), log = TRUE); top <- do.call(pmax, as.data.frame(l)); ln <- top + log(rowMeans(exp(l - top)))
  ends <- engine$bart_mixture_intervals_cpp(f, v, 0.95, 1L); inside <- ends[, 1] <= y & y <= ends[, 2]
  out <- data.frame(s, secs = secs, rmse = sqrt(mean((pred - y)^2)), ln = 100 * mean(ln), cover_y = 100 * mean(inside), width_y = mean(ends[, 2] - ends[, 1]),
    rmse_f = NA_real_, cover_f = NA_real_, rmse_ln_s = NA_real_, low = NA_real_, mid = NA_real_, high = NA_real_, ln_true = NA_real_, cv_ln = NA_real_, cv_rmse = NA_real_)
  if (!is.null(d[["truth"]])) {  # [[: d$ would also take a name that only begins like this
    truth <- d[["truth"]][test]; sd <- d[["noise_sd"]][test]; ci <- do.call(cbind, engine$bart_summarize_rows_cpp(f, 0.95, 1L)[c("lower", "upper")])
    out$rmse_f <- sqrt(mean((pred - truth)^2)); out$cover_f <- 100 * mean(ci[, 1] <= truth & truth <= ci[, 2])
    out$rmse_ln_s <- sqrt(mean((log(sd_hat) - log(sd))^2)); out$ln_true <- 100 * mean(dnorm(y, truth, sd, log = TRUE))
    if (length(unique(sd)) > 1) {
      third <- cut(rank(sd, ties.method = "first"), 3, labels = FALSE)
      out[c("low", "mid", "high")] <- 100 * tapply(inside, third, mean)
    }
  }
  if (s$cv) {
    cv <- do.call(k_fold_cv, c(given, list(folds_vec = d$fold, loss_function = "log_density", num_chains = 1)))
    out$cv_ln <- 100 * cv$log_density; out$cv_rmse <- cv$rmse
  }
  out
}

failed <- 0
for (j in seq_len(nrow(jobs))) {
  job <- jobs[j, ]; file <- file.path(out_dir, sprintf("%s-rep%d.rds", job$id, job$rep))
  if (file.exists(file)) next
  start <- proc.time()[["elapsed"]]
  d <- make_data(job)
  d$fold <- sample(rep_len(1:5, length(d$train)))
  order <- order(-settings$num_trees, -settings$variance_trees)
  res <- parallel::mclapply(order, function(i) tryCatch(evaluate(d, settings[i, ], 100L * job$rep + 7L), error = function(e) conditionMessage(e)), mc.cores = processes, mc.preschedule = FALSE)
  ok <- vapply(res, is.data.frame, NA)
  if (!all(ok)) {
    failed <- failed + sum(!ok); cat("FAILED", job$id, "rep", job$rep, ":", paste(unique(vapply(res[!ok], function(e) paste(as.character(e), collapse = " "), "")), collapse = "; "), "\n")
    next
  }
  # the commit is that of the workflow's checkout
  saveRDS(cbind(id = job$id, part = job$part, group = d$group, rep = job$rep, n = length(d$train), p = ncol(d$x), sha = Sys.getenv("GITHUB_SHA"), do.call(rbind, res), row.names = NULL), file)
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", job$id, job$rep, j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
cat("RESULT variance-prior-sd shard", shard, "of", shards, if (failed) "fail" else "ok", nrow(jobs), "replicates,", failed, "failed fits\n")
quit(status = as.integer(failed > 0))
