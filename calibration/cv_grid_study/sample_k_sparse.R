#!/usr/bin/env Rscript
# Should bartMachineCV's default grid also compare a drawn k (sample_k_cvs), models without the sparse prior (sparse_cvs) or k = 7?
# Every point of the grid below is fitted with the sparse prior and without it. Regression: k 2, 3, 5, 7 or drawn x (nu, q) (3, 0.9),
# (3, 0.99), (10, 0.75) x 50 and 200 trees; classification: k 0.5, 1, 2 or drawn x 50 and 200 trees. The problems, splits, folds and
# records are those of run.R, whose definitions are evaluated here (its top level up to its job loop), with REPS replicates or splits
# of each problem. Each point is fitted through the package's public functions, as in num_cuts.R.
# sample_k_sparse_analyze.R replays bartMachineCV with the candidate grids and holds the rule for a change of the default.
#
# Usage: Rscript calibration/cv_grid_study/sample_k_sparse.R <library> <out directory> [problems: regular expression] [processes] [REPS, 6]
# One .rds per problem and replicate; finished ones are skipped. .github/workflows/cv-grid-study.yml runs it.
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
run_exprs <- as.list(parse(file.path(here, "run.R")))
stop_at <- which(vapply(run_exprs, function(e) startsWith(paste(deparse(e), collapse = ""), "jobs <- "), NA))[1]
stopifnot(!is.na(stop_at))
# run.R reads its arguments with commandArgs(trailingOnly = TRUE); give it ours
commandArgs <- function(trailingOnly = FALSE) if (trailingOnly) args else base::commandArgs(FALSE)
for (e in run_exprs[seq_len(stop_at - 1)]) eval(e, globalenv())
rm(commandArgs)

# One grid point, through the package's public functions (run.R's evaluate() calls engine internals that have changed since):
# the out-of-fold error bartMachineCV sees (k_fold_cv() with the point's settings, one chain, on run.R's folds) and the held-out
# error, coverage and time of the final model of all the training rows (4 chains). The columns are run.R's, less the CRPS.
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths())))
set_bart_machine_num_cores(1, verbose = FALSE)  # one thread per process: the processes run the points in parallel
evaluate <- function(d, type, point, seed) {
  regression <- type == "regression"
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X)))
  train <- d$train; test <- setdiff(seq_along(d$y), train)
  # classification: levels "1" first, so that bartMachine's probabilities are P(y = 1)
  y_all <- if (regression) d$y else factor(d$y, levels = c(1, 0))
  y <- y_all[train]
  fold <- sample(rep_len(1:5, length(train)))  # as run.R: the same draw for every point
  settings <- list(num_trees = as.integer(point$num_trees), num_burn_in = 250, num_samples = 1000, alpha = point$alpha,
    beta = point$beta, k = point$k, sample_k = point$sample_k, sparse = point$sparse, verbose = FALSE)
  if (regression) settings <- c(settings, list(nu = point$nu, q = point$q))
  cv_secs <- system.time(cv <- do.call(k_fold_cv, c(list(X[train, , drop = FALSE], y, k_folds = 5, folds_vec = fold,
    num_chains = 1, seed = seed), settings)))[["elapsed"]]
  secs <- system.time(m <- do.call(bartMachine, c(list(X[train, , drop = FALSE], y, num_chains = 4, seed = seed + 6L),
    settings)))[["elapsed"]]
  Xt <- X[test, , drop = FALSE]; y_test <- d$y[test]
  truth <- if (is.null(d$truth)) NULL else d$truth[test]
  if (regression) {
    pred <- predict(m, Xt)
    ci <- calc_credible_intervals(m, Xt)
    pi <- calc_prediction_intervals(m, Xt)
    error <- sqrt(mean((pred - y_test)^2))
  } else {
    pred <- predict(m, Xt, type = "prob")
    ci <- calc_credible_intervals(m, Xt)
    error <- mean((pred - y_test)^2)
  }
  data.frame(cv_secs = cv_secs, secs = secs, cv_error = if (regression) cv$rmse else cv$brier_score, error = error,
    error_f = if (is.null(truth)) NA else sqrt(mean((pred - truth)^2)),
    cover_f = if (is.null(truth)) NA else mean(ci[, 1] <= truth & truth <= ci[, 2]), width_f = mean(ci[, 2] - ci[, 1]),
    cover_y = if (regression) mean(pi[, 1] <= y_test & y_test <= pi[, 2]) else NA,
    width_y = if (regression) mean(pi[, 2] - pi[, 1]) else NA)
}

study_grid <- function(type) {
  nu_q <- if (type == "regression") list(c(3, 0.9), c(3, 0.99), c(10, 0.75)) else list(c(3, 0.9))
  ks <- if (type == "regression") c(2, 3, 5, 7) else c(0.5, 1, 2)
  # k 0 stands for a drawn k, which starts from 2
  g <- expand.grid(k = c(ks, 0), nq = seq_along(nu_q), num_trees = c(50, 200), alpha = 0.95, beta = 2, sparse = c(TRUE, FALSE))
  g$sample_k <- g$k == 0; g$k[g$sample_k] <- 2
  g$nu <- vapply(g$nq, function(i) nu_q[[i]][1], 0); g$q <- vapply(g$nq, function(i) nu_q[[i]][2], 0)
  g$nq <- NULL
  g
}

reps <- if (length(args) > 4) as.integer(args[5]) else 6L
for (name in names(problems)) problems[[name]]$reps <- reps
jobs <- do.call(rbind, lapply(names(problems), function(name) data.frame(name = name, rep = seq_len(problems[[name]]$reps))))
jobs$file <- file.path(out_dir, paste0(jobs$name, "-rep", jobs$rep, ".rds"))
jobs <- jobs[!file.exists(jobs$file), ]
for (j in seq_len(nrow(jobs))) {
  p <- problems[[jobs$name[j]]]
  d <- make_data(p, jobs$rep[j])
  grid <- study_grid(p$type)
  order <- order(-grid$num_trees)
  start <- proc.time()[["elapsed"]]
  # as run.R: every grid point has the same folds (the same seed), so all are compared on the same folds
  res <- parallel::mclapply(order, function(i) { set.seed(jobs$rep[j]); evaluate(d, p$type, grid[i, ], 100L * jobs$rep[j]) },
                            mc.cores = processes, mc.preschedule = FALSE)
  bad <- vapply(res, inherits, NA, "try-error")
  if (any(bad)) stop(jobs$name[j], ": ", res[[which(bad)[1]]])
  saveRDS(cbind(problem = jobs$name[j], rep = jobs$rep[j], type = p$type, n = length(d$train), p = ncol(d$x), grid[order, ], do.call(rbind, res)), jobs$file[j])
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", jobs$name[j], jobs$rep[j], j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
cat("RESULT cv-grid-study ok\n")
