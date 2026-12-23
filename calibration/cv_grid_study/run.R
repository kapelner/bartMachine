#!/usr/bin/env Rscript
# Empirical study of the bartMachineCV grids (ROADMAP, 2.0.0): a wide grid of hyperparameters on simulated and real data.
# For every grid point it records what bartMachineCV sees (the out-of-fold error of its 5 folds) and what the user gets (the
# error of the model of all the training data on held-out data, the coverage and interval score of its intervals, its
# time), so that any smaller grid can be replayed afterwards (analyze.R). Fits call the engine directly.
#
# Usage: Rscript calibration/cv_grid_study/run.R <library> <out directory> [problems: regular expression] [processes]
# One .rds per problem; finished ones are skipped, so it can be stopped and started again.
#
# Problems: regression and classification simulations with a known f (n 250 and 1000, 3 replicates each) and the repository's
# real datasets (3 random splits, 75% training, at most 1500 training rows).
# Grid: a factorial over k, (nu, q) and num_trees at the default tree prior, which contains the 1.4.5 default grids, and a
# space-filling design over all parameters. Fits of the folds have one chain, as bartMachineCV's; the final model has 4
# chains, since one chain alone under-covers f whatever the hyperparameters. All: 250 burn-in, 1000 draws.
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; out_dir <- args[2]
only <- if (length(args) > 2) args[3] else ""
processes <- if (length(args) > 3) as.integer(args[4]) else 8L
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
engine <- loadNamespace("bartMachine", lib.loc = c(lib, .libPaths()))

f_of <- list(
  friedman = function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5],
  linear = function(x) 4 * (x[, 1] + 2 * x[, 2] - x[, 3] + 0.5 * x[, 4]),
  step = function(x) 5 * (x[, 1] > 0.5) + 5 * (x[, 2] > 0.3) * (x[, 3] > 0.6),
  sparse = function(x) 8 * x[, 1] * x[, 2],
  hetero = function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5])
problems <- list()
for (sim in names(f_of)) for (n in c(250, 1000)) for (type in c("regression", "classification")) {
  if (type == "classification" && sim == "hetero") next
  problems[[paste("sim", sim, n, type, sep = "-")]] <- list(sim = sim, n = n, type = type, reps = 3)
}
problems[["sim-highdim-250-regression"]] <- list(sim = "friedman", n = 250, p = 200, type = "regression", reps = 2)
for (name in c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara",
               "r_forestfires", "r_parkinsonstotal")) problems[[paste0("real-", name)]] <- list(file = name, type = "regression", reps = 3)
for (name in c("c_breastcancer", "c_ionosphere")) problems[[paste0("real-", name)]] <- list(file = name, type = "classification", reps = 3)
problems <- problems[grepl(only, names(problems))]

make_data <- function(p, rep) {
  set.seed(1000 * rep + sum(utf8ToInt(paste0(p$sim, p$file))))
  if (!is.null(p$sim)) {
    num <- if (is.null(p$p)) 10 else p$p
    x <- matrix(runif((p$n + 1000) * num), ncol = num)
    f <- f_of[[p$sim]](x)
    train <- seq_len(p$n)
    if (p$type == "classification") {
      prob <- plogis(2 * (f - median(f)) / sd(f))
      return(list(x = x, y = rbinom(length(f), 1, prob), truth = prob, train = train))
    }
    noise <- if (p$sim == "hetero") 0.2 + 2 * x[, 1] else 1
    return(list(x = x, y = f + noise * rnorm(length(f)), truth = f, train = train))
  }
  header <- p$type == "regression"
  source(file.path("datasets", "download_data.R"), local = TRUE); ensure_datasets(p$file)
  d <- read.csv(file.path("datasets", paste0(p$file, ".csv")), header = header, stringsAsFactors = TRUE)
  response <- if ("y" %in% names(d)) "y" else names(d)[ncol(d)]
  d <- d[!is.na(d[[response]]), ]
  y <- if (p$type == "classification") as.integer(factor(d[[response]])) - 1L else as.numeric(d[[response]])
  x <- unname(engine$pre_process_training_data(d[setdiff(names(d), response)])$data)
  keep <- sample(nrow(x), min(nrow(x), 2000))
  x <- x[keep, , drop = FALSE]; y <- y[keep]
  list(x = x, y = y, truth = NULL, train = sort(sample(nrow(x), round(0.75 * nrow(x)))))
}

design <- function(type) {
  nu_q <- if (type == "regression") list(c(3, 0.9), c(3, 0.99), c(10, 0.75), c(5, 0.95)) else list(c(3, 0.9))
  ks <- if (type == "regression") c(1, 1.5, 2, 3, 4, 5) else c(0.25, 0.5, 0.75, 1, 1.5, 2, 3, 5)
  main <- expand.grid(k = ks, nq = seq_along(nu_q), num_trees = c(50, 200), alpha = 0.95, beta = 2)
  # a Halton sequence over k (log scale), alpha, beta, num_trees and (nu, q)
  halton <- function(i, base) { f <- 1; r <- 0; while (i > 0) { f <- f / base; r <- r + f * (i %% base); i <- i %/% base }; r }
  u <- sapply(c(2, 3, 5, 7, 11), function(b) vapply(20 + 1:40, halton, 0, base = b))
  fill <- data.frame(k = round(exp(log(0.5) + u[, 1] * log(6 / 0.5)), 2), nq = 1 + floor(u[, 5] * length(nu_q)),
    num_trees = c(20, 50, 100, 200, 400)[1 + floor(u[, 4] * 5)], alpha = c(0.3, 0.5, 0.8, 0.95, 0.99)[1 + floor(u[, 2] * 5)],
    beta = c(0.5, 1, 2, 3)[1 + floor(u[, 3] * 4)])
  g <- rbind(cbind(part = "main", main), cbind(part = "fill", fill))
  g$nu <- vapply(g$nq, function(i) nu_q[[i]][1], 0); g$q <- vapply(g$nq, function(i) nu_q[[i]][2], 0)
  g$nq <- NULL
  g
}

# the continuous ranked probability score of the predictive distribution of y (a sample of 400 from it)
crps <- function(y, draws, sigsqs) {
  G <- ncol(draws)
  vapply(seq_along(y), function(i) {
    g <- sample.int(G, 400, replace = TRUE)
    s <- sort(rnorm(400, draws[i, g], sqrt(sigsqs[g])))
    mean(abs(s - y[i])) - sum((2 * seq_len(400) - 401) * s) / 400^2
  }, 0)
}
interval_score <- function(ci, truth) mean(ci[, 2] - ci[, 1] + 40 * pmax(ci[, 1] - truth, 0) + 40 * pmax(truth - ci[, 2], 0))

evaluate <- function(d, type, point, seed) {
  regression <- type == "regression"
  fit <- function(rows, num_chains, seed) {
    x <- d$x[rows, , drop = FALSE]; y <- d$y[rows]
    s <- list(classification = !regression, num_trees = as.integer(point$num_trees), num_burn_in = 250L, thin = 1L, num_cuts = 0L,
      alpha = point$alpha, beta = point$beta, k = point$k, nu = point$nu, chisq_quantile = qchisq(1 - point$q, point$nu),
      sample_var_y = if (regression) engine$bart_ols_residual_variance_cpp(x, y, TRUE) else NA_real_, prob_grow = 2.5 / 9,
      prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = num_chains, num_samples = 1000L, seed = seed)
    engine$bart_build_cpp(x, as.numeric(y), s, 1L, FALSE, FALSE)
  }
  train <- d$train; y <- d$y[train]
  fold <- sample(rep_len(1:5, length(train)))
  oof <- numeric(length(train)); oof_crps <- numeric(length(train))
  cv_secs <- system.time(for (j in 1:5) {
    m <- fit(train[fold != j], 1L, seed + j)
    draws <- engine$bart_posterior_cpp(m$forest, d$x[train[fold == j], , drop = FALSE], 1L)
    oof[fold == j] <- rowMeans(draws)
    if (regression) oof_crps[fold == j] <- crps(y[fold == j], draws, m$kept_sigsqs)
  })[["elapsed"]]
  secs <- system.time(m <- fit(train, 4L, seed + 6L))[["elapsed"]]
  test <- setdiff(seq_along(d$y), train); y_test <- d$y[test]
  draws <- engine$bart_posterior_cpp(m$forest, d$x[test, , drop = FALSE], 1L)
  pred <- rowMeans(draws)
  ci <- engine$bart_credible_intervals_cpp(draws, 0.95, 1L)
  truth <- if (is.null(d$truth)) NULL else d$truth[test]
  clip <- function(p) pmin(pmax(p, 1e-12), 1 - 1e-12)
  log_loss <- function(y, p) -mean(y * log(clip(p)) + (1 - y) * log(1 - clip(p)))
  out <- data.frame(cv_secs = cv_secs, secs = secs, cv_error = if (regression) sqrt(mean((oof - y)^2)) else mean((oof - y)^2),
    cv_score = if (regression) mean(oof_crps) else log_loss(y, oof),
    error = if (regression) sqrt(mean((pred - y_test)^2)) else mean((pred - y_test)^2),
    score = if (regression) mean(crps(y_test, draws, m$kept_sigsqs)) else log_loss(y_test, pred),
    error_f = if (is.null(truth)) NA else sqrt(mean((pred - truth)^2)),
    cover_f = if (is.null(truth)) NA else mean(ci[, 1] <= truth & truth <= ci[, 2]), width_f = mean(ci[, 2] - ci[, 1]),
    score_f = if (is.null(truth)) NA else interval_score(ci, truth), cover_y = NA, width_y = NA)
  if (regression) {
    pi <- engine$bart_prediction_intervals_cpp(draws, m$kept_sigsqs, 0.95, 1000L, seed, 1L)
    out$cover_y <- mean(pi[, 1] <= y_test & y_test <= pi[, 2]); out$width_y <- mean(pi[, 2] - pi[, 1])
  }
  out
}

jobs <- do.call(rbind, lapply(names(problems), function(name) data.frame(name = name, rep = seq_len(problems[[name]]$reps))))
jobs$file <- file.path(out_dir, paste0(jobs$name, "-rep", jobs$rep, ".rds"))
jobs <- jobs[!file.exists(jobs$file), ]
for (j in seq_len(nrow(jobs))) {
  p <- problems[[jobs$name[j]]]
  d <- make_data(p, jobs$rep[j])
  grid <- design(p$type)
  # the longest fits first, so that the processes finish together; every grid point has the same folds (the same seed)
  order <- order(-grid$num_trees)
  start <- proc.time()[["elapsed"]]
  res <- parallel::mclapply(order, function(i) { set.seed(jobs$rep[j]); evaluate(d, p$type, grid[i, ], 100L * jobs$rep[j]) },
                            mc.cores = processes, mc.preschedule = FALSE)
  bad <- vapply(res, inherits, NA, "try-error")
  if (any(bad)) stop(jobs$name[j], ": ", res[[which(bad)[1]]])
  saveRDS(cbind(problem = jobs$name[j], rep = jobs$rep[j], type = p$type, n = length(d$train), p = ncol(d$x), grid[order, ], do.call(rbind, res)), jobs$file[j])
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", jobs$name[j], jobs$rep[j], j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
