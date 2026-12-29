#!/usr/bin/env Rscript
# A stationary stream: all rows are independent draws from one data-generating process that never changes (no drift). How far is a model that is updated online from one that is
# fitted again from scratch, on the way and at the end?
#
# Usage: R_LIBS=<library> scripts/dev/run_copy.sh <directory> calibration/model_update/stream.R <reps, or a range of them such as 1-15> [processes, separated by commas] [first seed]
#        (from the top of the repository; writes RUN_DIR/results.csv, and every finished task at once: RESUME and WORKERS as in drift/common.R). stream_analyze.R makes the tables
#
# Set before the full run: 30 replicates of each process, first seed 3500000, not used before. Descriptive: it does not replace or change the rule of study.R, and is reported whichever way
# it comes out. A first fit to 500 rows, then the stream to 2,000 rows in batches of 25, 100 and 500 (60, 15 and 3 updates), each with a burn-in of 50. 50 trees, 4 chains and the package's
# defaults otherwise. The test set is 1,000 further rows, whose true f is known.
#   refit    bartMachine() on exactly the rows seen so far, at n = 1,000, 1,500 and 2,000
#   online   the updated model at the same n, by size of the batches
#   first    the model of the first 500 rows, never updated: what the new rows are worth
#   equal    at n = 2,000, a fit from scratch with chains as long as all those of the online model together, by size of the batches: what the length of the chains alone does
args <- commandArgs(TRUE)
source("calibration/model_update/drift/common.R")  # friedman, f_few, rhat, run_tasks; a thread per worker
reps <- as.integer(strsplit(args[1], "-")[[1]]); reps <- if (length(reps) == 2) reps[1]:reps[2] else seq_len(reps)  # a range: a shard of the study, with the same seeds
step <- function(X) 4 * (X[, 1] > 0.5) - 3 * (X[, 2] > 0.3) * (X[, 3] > 0.6)
processes <- list(friedman = list(p = 10, f = friedman), steps = list(p = 10, f = step), linear = list(p = 10, f = function(X) drop(X %*% rep(2, 10))),
  few_of_200 = list(p = 200, f = f_few), classes = list(p = 10, f = function(X) (friedman(X) - 14) / 5, classes = TRUE))
use <- if (length(args) > 1 && nzchar(args[2])) strsplit(args[2], ",")[[1]] else names(processes)
first_seed <- if (length(args) > 2) as.integer(args[3]) else 3500000L
START <- 500; LOOK <- c(1000, 1500, 2000); BATCHES <- c(500, 100, 25); BURN <- 50; N_TEST <- 1000

run_tasks(expand.grid(process = use, rep = reps, stringsAsFactors = FALSE), function(t) {
  s <- processes[[t$process]]; classes <- isTRUE(s$classes); n <- max(LOOK)
  seed <- first_seed + 1000L * match(t$process, names(processes)) + t$rep
  set.seed(seed)
  X <- matrix(runif((n + N_TEST) * s$p), ncol = s$p); f <- s$f(X)
  y <- if (classes) factor(ifelse(runif(n + N_TEST) < pnorm(f), "yes", "no"), levels = c("yes", "no")) else f + rnorm(n + N_TEST)
  truth <- (if (classes) pnorm(f) else f)[-seq_len(n)]; X <- as.data.frame(X); test <- X[-seq_len(n), ]; y_test <- y[-seq_len(n)]
  rows <- list()
  look <- function(m, arm, n, batch = NA, updates = NA, seconds = NA, seconds_all = NA) {
    draws <- bart_machine_get_posterior(m, test)$y_hat_posterior_samples; fit <- rowMeans(draws)
    limits <- apply(draws, 1, quantile, c(0.025, 0.975)); covers <- function(l, v) mean(l[1, ] <= v & v <= l[2, ])
    if (classes) {
      yes <- y_test == "yes"; error_y <- -mean(log(ifelse(yes, fit, 1 - fit))); coverage_y <- width_y <- sigma <- NA
    } else {
      sigma <- sqrt(m$fit$kept_sigsqs); set.seed(seed)  # the same noise for every arm
      l <- apply(draws + rnorm(length(draws)) * rep(sigma, each = nrow(draws)), 1, quantile, c(0.025, 0.975))
      error_y <- sqrt(mean((fit - y_test)^2)); coverage_y <- covers(l, y_test); width_y <- mean(l[2, ] - l[1, ]); sigma <- mean(sigma)
    }
    rows[[length(rows) + 1]] <<- data.frame(arm, n, batch, updates, error_f = sqrt(mean((fit - truth)^2)), error_y, coverage_y, width_y, coverage_f = covers(limits, truth),
      width_f = mean(limits[2, ] - limits[1, ]), sigma, leaves = mean(tail(m$fit$num_leaves, 100)) / m$num_trees, rhat = median(apply(draws[1:100, ], 1, function(v) rhat(matrix(v, ncol = 4)))), seconds, seconds_all)
  }
  timed <- function(expr) { t <- system.time(m <- expr)[["elapsed"]]; list(m = m, t = t) }
  scratch <- function(n, burn = 250) timed(bartMachine(X[seq_len(n), ], y[seq_len(n)], num_burn_in = burn, num_chains = 4, seed = seed + n))
  first <- scratch(START); look(first$m, "first", START, seconds = first$t)
  for (n in LOOK) { r <- scratch(n); look(r$m, "refit", n, seconds = r$t) }
  for (batch in BATCHES) {
    m <- first$m; all <- first$t; seen <- START; updates <- 0
    while (seen < max(LOOK)) {
      new <- seen + seq_len(batch); updates <- updates + 1
      u <- timed(bart_machine_update(m, X[new, ], y[new], num_burn_in = BURN, seed = seed + 10000L * batch + updates)); m <- u$m; all <- all + u$t; seen <- seen + batch
      if (seen %in% LOOK) look(m, "online", seen, batch, updates, u$t, all)
    }
    kept <- m$num_iterations_after_burn_in / 4  # of each chain
    e <- scratch(max(LOOK), 250 + updates * (BURN + kept)); look(e$m, "equal", max(LOOK), batch, updates, e$t)
  }
  do.call(rbind, rows)
})
