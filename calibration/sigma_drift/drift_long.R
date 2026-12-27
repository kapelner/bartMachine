#!/usr/bin/env Rscript
# Long chains on Friedman #1 data: where does sigma^2 settle, and what happens to the trees and held-out accuracy meanwhile?
# Usage: Rscript drift_long.R <out.rds> <n> <num_trees> <iterations per chain> [chains = 8] [R list of more bartMachine
#        arguments, e.g. "sparse = TRUE"] [engine = bartMachine|wbart|dbarts]
# Data: the draw of the bindings session's mix.R for n = 200 (set.seed(1), 10 uniform predictors, 5 of them noise, true
# sigma^2 = 1); for other n the same recipe with set.seed(1). Test set: 2000 points from set.seed(2).
# Each chain runs <iterations> sweeps after none of burn-in, keeping every 50th sweep (thin = 50). Recorded: the whole
# sigma^2 record and number of leaves per sweep and chain, and per window of 2500 sweeps (50 kept draws per chain, all
# chains pooled) the RMSE of the posterior mean against f on the test set and the coverage of 95% prediction intervals
# for new y (from the window's draws, mixture of normals approximated by the draws plus noise quantiles).
args <- commandArgs(trailingOnly = TRUE)
out <- args[1]; n <- as.integer(args[2]); num_trees <- as.integer(args[3]); iters <- as.integer(args[4])
chains <- if (length(args) > 4) as.integer(args[5]) else 8L
extra <- if (length(args) > 5 && nzchar(args[6])) eval(parse(text = paste0("list(", args[6], ")"))) else list()
engine <- if (length(args) > 6) args[7] else "bartMachine"
THIN <- 50L; WINDOW <- 2500L

friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
set.seed(1); X <- as.data.frame(matrix(runif(n * 10), n)); f <- friedman(X); y <- f + rnorm(n)
set.seed(2); Xt <- as.data.frame(matrix(runif(2000 * 10), 2000)); ft <- friedman(Xt); yt <- ft + rnorm(2000)
kept <- iters / THIN
t0 <- proc.time()[["elapsed"]]

window_stats <- function(pred, sig) {  # pred: test x draws of one window (all chains), sig: their sigma^2
  mu <- rowMeans(pred)
  # 95% prediction interval of y: quantiles of draws + noise, by 20 noise draws per posterior draw
  z <- matrix(rnorm(length(sig) * 20), length(sig))
  lo <- hi <- numeric(nrow(pred))
  e <- as.vector(sqrt(sig) * z)  # (draw, rep) noise
  for (i in seq_len(nrow(pred))) {
    v <- rep(pred[i, ], 20) + e
    q <- quantile(v, c(0.025, 0.975), names = FALSE); lo[i] <- q[1]; hi[i] <- q[2]
  }
  c(rmse_f = sqrt(mean((mu - ft)^2)), cov_pi = mean(yt >= lo & yt <= hi), width_pi = mean(hi - lo))
}

if (engine == "bartMachine") {
  suppressMessages(library(bartMachine))
  set_bart_machine_num_cores(min(chains, as.integer(Sys.getenv("BARTMACHINE_THREADS", "4"))), verbose = FALSE)
  m <- do.call(bartMachine, c(list(X, y, num_trees = num_trees, num_burn_in = 0L, num_samples = chains * kept,
    num_chains = chains, thin = THIN, seed = 1L, verbose = FALSE), extra))
  sigsq <- m$fit$sigsqs; leaves <- m$fit$num_leaves  # (iterations + 1) x chains, row i = iteration i - 1
  post <- bart_machine_get_posterior(m, Xt)$y_hat_posterior_samples  # chain-major: chain 1's kept draws first
  ksig <- get_sigsqs(m)
  ks <- if (!is.null(m$fit$ks)) m$fit$ks else NULL
  rm(m)
} else if (engine == "wbart") {
  suppressMessages(library(BART))
  res <- lapply(seq_len(chains), function(ch) {
    set.seed(ch)
    capture.output(b <- do.call(wbart, c(list(as.matrix(X), y, as.matrix(Xt), ntree = num_trees, nskip = 0L, ndpost = kept, keepevery = THIN,
      printevery = 1e9L), extra)))
    list(sig2 = b$sigma^2, post = t(b$yhat.test))
  })
  # wbart's sigma has nskip + ndpost * keepevery entries (every sweep); the kept draws are every THIN-th sweep
  sigsq <- sapply(res, function(r) c(NA, r$sig2)); leaves <- NULL
  post <- do.call(cbind, lapply(res, `[[`, "post"))
  ksig <- as.vector(sapply(res, function(r) r$sig2[seq(THIN, kept * THIN, by = THIN)]))
  ks <- NULL
} else if (engine == "dbarts") {
  suppressMessages(library(dbarts))
  b <- do.call(dbarts::bart, c(list(as.matrix(X), y, as.matrix(Xt), ntree = num_trees, nskip = 0L, ndpost = kept * THIN, keepevery = THIN,  # dbarts: ndpost counts sweeps
    nchain = chains, nthread = 1L, combinechains = FALSE, verbose = FALSE, seed = 1L, keeptrees = FALSE), extra))
  # dbarts records sigma only at the kept draws: that is enough for the trace (every 50th sweep)
  ksig_m <- b$sigma^2  # chains x kept
  sigsq <- NULL; leaves <- NULL
  post <- do.call(cbind, lapply(seq_len(chains), function(ch) t(b$yhat.test[ch, , ])))
  ksig <- as.vector(t(ksig_m))
  ks <- NULL
}
secs <- proc.time()[["elapsed"]] - t0

# windows of WINDOW sweeps = WINDOW / THIN kept draws per chain
per <- WINDOW / THIN; nw <- kept / per
win <- t(sapply(seq_len(nw), function(w) {
  cols <- as.vector(sapply(seq_len(chains), function(ch) (ch - 1) * kept + (w - 1) * per + seq_len(per)))
  window_stats(post[, cols, drop = FALSE], ksig[cols])
}))
win <- data.frame(window = seq_len(nw), sweeps_to = seq_len(nw) * WINDOW, win)
# per chain mean of the kept sigma^2 in each window
sig_win <- sapply(seq_len(chains), function(ch) sapply(seq_len(nw), function(w) mean(ksig[(ch - 1) * kept + (w - 1) * per + seq_len(per)])))
saveRDS(list(n = n, num_trees = num_trees, iters = iters, chains = chains, extra = extra, engine = engine, secs = secs,
  sigsq = sigsq, leaves = leaves, ks = ks, windows = win, sig_win = sig_win, ksig = ksig,
  pred_mean_last_half = rowMeans(post[, as.vector(sapply(seq_len(chains), function(ch) (ch - 1) * kept + seq(kept / 2 + 1, kept)))])), out)
cat(sprintf("%s n=%d trees=%d iters=%d %s %s: %.0f s\n", engine, n, num_trees, iters, paste(names(extra), extra, collapse = ","), out, secs))
print(round(cbind(win, sig_mean = rowMeans(sig_win), sig_min_chain = apply(sig_win, 1, min), sig_max_chain = apply(sig_win, 1, max))[
  unique(pmin(nw, c(1, 2, 4, if (nw >= 8) seq(8, nw, by = 4), nw))), ], 3))
