#!/usr/bin/env Rscript
# Does the correction of the posterior variance of Yang, Wang and He (2016) repair the credible intervals of quantile BART (quantile = p)? See README.md here.
#   R_LIBS=<private install> scripts/dev/compute_slot.sh --threads 4 Rscript calibration/quantile_bart/interval_correction/study.R <out.rds> [replicates = 20] [sizes = 500,2000] [draws = 1000] [quantiles = 0.05,0.25,0.5,0.75,0.95]
# The simulation of ../study.R (y = 2 x1 + sin(2 pi x2) + (0.5 + x3) (E - 1), "skewed": E ~ Exp(1)), and "normal": E - 1 ~ N(0, 1), with the same fits: 50 trees, 250 burn-in iterations, 2 chains.
# The 500 test rows are the same in all replicates, so that the bias and the sampling variance of the predictions at each of them can be estimated, and with them the coverage that the best possible
# correction of the variance alone would have.
suppressMessages(library(bartMachine))
args <- commandArgs(trailingOnly = TRUE)
replicates <- if (length(args) > 1) as.integer(args[2]) else 20L
sizes <- if (length(args) > 2) as.integer(strsplit(args[3], ",")[[1]]) else c(500L, 2000L)
num_samples <- if (length(args) > 3) as.integer(args[4]) else 1000L
quantiles <- if (length(args) > 4) as.numeric(strsplit(args[5], ",")[[1]]) else c(0.05, 0.25, 0.5, 0.75, 0.95)
errors <- list(skewed = list(draw = function(n) rexp(n) - 1, quantile = function(p) -log(1 - p) - 1), normal = list(draw = rnorm, quantile = qnorm))
center <- function(X) 2 * X[[1]] + sin(2 * pi * X[[2]])
predictors <- function(n) as.data.frame(matrix(runif(5 * n), n))
set.seed(2380000L); test <- predictors(500)

# The adjusted covariance of the coefficients of a linear quantile model is p (1 - p) / s^2 V (sum of x_i x_i') V with the posterior covariance V. For the value x'b of the function at x this is
#   p (1 - p) / s^2 times the sum over the records i of Cov(f(x), f(x_i) | data)^2,
# which needs no coefficients, so it can be computed from posterior draws of any f. `at`, `train`: rows x draws.
covariances <- function(at, train) tcrossprod(at - rowMeans(at), train - rowMeans(train)) / (ncol(at) - 1)

one <- function(noise, n, r, p) {
  e <- errors[[noise]]
  set.seed(2380000L + 1000L * r + n)
  X <- predictors(n); y <- center(X) + (0.5 + X[[3]]) * e$draw(n)
  m <- bartMachine(X, y, num_trees = 50, num_burn_in = 250, num_samples = num_samples, num_chains = 2, seed = r, verbose = FALSE, quantile = p)
  at <- bart_machine_get_posterior(m, test)$y_hat_posterior_samples
  train <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
  s <- sqrt(get_sigsqs(m) / ((1 - 2 * p + 2 * p^2) / (p * (1 - p))^2))  # the scale of the asymmetric Laplace errors
  stopifnot(length(s) == ncol(at))
  G <- ncol(at); chain <- rep(1:2, each = G / 2)
  const <- p * (1 - p) / mean(s)^2
  yang <- const * rowSums(covariances(at, train)^2)
  # the squares of estimated covariances are too large on average; the product of the estimates of two independent chains is not
  split <- const * rowSums(covariances(at[, chain == 1], train[, chain == 1]) * covariances(at[, chain == 2], train[, chain == 2]))
  # the observed instead of the expected variance of the scores (infinitesimal jackknife): Cov(f(x), log likelihood of record i)
  loss <- (y - train) * (p - (y < train))
  score <- -sweep(loss, 2, s, "/") - rep(log(s), each = n)
  jackknife <- rowSums(covariances(at, score)^2)
  jackknife_split <- rowSums(covariances(at[, chain == 1], score[, chain == 1]) * covariances(at[, chain == 2], score[, chain == 2]))
  f <- rowMeans(at); ci <- apply(at, 1, quantile, c(0.025, 0.975), names = FALSE); post <- apply(at, 1, var)
  data.frame(noise, n, replicate = r, quantile = p, row = seq_len(nrow(test)), truth = center(test) + (0.5 + test[[3]]) * e$quantile(p), f, lower = ci[1, ], upper = ci[2, ],
    post, yang, split = pmax(split, 0), jackknife, jackknife_split = pmax(jackknife_split, 0), s = mean(s))
}

out <- list()
for (n in sizes) for (r in seq_len(replicates)) {
  for (noise in names(errors)) for (p in quantiles) {
    if (noise == "normal" && p < 0.5) next  # symmetric
    out[[length(out) + 1]] <- one(noise, n, r, p)
  }
  message("n = ", n, ", replicate ", r, " done"); saveRDS(do.call(rbind, out), args[1])
}
