#!/usr/bin/env Rscript
# Effective draws per second of sampler options: bulk ESS of sigma^2 and of f at 20 records, from 4 chains on 4 cores, and the in-sample time.
# Usage: Rscript compare_moves.R <library> <out.csv> [reps = 5] [samples per chain = 1000] [burn-in = 1000]
# SETTINGS (environment): an R expression giving a named list of settings of the engine for each arm, or of functions of y that give them
args <- commandArgs(trailingOnly = TRUE)
library(bartMachine, lib.loc = c(args[1], .libPaths())); engine <- asNamespace("bartMachine")
REPS <- if (length(args) > 2) as.integer(args[3]) else 5L
DRAWS <- if (length(args) > 3) as.integer(args[4]) else 1000L
BURN <- if (length(args) > 4) as.integer(args[5]) else 1000L
arms <- eval(parse(text = Sys.getenv("SETTINGS", "list(default = list(), informed = list(informed_splits = TRUE), grid = list(num_cuts = 30L), grid_informed = list(num_cuts = 30L, informed_splits = TRUE))")))
friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
problems <- list(
  friedman_500 = function() { X <- matrix(runif(500 * 10), 500); list(X = X, f = friedman(X), sd = 1) },
  friedman_5000 = function() { X <- matrix(runif(5000 * 10), 5000); list(X = X, f = friedman(X), sd = 1) },
  friedman_p100 = function() { X <- matrix(runif(500 * 100), 500); list(X = X, f = friedman(X), sd = 1) },
  low_noise = function() { X <- matrix(runif(1000 * 5), 1000); list(X = X, f = friedman(X), sd = 0.1) },
  step = function() { X <- matrix(runif(1000 * 10), 1000); list(X = X, f = 3 * (X[, 1] > 0.37) - 2 * (X[, 1] > 0.8) * (X[, 2] > 0.5), sd = 0.5) })
if (nzchar(Sys.getenv("PROBLEMS"))) problems <- problems[strsplit(Sys.getenv("PROBLEMS"), ",")[[1]]]
ess <- function(x) { # columns: chains; rank-free bulk ESS as in Vehtari et al. (2021) without the rank step
  z <- rbind(x[seq_len(nrow(x) / 2), , drop = FALSE]); w <- x[nrow(x) / 2 + seq_len(nrow(x) / 2), , drop = FALSE]
  s <- cbind(z, w); n <- nrow(s); W <- mean(apply(s, 2, var)); B <- n * var(colMeans(s)); V <- (n - 1) / n * W + B / n
  ac <- rowMeans(apply(s, 2, function(v) acf(v, n - 1, "covariance", plot = FALSE)$acf[, 1, 1] * n / (n - 1)))
  rho <- 1 - (W - ac) / V; tau <- -1; k <- 1; last <- Inf
  while (k + 1 <= n) { p <- rho[k] + rho[k + 1]; if (p < 0) break; last <- min(last, p); tau <- tau + 2 * last; k <- k + 2 }
  c(ess = length(s) / max(tau, 1 / log10(length(s))), rhat = sqrt(V / W))
}
for (name in names(problems)) for (rep in seq_len(REPS)) {
  set.seed(rep); d <- problems[[name]](); n <- nrow(d$X); y <- d$f + rnorm(n, sd = d$sd); new <- matrix(runif(20 * ncol(d$X)), 20)
  base <- list(classification = FALSE, num_trees = 50L, num_burn_in = BURN, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3,
    chisq_quantile = qchisq(0.1, 3), sample_var_y = engine$bart_prior_variance_cpp(d$X, y, list(s_sq_y = "mse", impute = TRUE), 4L), prob_grow = 2.5 / 9, prob_prune = 2.5 / 9,
    dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 4L, num_samples = 4L * DRAWS, seed = rep)
  for (arm in sample(names(arms))) {
    s <- modifyList(base, if (is.function(arms[[arm]])) arms[[arm]](y) else arms[[arm]])
    time <- system.time(m <- engine$bart_build_cpp(d$X, y, s, 4L, FALSE, FALSE))[3]
    post <- engine$bart_posterior_cpp(c(m$forest, m$scale), new, 4L)
    if (ncol(post) != 4 * DRAWS) post <- t(post)
    f <- if (name == "step") 3 * (new[, 1] > 0.37) - 2 * (new[, 1] > 0.8) * (new[, 2] > 0.5) else friedman(new)
    e <- apply(post, 1, function(v) ess(matrix(v, DRAWS)))
    es <- ess(matrix(log(m$kept_sigsqs), DRAWS))
    ek <- if (is.null(m$ks)) c(NA, NA, NA) else { k <- tail(m$ks, DRAWS); c(ess(log(k)), mean(k)) }
    row <- data.frame(problem = name, rep, arm, time, ess_f = median(e[1, ]), ess_f_low = min(e[1, ]), rhat_f = median(e[2, ]), ess_sigsq = es[1], rhat_sigsq = es[2],
      ess_k = ek[1], rhat_k = ek[2], k = ek[3], rmse = sqrt(mean((rowMeans(post) - f)^2)), accepted = mean(as.integer(m$mh_record) %% 2))
    write.table(row, args[2], sep = ",", append = file.exists(args[2]), col.names = !file.exists(args[2]), row.names = FALSE)
  }
}
