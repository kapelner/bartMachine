#!/usr/bin/env Rscript
# Is the collapse the posterior, or an error of the sampler? A case whose posterior is known: one binary predictor, and trees that all split on it (alpha close to 1, beta = 0;
# no further split is possible). Group A has n responses, all equal. Its f is a normal sum, and its log s^2 = log sigma_0^2 - the sum of m terms log G_j, a priori
# G_j ~ Gamma(c + 1/2, c), c = m / d^2. Given the ties the likelihood, with f integrated out, is s^-(n - 1) N(tie; 0, var f + s^2 / n), whose last factor is constant for small s,
# so that a posteriori the G_j are independent Gamma(c + 1/2 + (n - 1) / 2, c): log(s^2 / sigma_0^2) has the mean -m (digamma(c + n / 2) - log c) and the variance m trigamma(c + n / 2).
# Usage: exact.R <library> [draws, 20000]
args <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
draws <- if (length(args) > 1) as.integer(args[2]) else 20000L
engine <- asNamespace("bartMachine")
cat("| ties | variance trees m | prior sd d | log(s^2 / sigma_0^2): exact mean (sd) | sampler: mean (sd) by chain | s / sigma_0, exact |\n|---|---|---|---|---|---|\n")
for (case in list(c(5, 50, 1.5), c(20, 50, 1.5), c(50, 50, 1.5), c(100, 50, 1.5), c(200, 50, 1.5), c(600, 50, 1.5), c(100, 50, 0.75), c(100, 50, 0.3), c(100, 5, 1.5), c(100, 1, 1.5))) {
  n <- case[1]; m <- case[2]; d <- case[3]; c0 <- m / d^2
  set.seed(1)
  X <- data.frame(x = rep(0:1, c(n, 100))); y <- c(rep(0, n), rnorm(100, 1))
  fit <- bartMachine(X, y, heteroskedastic = TRUE, num_variance_trees = m, variance_prior_sd = d, num_trees = 5, alpha = 1 - 1e-9, beta = 0, num_chains = 4, num_burn_in = 5000,
    num_samples = 4 * draws, seed = 1, run_in_sample = FALSE, verbose = FALSE)
  p <- engine$additions_posterior(fit, engine$prepare_prediction_data(fit, data.frame(x = 0)))
  l <- matrix(log(p$noise_variance[1, ] / (fit$fit$augmented$variance_base * diff(range(y))^2)), ncol = 4)
  mean <- -m * (digamma(c0 + n / 2) - log(c0))
  cat(sprintf("| %d | %d | %.2f | %.2f (%.2f) | %s | %.1e |\n", n, m, d, mean, sqrt(m * trigamma(c0 + n / 2)), paste(sprintf("%.2f (%.2f)", colMeans(l), apply(l, 2, sd)), collapse = ", "), exp(mean / 2)))
}
