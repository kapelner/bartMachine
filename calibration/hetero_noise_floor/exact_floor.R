#!/usr/bin/env Rscript
# Does the sampler with the floor draw from the posterior of the model that the floor stands for, y = f(x) + N(0, s^2(x) + (0.01 sigma_0)^2)? A case with a known answer: one binary
# predictor, one variance tree that always splits on it, and k so large that f is 0. With the prior sd 1.5 one tree keeps s well above the floor; 5 and 10 let it fall below. The s^2 of a group is then sigma_0^2 times an inverse gamma(c + 1/2, c) variable, c = 1 / d^2,
# seen through n responses of variance s^2 + floor^2: a one-dimensional integral. Usage: exact_floor.R <library with floor_prototype.patch> [draws, 200000]
args <- commandArgs(trailingOnly = TRUE); suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
draws <- if (length(args) > 1) as.integer(args[2]) else 200000L; engine <- asNamespace("bartMachine")
cat("| responses | their sd / floor | floor / sigma_0 | prior sd d | log(s^2 / sigma_0^2): exact mean (sd) | sampler, by chain | log of the total variance: exact mean (sd) | sampler, by chain |\n|---|---|---|---|---|---|---|---|\n")
for (case in list(c(20, 0, 0.01, 1.5), c(100, 0, 0.01, 1.5), c(20, 0, 0.1, 1.5), c(20, 1, 0.1, 1.5), c(20, 0, 0.1, 5), c(20, 1, 0.1, 5), c(20, 2, 0.1, 5), c(100, 0, 0.1, 5), c(100, 1, 0.1, 5), c(100, 1, 0.01, 10), c(100, 1, 0, 5))) {
  n <- case[1]; other <- qnorm(ppoints(100)); sigma0 <- 1; F <- case[3]^2 * sigma0^2; a <- case[2] * (if (case[3] > 0) case[3] else 0.01) * qnorm(ppoints(n)); a <- a / max(sqrt(mean(a^2)), 1e-300) * case[2] * (if (case[3] > 0) case[3] else 0.01)
  if (case[2] == 0) a[] <- 0; X <- data.frame(x = rep(0:1, c(n, 100))); y <- c(a, other); d <- case[4]; c0 <- 1 / d^2
  if (case[3] > 0) Sys.setenv(BART_NOISE_FLOOR = case[3]) else Sys.unsetenv("BART_NOISE_FLOOR")
  m <- bartMachine(X, y, heteroskedastic = TRUE, num_variance_trees = 1, variance_prior_sd = d, num_trees = 1, k = 1e8, alpha = 1 - 1e-9, beta = 0, sig_sq_est = sigma0^2, num_chains = 4, num_burn_in = 2000, num_samples = draws, seed = 3, run_in_sample = FALSE, verbose = FALSE)
  l <- matrix(log(engine$additions_posterior(m, engine$prepare_prediction_data(m, data.frame(x = 0)))$noise_variance[1, ]), ncol = 4); t <- log(exp(l) + F)
  g <- seq(-45, 10, length.out = 400001); v <- exp(g) + F; lp <- -(c0 + 0.5) * g - c0 * exp(-g) - n / 2 * log(v) - sum(a^2) / (2 * v); w <- exp(lp - max(lp)); w <- w / sum(w); mom <- function(h) c(sum(w * h), sqrt(sum(w * h^2) - sum(w * h)^2))
  text <- function(q) paste(sprintf("%.2f (%.2f)", colMeans(q), apply(q, 2, sd)), collapse = ", "); e1 <- mom(g); e2 <- mom(log(v))
  cat(sprintf("| %d | %.1f | %.2f | %.1f | %.3f (%.3f) | %s | %.3f (%.3f) | %s |\n", n, case[2], case[3], d, e1[1], e1[2], text(l), e2[1], e2[2], text(t)))
}
