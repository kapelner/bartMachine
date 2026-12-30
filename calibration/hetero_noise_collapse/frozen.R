#!/usr/bin/env Rscript
# What a collapse does to the mean forest, looked at after the quick run had shown RMSEs far above the constant model's: y = 0 where x5 < share, else 5 + f + noise.
# Is it the posterior or a chain that no longer moves? The same data with burn-ins of 250, 2500 and 20000, several seeds, against a floor of 0.01 sigma_0 on s, which leaves the
# model outside of the region as it is. RMSE of f outside of the region, the spread between chains there (R-hat of f, median over rows), and how often f changes at all.
# Usage: frozen.R <library with floor_prototype.patch> [threads]
args <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
set_bart_machine_num_cores(if (length(args) > 1) as.integer(args[2]) else 4, verbose = FALSE); engine <- asNamespace("bartMachine")
f0 <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
cat("| share of zeros | replicate | setting | RMSE of f outside | by chain | median R-hat of f outside | posterior sd of f outside, mean | median s inside / sd(y) |\n|---|---|---|---|---|---|---|---|\n")
for (share in c(0.3, 0.6)) for (rep in 1:3) {
  set.seed(rep); x <- matrix(runif(1500 * 10), ncol = 10); inside <- x[, 5] < share; truth <- ifelse(inside, 0, 5 + f0(x)); y <- ifelse(inside, 0, truth + rnorm(1500))
  X <- as.data.frame(x); tr <- 1:1000; te <- 1001:1500
  for (s in list(c(0, 0, 250), c(1, 0, 250), c(1, 0, 2500), c(1, 0, 20000), c(1, 0.01, 250), c(1, 0.01, 2500))) {
    if (s[2] > 0) Sys.setenv(BART_NOISE_FLOOR = s[2]) else Sys.unsetenv("BART_NOISE_FLOOR")
    m <- do.call(bartMachine, c(list(X[tr, ], y[tr], num_burn_in = s[3], num_chains = 4, seed = rep, run_in_sample = FALSE, verbose = FALSE), if (s[1]) list(heteroskedastic = TRUE)))
    at <- engine$prepare_prediction_data(m, X[te, ]); sd_in <- NA
    if (s[1]) { p <- engine$additions_posterior(m, at); f <- p$draws; sd_in <- median(sqrt(p$noise_variance[inside[te], ])) / sd(y[tr]) } else f <- engine$posterior_draws(m, at)
    out <- !inside[te]; g <- f[out, ]; chain <- rep(1:4, each = ncol(g) / 4); n <- ncol(g) / 4
    means <- sapply(1:4, function(c) rowMeans(g[, chain == c])); W <- rowMeans(sapply(1:4, function(c) apply(g[, chain == c], 1, var))); rhat <- sqrt((n - 1) / n + apply(means, 1, var) / W)
    rmse <- function(a) sqrt(mean((a - truth[te][out])^2))
    cat(sprintf("| %.1f | %d | %s | %.2f | %s | %.2f | %.2f | %.1e |\n", share, rep, if (!s[1]) "constant" else sprintf("floor %g, burn-in %d", s[2], s[3]), rmse(rowMeans(g)), paste(sprintf("%.2f", apply(means, 2, rmse)), collapse = " "), median(rhat), mean(apply(g, 1, sd)), sd_in))
  }
}
