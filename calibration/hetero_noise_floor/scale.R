#!/usr/bin/env Rscript
# The floor is a share of sigma_0, so it should not matter in which unit the response is measured. The same data in other units, with the floor: the largest difference of the posterior means
# of f and of the median s, in units of sd(y). And seeded fits of the patched engine with the floor off against those of an unpatched one (second library, optional): identical() or not.
# Usage: scale.R <library with floor_prototype.patch> [library without]
args <- commandArgs(trailingOnly = TRUE); set.seed(1); x <- matrix(runif(500 * 5), ncol = 5); y <- ifelse(x[, 1] < 0.4, 0, 5 + 4 * x[, 2] + rnorm(500)); X <- as.data.frame(x)
fit <- function(lib, y, floor) { job <- parallel::mcparallel({ suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths()))); engine <- asNamespace("bartMachine"); set_bart_machine_num_cores(2, verbose = FALSE)
  if (floor > 0) Sys.setenv(BART_NOISE_FLOOR = floor) else Sys.unsetenv("BART_NOISE_FLOOR"); m <- bartMachine(X, y, heteroskedastic = TRUE, num_chains = 2, seed = 1, run_in_sample = FALSE, verbose = FALSE)
  p <- engine$additions_posterior(m, engine$prepare_prediction_data(m, X)); list(f = p$draws, v = p$noise_variance) }); parallel::mccollect(job)[[1]] }
a <- fit(args[1], y, 0.01); cat("| unit | shift | difference of the mean of f / sd(y) | of the median of log s |\n|---|---|---|---|\n")
for (u in list(c(1e-6, 0), c(1e6, 0), c(1, 1000), c(1e-3, -5))) { b <- fit(args[1], u[1] * y + u[2], 0.01)
  cat(sprintf("| %g | %g | %.1e | %.1e |\n", u[1], u[2], max(abs((rowMeans(b$f) - u[2]) / u[1] - rowMeans(a$f))) / sd(y), max(abs(log(apply(b$v, 1, median)) / 2 - log(u[1]) - log(apply(a$v, 1, median)) / 2)))) }
if (length(args) > 1) cat("\nfloor off against the engine without the patch: identical:", identical(fit(args[1], y, 0), fit(args[2], y, 0)), "\n")
