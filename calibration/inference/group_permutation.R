#!/usr/bin/env Rscript
# The test of three collinear covariates, without (signal 0) and with an effect: how often does it reject at 5%? 200 data sets.
# Usage: Rscript group_permutation.R <library with bartMachine>
a <- commandArgs(TRUE); suppressMessages(library(bartMachine, lib.loc = c(path.expand(a[1]), .libPaths()))); set_bart_machine_num_cores(4, FALSE)
dat <- function(s, sig) { set.seed(s); n <- 100; z <- rnorm(n); X <- data.frame(x1 = z + rnorm(n, sd=.2), x2 = z + rnorm(n, sd=.2), x3 = z + rnorm(n, sd=.2), u = rnorm(n)); list(X = X, y = 2 * X$u + sig * z + rnorm(n)) }
tst <- function(s, sig, cov, B = 39) { d <- dat(s, sig); m <- bartMachine(d$X, d$y, num_trees = 20, num_burn_in = 100, num_samples = 200, seed = s, num_chains = 1, verbose = FALSE); cov_importance_test(m, cov, num_permutations = B, plot = FALSE, verbose = FALSE) }
cat("single covariate:", digest <- paste(format(tst(1, 1, "x1")$permutation_samples_of_error[1:3], digits = 15), collapse = " "), "\n")
for (sig in c(0, .4)) { p <- vapply(1:200, function(s) tst(s, sig, c("x1", "x2", "x3"))$pval, 0); cat(sprintf("signal %.1f: rejected at 5%% in %.1f%%, mean p %.3f\n", sig, 100 * mean(p <= 2 / 40), mean(p))) }
