#!/usr/bin/env Rscript
# Do the permutation tests and the rules of variable selection have the error rates they promise? Data in which the null hypothesis is true, many
# times: p-values must not be small more often than they say, and a selection rule with alpha = 0.05 must not choose useless predictors
# much more often than that. (Nothing checked this before 2.1.0: the tests compared versions with each other, and the omnibus test of 1.4.2 to
# 2.0.0 rejected always.)
# Usage: Rscript calibration/inference/null_rates.R <library> [data sets = 100] [cores = 4] [part = all]
# part "selection" runs only var_selection_by_permute(), the last part, and "linearity" only linearity_test(); both also print each rate's standard error.
a <- commandArgs(TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths())))
reps <- if (length(a) > 1) as.integer(a[2]) else 100L
set_bart_machine_num_cores(if (length(a) > 2) as.integer(a[3]) else 4L, verbose = FALSE)
part <- match.arg(if (length(a) > 3) a[4] else "all", c("all", "selection", "linearity"))
B <- 39  # permutations: the smallest p-values are 1/40, 2/40, 3/40
failed <- FALSE
report <- function(name, p, chains) {
  # p = (#(at least as good) + 1) / (B + 1): under the null uniform on 1, 2, ..., B + 1 over B + 1, or larger with ties. (Versions before
  # 2.1.0 leave out the + 1, so for them this cutoff is one step too high: use 1 / 40.)
  rate <- mean(p <= 2 / 40)  # expected 2 / 40
  bad <- pbinom(sum(p <= 2 / 40) - 1, length(p), 0.05, lower.tail = FALSE) < 0.001
  failed <<- failed || bad
  cat(sprintf("%-58s chains %d: rejects at 5%% in %4.1f%%, mean p %.2f%s\n", name, chains, 100 * rate, mean(p), if (bad) "   <-- TOO OFTEN" else ""))
}
fit <- function(X, y, chains, seed, ...) bartMachine(X, y, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = chains,
                                                     seed = seed, verbose = FALSE, ...)
test <- function(m, covariates = NULL) cov_importance_test(m, covariates, num_permutations = B, plot = FALSE, verbose = FALSE)$pval
data <- function(s, signal, classes) {
  set.seed(s); n <- 100
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b", "c"), n, TRUE)), x3 = runif(n))
  y <- if (signal) 4 * X$x1 + rnorm(n, sd = 0.5) else rnorm(n)
  list(X = X, y = if (classes) factor(ifelse(y > median(y), "yes", "no")) else y)
}
if (part == "all") for (classes in c(FALSE, TRUE)) for (chains in c(1, 4)) {
  kind <- if (classes) "classification" else "regression"
  run <- function(signal, covariates) vapply(seq_len(reps), function(s) { d <- data(s, signal, classes); test(fit(d$X, d$y, chains, s), covariates) }, 0)
  report(paste(kind, "omnibus, no signal"), run(FALSE, NULL), chains)
  report(paste(kind, "a useless predictor, no signal"), run(FALSE, "x3"), chains)
  report(paste(kind, "a useless predictor next to a useful one"), run(TRUE, "x3"), chains)
  report(paste(kind, "a useless factor next to a useful predictor"), run(TRUE, "f"), chains)
}
if (part != "selection") {
p <- vapply(seq_len(reps), function(s) { set.seed(s); X <- data.frame(a = runif(100), b = runif(100)); y <- X$a - 2 * X$b + rnorm(100)
  linearity_test(X = X, y = y, num_permutations = B, plot = FALSE, verbose = FALSE, seed = s, num_trees = 20, num_burn_in = 100, num_samples = 200)$pval }, 0)
report("linearity_test, a linear response", p, 4)
if (part == "linearity") cat(sprintf("  %d data sets, %d rejections, standard error %.2f%%\n", reps, sum(p <= 2 / 40), 100 * sd(p <= 2 / 40) / sqrt(reps)))
}
if (part != "linearity") for (classes in c(FALSE, TRUE)) {
  chosen <- vapply(seq_len(reps), function(s) {
    set.seed(s); X <- data.frame(matrix(runif(100 * 5), 100)); y <- rnorm(100); if (classes) y <- factor(ifelse(y > 0, "yes", "no"))
    v <- var_selection_by_permute(fit(X, y, 1, s), num_replicates = 3, num_permutations = 40, plot = FALSE, verbose = FALSE)
    c(length(v$important_vars_local_names) / 5, length(v$important_vars_global_max_names) > 0, length(v$important_vars_global_se_names) > 0) }, c(0, 0, 0))
  cat(sprintf("%s selection, no signal: local rule chooses %.1f%% of the predictors, global max / SE rules any in %.1f%% / %.1f%% of the data sets (5%% each)\n",
    if (classes) "classification" else "regression", 100 * mean(chosen[1, ]), 100 * mean(chosen[2, ]), 100 * mean(chosen[3, ])))
  # the predictors of a data set are not independent, so the local rule's standard error is that of the data sets' shares
  if (part == "selection") cat(sprintf("  %d data sets, standard errors %.2f%%, %.2f%% / %.2f%%\n", reps, 100 * sd(chosen[1, ]) / sqrt(reps),
    100 * sd(chosen[2, ]) / sqrt(reps), 100 * sd(chosen[3, ]) / sqrt(reps)))
}
quit(status = as.integer(failed))
