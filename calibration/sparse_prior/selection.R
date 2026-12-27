#!/usr/bin/env Rscript
# Selection of variables from fits with the sparse prior against var_selection_by_permute(): how many of the useful predictors are found, how many others are selected, and the time.
# Rules on the posterior inclusion probability (PIP: the share of the posterior samples in which some tree splits on the variable), averaged over 1 or 10 fits: PIP > 0.5 (the median
# probability model); and the variable counts of 10 fits split into two clusters, as in the VC-measure of Ye & Li (2025): the average rank of a variable's splits, with the one-dimensional 2-means split. Usage: selection.R <library> <out.csv> [reps]
args <- commandArgs(trailingOnly = TRUE); library(bartMachine, lib.loc = c(args[1], .libPaths())); set_bart_machine_num_cores(6); REPS <- as.integer(args[3])
f <- list(friedman = function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - .5)^2 + 10 * x[, 4] + 5 * x[, 5], linear = function(x) 4 * (x[, 1] + 2 * x[, 2] - x[, 3] + .5 * x[, 4]), none = function(x) 0)
two_means <- function(v) { o <- sort(v); n <- length(o); s <- vapply(1:(n - 1), function(k) sum((o[1:k] - mean(o[1:k]))^2) + sum((o[(k + 1):n] - mean(o[(k + 1):n]))^2), 0); v > o[which.min(s)] }
for (rep in 1:REPS) for (n in c(250)) for (p in c(20, 100, 300)) for (name in names(f)) { set.seed(rep * 100 + p)
  X <- matrix(runif(n * p), n); y <- f[[name]](X) + rnorm(n, sd = if (name == "none") 1 else 2); useful <- switch(name, friedman = 1:5, linear = 1:4, none = integer(0)); X <- as.data.frame(X)
  note <- function(rule, time, chosen) write.table(data.frame(f = name, n, p, rep, rule, time = unname(time), found = sum(chosen %in% useful), useful = length(useful), wrong = sum(!chosen %in% useful)), args[2], sep = ",", append = file.exists(args[2]), col.names = !file.exists(args[2]), row.names = FALSE)
  t <- system.time(m <- bartMachine(X, y, num_trees = 50, seed = rep, num_chains = 1, verbose = FALSE, run_in_sample = FALSE))[3]
  t <- t + system.time(s <- var_selection_by_permute(m, plot = FALSE, verbose = FALSE))[3]
  note("permute, local", t, s$important_vars_local_col_nums); note("permute, global max", t, s$important_vars_global_max_col_nums); note("permute, global se", t, s$important_vars_global_se_col_nums)
  pips <- NULL; splits <- NULL
  t <- system.time(for (r in 1:10) { m <- bartMachine(X, y, num_trees = 20, seed = 100 * rep + r, num_chains = 1, num_burn_in = 1000, sparse = TRUE, verbose = FALSE, run_in_sample = FALSE)
    k <- get_var_counts_over_chain(m); pips <- rbind(pips, colMeans(k > 0)); splits <- rbind(splits, colSums(k)) })[3]
  note("sparse, 1 fit, PIP > 0.5", t / 10, which(pips[1, ] > .5)); note("sparse, 10 fits, PIP > 0.5", t, which(colMeans(pips) > .5)); note("sparse, 10 fits, PIP > 0.9", t, which(colMeans(pips) > .9))
  note("sparse, 10 fits, clusters of ranks", t, which(two_means(colMeans(t(apply(splits, 1, rank))))))
}
