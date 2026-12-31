#!/usr/bin/env Rscript
# Why s(x) becomes huge: the 50 variance trees taken apart at the training row with the largest s. y = 0 where x5 < 0.6, else 5 + f + noise, n = 1000 (region60 of hetero_noise_collapse).
# log(s^2 / sigma_0^2) of a row is the sum of one leaf value per tree. For draws of the chain: the sum of the leaf values from leaves that hold a zero (the row is not separated from the
# collapsed region there) and from those that do not, at the row with the largest s and on average over the other rows outside of the region.
# Usage: compensation.R <library with floor_prototype.patch> [threads]
args <- commandArgs(trailingOnly = TRUE); suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
set_bart_machine_num_cores(if (length(args) > 1) as.integer(args[2]) else 4, verbose = FALSE); engine <- asNamespace("bartMachine")
f0 <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
leaves <- function(F, tree, x) {  # the leaf (its slot) of every row of x in a tree (from 0)
  at <- F$tree_start[tree + 1]; node <- rep(0L, nrow(x))
  repeat { a <- F$split_attribute[at + node + 1]; go <- which(a >= 0); if (!length(go)) return(list(slot = node, value = F$value[at + node + 1]))
    left <- F$left_child[at + node[go] + 1]; node[go] <- left + (x[cbind(go, a[go] + 1)] > F$value[at + node[go] + 1]) }
}
cat("| replicate | floor | burn-in | draws with s > 10 sd(y) at a training row, % | such rows: outside of the region, % | distance in x5 to the nearest zero, median (all rows outside) | trees whose leaf holds a zero as well: such rows, the others outside | sum of their leaf values: such rows, the others | sum over the other trees: such rows, the others | largest check of the sum |\n|---|---|---|---|---|---|---|---|---|---|\n")
for (rep in 1:3) for (burn in c(250, 2500)) for (floor in c(0, 0.01)) {
  set.seed(rep); x <- matrix(runif(1000 * 10), ncol = 10); zero <- x[, 5] < 0.6; y <- ifelse(zero, 0, 5 + f0(x) + rnorm(1000)); X <- as.data.frame(x)
  if (floor > 0) Sys.setenv(BART_NOISE_FLOOR = floor) else Sys.unsetenv("BART_NOISE_FLOOR")
  m <- bartMachine(X, y, heteroskedastic = TRUE, num_burn_in = burn, num_chains = 4, seed = rep, run_in_sample = FALSE, verbose = FALSE); F <- m$fit$second_forest; base <- m$fit$augmented$variance_base * diff(range(y))^2
  v <- engine$additions_posterior(m, engine$prepare_prediction_data(m, X))$noise_variance; top <- apply(v, 2, max); huge <- sqrt(top) > 10 * sd(y); gap <- x[, 5] - max(x[zero, 5]); check <- 0
  draws <- if (any(huge)) which(huge)[unique(round(seq(1, sum(huge), length.out = 60)))] else seq(1, ncol(v), length.out = 60)
  out <- sapply(draws, function(d) { b <- which.max(v[, d]); with <- without <- count <- numeric(1000)
    for (t in 0:49) { l <- leaves(F, (d - 1) * 50 + t, x); shared <- l$slot %in% l$slot[zero]; with <- with + ifelse(shared, l$value, 0); without <- without + ifelse(shared, 0, l$value); count <- count + shared }
    check <<- max(check, abs(with + without - log(v[, d] / base))); o <- setdiff(which(!zero), b); c(zero[b], gap[b], count[b], mean(count[o]), with[b], mean(with[o]), without[b], mean(without[o])) })
  a <- rowMeans(out); cat(sprintf("| %d | %g | %d | %.0f | %.0f | %.3f (%.3f) | %.1f, %.1f | %.1f, %.1f | %.1f, %.1f | %.1e |\n", rep, floor, burn, 100 * mean(huge), 100 * (1 - a[1]), median(out[2, ]), median(gap[!zero]), a[3], a[4], a[5], a[6], a[7], a[8], check))
}
