#!/usr/bin/env Rscript
# Why s(x) becomes huge: the 50 variance trees taken apart at the training row with the largest s. y = 0 where x5 < 0.6, else 5 + f + noise, n = 1000 (region60 of hetero_noise_collapse).
# log(s^2 / sigma_0^2) of a row is the sum of one leaf value per tree, and the value of a leaf is, but for the prior, the log of the mean over its rows of e^2 / (the variance by the other
# trees). For that row and the tree with the largest leaf value there: how many rows and zeros the leaf holds, how much of that mean its zeros and its largest row make up.
# Usage: compensation.R <library with floor_prototype.patch> [threads]
args <- commandArgs(trailingOnly = TRUE); suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
set_bart_machine_num_cores(if (length(args) > 1) as.integer(args[2]) else 4, verbose = FALSE); engine <- asNamespace("bartMachine")
f0 <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
leaves <- function(F, tree, x) {  # the leaf (its slot) of every row of x in a tree (from 0)
  at <- F$tree_start[tree + 1]; node <- rep(0L, nrow(x))
  repeat { a <- F$split_attribute[at + node + 1]; go <- which(a >= 0); if (!length(go)) return(list(slot = node, value = F$value[at + node + 1]))
    left <- F$left_child[at + node[go] + 1]; node[go] <- left + (x[cbind(go, a[go] + 1)] > F$value[at + node[go] + 1]) }
}
names <- c("draws with s > 10 sd(y) at a training row, %", "that row is not a zero, %", "largest s / sd(y), median draw", "sum of its positive leaf values", "of its negative ones", "the same for the other rows that are not 0", "", "trees whose leaf also holds a zero",
  "largest leaf value: rows in the leaf", "zeros in it", "share of the zeros in the leaf's sum, median", "share of its largest row, median", "log10 e^2 / sigma_0^2 of the zeros, 5%", "95%", "check of the sums")
cat("| replicate | floor | burn-in |", paste(names, collapse = " | "), "|\n|", strrep("---|", length(names) + 3), "\n", sep = "")
for (rep in 1:3) for (burn in c(250, 2500)) for (fl in c(0, 0.01)) {
  set.seed(rep); x <- matrix(runif(1000 * 10), ncol = 10); zero <- x[, 5] < 0.6; y <- ifelse(zero, 0, 5 + f0(x) + rnorm(1000)); X <- as.data.frame(x)
  if (fl > 0) Sys.setenv(BART_NOISE_FLOOR = fl) else Sys.unsetenv("BART_NOISE_FLOOR")
  m <- bartMachine(X, y, heteroskedastic = TRUE, num_burn_in = burn, num_chains = 4, seed = rep, run_in_sample = FALSE, verbose = FALSE); F <- m$fit$second_forest; base <- m$fit$augmented$variance_base * diff(range(y))^2
  p <- engine$additions_posterior(m, engine$prepare_prediction_data(m, X)); v <- p$noise_variance; e2 <- (y - p$draws)^2; top <- sqrt(apply(v, 2, max)) / sd(y); huge <- top > 10
  from <- if (any(huge)) which(huge) else seq_len(ncol(v)); draws <- from[unique(round(seq(1, length(from), length.out = 60)))]; check <- 0
  out <- sapply(draws, function(d) { b <- which.max(v[, d]); L <- lapply(0:49, function(t) leaves(F, (d - 1) * 50 + t, x)); V <- sapply(L, `[[`, "value"); check <<- max(check, abs(rowSums(V) - log(v[, d] / base)))
    o <- setdiff(which(!zero), b); t <- which.max(V[b, ]); in_leaf <- which(L[[t]]$slot == L[[t]]$slot[b]); q <- e2[in_leaf, d] / (v[in_leaf, d] / exp(V[b, t]))
    c(!zero[b], sum(pmax(V[b, ], 0)), sum(pmin(V[b, ], 0)), mean(rowSums(pmax(V[o, ], 0))), mean(rowSums(pmin(V[o, ], 0))), sum(sapply(L, function(l) any(zero & l$slot == l$slot[b]))), length(in_leaf), sum(zero[in_leaf]), sum(q[zero[in_leaf]]) / sum(q), max(q) / sum(q)) })
  a <- rowMeans(out); k <- quantile(log10(pmax(e2[zero, draws], 1e-300) / base), c(0.05, 0.95))
  cat(sprintf("| %d | %g | %d | %.0f | %.0f | %.1e | %.1f | %.1f | %.1f | %.1f | %.1f | %.0f | %.0f | %.2f | %.2f | %.1f | %.1f | %.0e |\n", rep, fl, burn, 100 * mean(huge), 100 * a[1], median(top), a[2], a[3], a[4], a[5], a[6], a[7], a[8], median(out[9, ]), median(out[10, ]), k[1], k[2], check))
}
