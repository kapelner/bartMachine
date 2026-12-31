#!/usr/bin/env Rscript
# Where a collapsed fit has a huge s(x), looked at after the study: y = 0 where x5 < 0.6, else 5 + f + noise, n = 1000 (region60 of study.R). Held-out rows by their place relative
# to the training data: the gap is between the largest x5 below 0.6 and the smallest above. Also, for the draw with the largest s, the trees' separate contributions at that row.
# Usage: explosion.R <library> [threads]
args <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
set_bart_machine_num_cores(if (length(args) > 1) as.integer(args[2]) else 4, verbose = FALSE); engine <- asNamespace("bartMachine")
f0 <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
cat("| replicate | burn-in | rows | share of rows, % | median s / sd(y) | 97.5% of s / sd(y) | largest |\n|---|---|---|---|---|---|---|\n")
for (rep in 1:4) for (burn in c(250, 2500)) {
  set.seed(rep); x <- matrix(runif(21000 * 10), ncol = 10); inside <- x[, 5] < 0.6; y <- ifelse(inside, 0, 5 + f0(x) + rnorm(21000)); X <- as.data.frame(x); tr <- 1:1000; te <- 1001:21000
  m <- bartMachine(X[tr, ], y[tr], heteroskedastic = TRUE, num_burn_in = burn, num_chains = 4, seed = rep, verbose = FALSE)
  s <- function(rows) sqrt(engine$additions_posterior(m, engine$prepare_prediction_data(m, X[rows, ]))$noise_variance) / sd(y[tr])
  lo <- max(x[tr, 5][inside[tr]]); hi <- min(x[tr, 5][!inside[tr]]); near <- 0.02; z <- x[, 5]
  place <- ifelse(z > lo & z < hi, "in the gap", ifelse(z >= lo - near & z <= hi + near, "within 0.02 of it", ifelse(inside, "other, zeros", "other, not 0")))
  q <- s(te); for (p in c("in the gap", "within 0.02 of it", "other, zeros", "other, not 0")) { v <- q[place[te] == p, , drop = FALSE]
    if (nrow(v)) cat(sprintf("| %d | %d | held out: %s | %.2f | %.1e | %.1e | %.1e |\n", rep, burn, p, 100 * nrow(v) / length(te), median(v), quantile(v, 0.975), max(v))) }
  v <- s(tr); for (i in c(TRUE, FALSE)) cat(sprintf("| %d | %d | training: %s | | %.1e | %.1e | %.1e |\n", rep, burn, if (i) "zeros" else "not 0", median(v[inside[tr] == i, ]), quantile(v[inside[tr] == i, ], 0.975), max(v[inside[tr] == i, ])))
}
