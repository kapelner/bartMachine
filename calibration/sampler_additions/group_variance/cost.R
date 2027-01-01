#!/usr/bin/env Rscript
# The time of a sweep with today's prior, with the half-Cauchy and with its rescaling step: the same engine on one thread, the three in turn. Usage: Rscript cost.R OUT.csv [rounds = 30]
suppressPackageStartupMessages(library(bartMachine)); set_bart_machine_num_cores(1); args <- commandArgs(trailingOnly = TRUE); rounds <- if (length(args) > 1) as.integer(args[2]) else 30L; res <- NULL
for (d in list(c(500, 100, 200), c(500, 100, 50), c(2000, 20, 200), c(500, 500, 50))) { n <- d[1]; G <- d[2]
  set.seed(1); X <- as.data.frame(matrix(runif(5 * n), n)); X$g <- factor(rep(seq_len(G), length.out = n)); y <- 10 * sin(pi * X$V1 * X$V2) + 5 * X$V3 + rnorm(G, 0, 0.3)[X$g] + rnorm(n)
  time <- function(prior, seed) { options(bartMachine.experimental_group_prior = prior)
    system.time(bartMachine(X, y, num_trees = d[3], num_burn_in = 0, num_samples = 3000, num_chains = 1, seed = seed, verbose = FALSE, random_intercepts = "g", run_in_sample = FALSE))[["user.self"]] / 3 }
  t <- t(vapply(seq_len(rounds), function(i) { f <- list(function() time(NULL, i), function() time("half-cauchy-plain", i), function() time("half-cauchy", i)); o <- sample(3); out <- numeric(3); for (j in o) out[j] <- f[[j]](); out }, numeric(3)))
  pct <- function(j) 100 * (t[, j] / t[, 1] - 1)
  res <- rbind(res, data.frame(records = n, groups = G, trees = d[3], rounds, ms_per_sweep = median(t[, 1]), half_cauchy_pct = median(pct(2)), with_step_pct = median(pct(3)), se_pct = 1.25 * sd(pct(3)) / sqrt(rounds))) }
print(res, digits = 3); write.csv(format(res, digits = 3), args[1], row.names = FALSE)
