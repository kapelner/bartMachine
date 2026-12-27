#!/usr/bin/env Rscript
# How well do the chains of classification mix if one class is rare? R-hat and bulk ESS (4 chains, 250 burn-in and 1,000 kept iterations each) of the average of the latent f over new records and of f at 40 of them,
# and how well the model is calibrated in the large. Usage: Rscript rare_class.R <library>
library(bartMachine, lib.loc = c(commandArgs(TRUE)[1], .libPaths())); engine <- asNamespace("bartMachine")
src <- readLines("calibration/mixing/compare_moves.R"); i <- grep("^ess <-", src); eval(parse(text = src[i:(i + 7)]))
out <- NULL
for (n in c(2000, 20000)) for (share in c(0.5, 0.1, 0.01, 0.001)) for (rep in 1:3) for (moves in c(FALSE, TRUE)) {
  set.seed(rep); X <- matrix(runif((n + 5000) * 5), ncol = 5); f <- 2 * X[, 1] + sin(6 * X[, 2]); b <- uniroot(function(b) mean(pnorm(f - b)) - share, c(-10, 20))$root
  y <- rbinom(length(f), 1, pnorm(f - b)); if (sum(y[1:n]) < 2) next
  s <- list(classification = TRUE, num_trees = 50L, num_burn_in = 250L, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3, chisq_quantile = 1, sample_var_y = NA_real_, prob_grow = 2.5 / 9,
    prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 4L, num_samples = 4000L, seed = rep, level_moves = moves)
  time <- system.time(m <- engine$bart_build_cpp(X[1:n, ], as.numeric(y[1:n]), s, 4L, FALSE, FALSE))[3]
  z <- qnorm(engine$bart_posterior_cpp(m$forest, X[n + 1:5000, ], 4L)); if (ncol(z) != 4000) z <- t(z)
  level <- ess(matrix(colMeans(z), 1000)); e <- apply(z[1:40, ], 1, function(v) ess(matrix(v, 1000)))
  out <- rbind(out, data.frame(n, share, moves, time, positives = sum(y[1:n]), level_ess = level[1], level_rhat = level[2], f_ess = median(e[1, ]), f_rhat = median(e[2, ]), mean_p = mean(pnorm(z)),
    true_p = mean(pnorm(f - b)[n + 1:5000]), first_half = mean(z[, rep(1:1000, 4) <= 100]) - mean(z[, rep(1:1000, 4) > 500])))
}
options(width = 200); print(aggregate(. ~ moves + share + n, out, mean), digits = 3)
