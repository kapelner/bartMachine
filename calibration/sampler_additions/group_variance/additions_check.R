#!/usr/bin/env Rscript
# Does the step that rescales tau and the intercepts leave the posterior as it is, with everything else a model with random intercepts can have? Long chains with and without the
# step on small data (48 records, 6 groups, 5 trees): the share of the draws of tau^2, and of sum(b^2), with the step below the quantiles of the draws without it.
# Usage: Rscript additions_check.R LIBRARY OUT.csv [runs = 24] [draws = 50000]
args <- commandArgs(trailingOnly = TRUE); engine <- loadNamespace("bartMachine", lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 2) as.integer(args[3]) else 24L; DRAWS <- if (length(args) > 3) as.integer(args[4]) else 50000L; CORES <- as.integer(Sys.getenv("CORES", "6"))
set.seed(11); n <- 48; X <- matrix(runif(3 * n), n); g <- rep(0:5, each = 8); b <- c(-0.6, -0.3, 0, 0.2, 0.3, 0.6); z <- rnorm(n)
y <- 2 * X[, 1] + sin(3 * X[, 2]) + b[g + 1] + 0.5 * z + rnorm(n, 0, 0.5); LEVEL <- findInterval(y, quantile(y, c(0.3, 0.6, 0.8)))
CASES <- list(plain = list(), "linear part" = list(linear_x = matrix(z)), "fixed weights and sigma^2" = list(weights = rep(c(0, 0.5, 1, 2), 12), fixed_sigsq = 0.02), "fixed weights, sigma^2 drawn" = list(weights = rep(c(0, 0.5, 1, 2), 12)), "right censoring" = list(upper = ifelse(seq_len(n) %% 3 == 0, Inf, y)),
  "variance forest" = list(variance_trees = 5), "treatment forest" = list(treatment = rep(0:1, 24)), "two classes" = list(), "two classes, linear part" = list(linear_x = matrix(z)),
  ordinal = list(level = LEVEL, num_levels = 4), "quantile 0.5" = list(quantile = 0.5), "quantile 0.1, linear part" = list(quantile = 0.1, linear_x = matrix(z)))
draws <- function(case, rescaling, seed) {
  classes <- grepl("two classes|ordinal", case); response <- if (!classes) y else if (case == "ordinal") as.integer(LEVEL > 0) else as.integer(y > median(y))
  s <- list(classification = classes, num_trees = 5L, num_burn_in = 2000L, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3, chisq_quantile = 0.584, sample_var_y = 0.05, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9,
    dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = DRAWS, seed = seed)
  s["cov_split_prior"] <- list(NULL); s["interaction_groups"] <- list(NULL)
  f <- engine$bart_build_augmented_cpp(X, response, s, c(CASES[[case]], list(group = g, num_groups = 6, group_half_cauchy = 1, group_rescaling = rescaling)), 1L, FALSE, FALSE)
  d <- engine$bart_linear_part_cpp(f$forest, f$augmented); list(tau_sq = d$tau_sq, sum_b_sq = rowSums(d$random_intercepts^2))
}
probs <- c(0.025, 0.25, 0.5, 0.75, 0.975); res <- NULL
for (case in names(CASES)) {
  all <- parallel::mclapply(seq_len(2 * RUNS), function(i) draws(case, as.numeric(i > RUNS), 100L + i), mc.cores = CORES); if (any(vapply(all, inherits, NA, "try-error"))) stop(case, ": ", all[[1]])
  for (what in c("tau_sq", "sum_b_sq")) {
    at <- quantile(unlist(lapply(all[seq_len(RUNS)], `[[`, what)), probs); share <- vapply(all, function(a) vapply(at, function(q) mean(a[[what]] <= q), 0), probs)
    off <- share[, seq_len(RUNS)]; on <- share[, RUNS + seq_len(RUNS)]
    res <- rbind(res, data.frame(case, what, prob = probs, share = rowMeans(on), z = (rowMeans(on) - rowMeans(off)) / sqrt((apply(on, 1, var) + apply(off, 1, var)) / RUNS),
      se_without = apply(off, 1, sd) / sqrt(RUNS), se_with = apply(on, 1, sd) / sqrt(RUNS))) }
}
print(res, digits = 3, row.names = FALSE); write.csv(format(res, digits = 4), args[2], row.names = FALSE); cat("largest |z|", max(abs(res$z)), "of", nrow(res), "\n")
