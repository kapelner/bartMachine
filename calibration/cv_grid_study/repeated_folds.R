#!/usr/bin/env Rscript
# Does repeating the 5 folds make bartMachineCV choose better for classification? On the classification problems of run.R, the default grid (k 0.5, 1, 2;
# 50 and 200 trees) with 1 to 10 repeats of the folds, and the held-out error recorded by run.R for the point chosen.
# Usage: Rscript calibration/cv_grid_study/repeated_folds.R <library> <out directory of run.R> [threads]
a <- commandArgs(TRUE); threads <- if (length(a) > 2) as.integer(a[3]) else 6L; REPEATS <- 10
engine <- loadNamespace("bartMachine", lib.loc = c(a[1], .libPaths()))
problems <- list()
for (e in parse("calibration/cv_grid_study/run.R")) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) && deparse(e[[2]])[1] %in% c("f_of", "make_data")) eval(e)
  if (is.call(e) && identical(e[[1]], as.name("for")) && deparse(e[[2]]) != "j" && grepl("problems[[", paste(deparse(e), collapse = ""), fixed = TRUE)) eval(e)
}
out <- do.call(rbind, lapply(list.files(a[2], "\\.rds$", full.names = TRUE), function(f) {
  d <- readRDS(f); if (d$type[1] != "classification") return(NULL)
  data <- make_data(problems[[d$problem[1]]], d$rep[1]); best <- min(d$error)
  d <- d[d$part == "main" & d$k %in% c(0.5, 1, 2), ]; untuned <- d$error[d$k == 2 & d$num_trees == 200]
  x <- data$x[data$train, , drop = FALSE]; y <- as.numeric(data$y[data$train])
  errors <- vapply(seq_len(REPEATS), function(r) { set.seed(100 * d$rep[1] + r); fold <- sample(rep_len(1:5, length(y)))
    s <- list(classification = TRUE, num_trees = 50L, num_burn_in = 250L, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3, chisq_quantile = 0.58,
      sample_var_y = NA_real_, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = 1000L, seed = r)
    colMeans((engine$bart_cross_validate_cpp(x, y, s, list(s_sq_y = "mse", impute = TRUE, sig_sq_est = NULL), fold, 5L, cbind(d$k, 3, 0.58, 0.95, d$num_trees), threads, FALSE) - y)^2)
  }, numeric(nrow(d)))
  # the mean over all ways to take the first, second, ... groups of repeats
  loss <- vapply(c(1, 2, 5, 10), function(m) mean(vapply(split(seq_len(REPEATS), (seq_len(REPEATS) - 1) %/% m), function(r) d$error[which.min(rowMeans(errors[, r, drop = FALSE]))], 0)), 0)
  data.frame(problem = d$problem[1], n = d$n[1], untuned = untuned, r1 = loss[1], r2 = loss[2], r5 = loss[3], r10 = loss[4], best_of_grid = min(d$error), best = best)
}))
m <- aggregate(. ~ problem, out, mean)
cat("Brier score on held-out data of the model that cross-validation picks, divided by that of the untuned model with 200 trees\n")
print(cbind(problem = m$problem, round(m[c("r1", "r2", "r5", "r10", "best_of_grid")] / m$untuned, 4)), row.names = FALSE)
ratio <- log(as.matrix(m[c("r1", "r2", "r5", "r10", "best_of_grid")]) / m$untuned)
cat("geometric mean:", sprintf("%s %.4f", colnames(ratio), exp(colMeans(ratio))), "\n")
d <- ratio[, "r10"] - ratio[, "r1"]; cat(sprintf("10 repeats against 1: %.2f%% (standard error %.2f)\n", 100 * mean(d), 100 * sd(d) / sqrt(length(d))))
