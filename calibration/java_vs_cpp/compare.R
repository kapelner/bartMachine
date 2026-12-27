#!/usr/bin/env Rscript
# Builds the models that record_java.R recorded with the C++ engine from the same seeds and compares everything. The
# discrete parts (the trees' shapes, split predictors, missing-data directions, acceptances, inclusion and interaction
# counts) must be the same; the numbers may differ in the last bits, as Java's Math.log / exp differ from the C library's.
# Usage: Rscript calibration/java_vs_cpp/compare.R <library> <package with the engine> <java.rds> [tolerance, 1e-9]
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace(args[2], lib.loc = c(args[1], .libPaths()))
records <- readRDS(args[3])
tolerance <- if (length(args) > 3) as.numeric(args[4]) else 1e-9
cores <- as.integer(Sys.getenv("CORES", "1"))
off <- function(a, b) {
  a <- as.numeric(a); b <- as.numeric(b)
  if (length(a) != length(b) || any(is.na(a) != is.na(b))) return(Inf)
  if (!length(a) || all(is.na(a))) return(0)
  max(abs(a - b), na.rm = TRUE) / max(1, abs(b), na.rm = TRUE)
}
failed <- FALSE
for (r in records) {
  s <- r$settings
  secs <- system.time(fit <- engine$bart_build_cpp(r$x, r$y, s, cores, TRUE, FALSE))[["elapsed"]]
  f <- fit$forest
  nodes <- r$trees$nodes
  leaf <- nodes$split_attribute < 0
  posterior <- engine$bart_posterior_cpp(f, r$x, cores)
  num_iter <- nrow(fit$sigsqs) - 1
  step <- array(as.integer(fit$mh_record), dim(fit$mh_record))
  accepted <- lapply(seq_len(s$num_chains), function(c) step[(s$num_burn_in + 1):num_iter, , c] %% 2L == 1L)
  structure_same <- identical(f$tree_start, r$trees$tree_start) && identical(f$split_attribute, nodes$split_attribute) &&
    identical(f$left_child, nodes$left_child) && identical((f$missing_right == 1)[!leaf], nodes$missing_right[!leaf])
  counts_same <- identical(engine$bart_count_splits_cpp(f, FALSE), r$splits) &&
    identical(engine$bart_count_splits_cpp(f, TRUE), r$split_trees) &&
    all(engine$bart_count_interactions_cpp(f) == r$interactions)
  accept_same <- all(mapply(function(a, b) identical(as.vector(a), as.vector(b)), accepted, r$acceptances))
  first <- if (s$num_chains > 1) as.vector(fit$sigsqs[(s$num_burn_in + 1):num_iter, -1]) else NULL
  diffs <- c(
    split = if (structure_same) off(f$value[!leaf], nodes$split_value[!leaf]) else Inf,
    leaf = if (structure_same) off(f$value[leaf], nodes$leaf_value[leaf]) else Inf,
    sigsq = if (s$classification) 0 else off(c(fit$sigsqs[, 1], first), r$sigsqs),
    kept_sigsq = if (s$classification) 0 else off(fit$kept_sigsqs, r$kept_sigsqs),
    in_sample = off(fit$in_sample_mean, r$in_sample),
    posterior = off(posterior[, c(1, s$num_samples)], r$posterior),
    mean = off(engine$bart_posterior_mean_cpp(f, r$x, cores), r$posterior_mean),
    ci = off(engine$bart_credible_intervals_cpp(posterior, 0.95, cores), r$ci))
  if (!s$classification) diffs["pi"] <- off(engine$bart_prediction_intervals_cpp(posterior, fit$kept_sigsqs, 0.95, 1000L, s$seed, cores), r$pi)
  if (!is.null(r$many)) {
    m <- r$many
    diffs["cv"] <- off(engine$bart_cross_validate_cpp(r$x, r$y, s, m$fold, 4L, m$fold_sample_var_y, cores), m$cv)
    # the 1.x builds of the permutation tests: one chain, at most 250 burn-in and at least 100 further iterations
    one <- s
    one$num_chains <- 1L
    one$num_burn_in <- min(s$num_burn_in, 250L)
    one$num_samples <- max(100L, s$num_samples)
    small <- one
    small$num_trees <- 20L
    for (mse in c(FALSE, TRUE)) {
      diffs[paste0("inclusion", mse)] <- off(engine$bart_permuted_inclusion_cpp(r$x, r$y, small, 2L, 3L, TRUE, mse, TRUE, cores), m$inclusion[[1 + mse]])
      diffs[paste0("rsq", mse)] <- off(engine$bart_permuted_rsq_cpp(r$x, r$y, one, if (mse) integer(0) else 0L, 3L, mse, TRUE, cores), m$rsq[[1 + mse]])
    }
  }
  ok <- structure_same && counts_same && accept_same && all(diffs <= tolerance)
  failed <- failed || !ok
  cat(sprintf("%-28s %s trees %s counts %s MH %s  worst %.1e (%s)  Java %.2f s, C++ %.2f s\n", r$name, if (ok) "ok  " else "FAIL",
    structure_same, counts_same, accept_same, max(diffs), names(diffs)[which.max(diffs)], r$secs, secs))
}
quit(status = as.integer(failed))
