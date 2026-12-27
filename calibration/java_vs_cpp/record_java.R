#!/usr/bin/env Rscript
# Builds the models of cases.R with the Java engine of bartMachine 1.4.5 and records everything the C++ engine must
# reproduce. Usage (from the repository root, with 1.4.5 in its own library):
#   Rscript calibration/java_vs_cpp/record_java.R <library holding 1.4.5> <out.rds> [a regular expression of case names]
args <- commandArgs(trailingOnly = TRUE)
options(java.parameters = c("-Xmx4g", "--add-modules=jdk.incubator.vector"))
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
stopifnot(packageVersion("bartMachine") == "1.4.5")
source("calibration/java_vs_cpp/cases.R")
cases <- comparison_cases()
if (length(args) > 2) cases <- cases[grepl(args[3], names(cases))]
jcall <- rJava::.jcall
records <- lapply(cases, function(case) {
  seed <- 11L
  secs <- system.time(m <- suppressWarnings(do.call(bartMachine, c(list(case$X, case$y, seed = seed, verbose = FALSE), case$args))))[["elapsed"]]
  j <- m$java_bart_machine
  file <- tempfile(fileext = ".rds")
  exported <- bart_machine_export(m, file)
  regression <- m$pred_type == "regression"
  X <- m$model_matrix_training_data[, seq_len(m$p), drop = FALSE]
  acceptances <- lapply(seq_len(m$num_chains), function(c) jcall(j, "[[Z", "getAcceptRejectMHsAfterBurnIn", c, simplify = TRUE))
  # the builds on changed data (permutation tests, cross-validation), for small regression models only
  many <- NULL
  if (regression && m$n <= 203 && m$p <= 20 && m$n > 10) {
    fold <- rep_len(1:4, m$n)
    many <- list(
      fold = fold, fold_sample_var_y = bartMachine:::fold_sample_var_y_estimates(m, fold, 4),
      cv = jcall(j, "[D", "runKFoldCV", rJava::.jarray(fold), 4L,
                 rJava::.jarray(bartMachine:::fold_sample_var_y_estimates(m, fold, 4))),
      inclusion = lapply(c(FALSE, TRUE), function(mse) jcall(j, "[[D", "runVarImportancePermutations", 2L, 3L, 20L, "trees",
                                                             mse, TRUE, simplify = TRUE)),
      rsq = lapply(c(FALSE, TRUE), function(mse) jcall(j, "[D", "runCovariateImportancePermutations",
                                                       rJava::.jarray(if (mse) integer(0) else 0L), 3L, mse, TRUE)))
  }
  cat(sprintf("%-32s n = %d, p = %d, %.2f s\n", case$name, m$n, m$p, secs))
  list(
    name = case$name, secs = secs, x = unname(X), y = unname(m$model_matrix_training_data[, m$p + 1]),
    settings = list(
      classification = !regression, num_trees = m$num_trees, num_burn_in = m$num_burn_in, thin = m$thin,
      num_cuts = if (is.null(m$num_cuts)) 0L else m$num_cuts, alpha = m$alpha, beta = m$beta, k = m$k, nu = m$nu,
      # the quantile as the Java engine computed it: it can differ from R's qchisq in the last bits
      chisq_quantile = jcall("bartMachine/bartMachine_b_hyperparams", "D", "sigsqPriorChisqQuantile", m$nu, 1 - m$q),
      sample_var_y = if (regression) rJava::.jsimplify(jcall(j, "Ljava/lang/Double;", "getSampleVarY")) else NA_real_,
      prob_grow = m$mh_prob_steps[1], prob_prune = m$mh_prob_steps[2], dispersed_starts = m$dispersed_starts,
      mem_cache_for_speed = m$mem_cache_for_speed,
      cov_split_prior = if (length(m$cov_prior_vec)) as.numeric(m$cov_prior_vec) else NULL,
      interaction_groups = m$interaction_constraints, num_chains = m$num_chains,
      num_samples = m$num_iterations_after_burn_in, seed = seed),
    trees = exported$trees, response = exported$response,
    sigsqs = jcall(j, "[D", "getGibbsSamplesSigsqs"),
    kept_sigsqs = if (regression) exported$samples$sigsq else NULL,
    in_sample = if (regression) m$y_hat_train else m$p_hat_train,
    posterior = bart_machine_get_posterior(m, m$X)$y_hat_posterior_samples[, c(1, m$num_iterations_after_burn_in)],
    posterior_mean = rowMeans(bart_machine_get_posterior(m, m$X)$y_hat_posterior_samples),
    ci = calc_credible_intervals(m, m$X),
    pi = if (regression) calc_prediction_intervals(m, m$X) else NULL,
    splits = unname(get_var_counts_over_chain(m, "splits")), split_trees = unname(get_var_counts_over_chain(m, "trees")),
    interactions = jcall(j, "[[I", "getInteractionCounts", simplify = TRUE),
    acceptances = acceptances, many = many)
})
saveRDS(records, args[2])
