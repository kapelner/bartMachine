#!/usr/bin/env Rscript
# The out-of-fold errors of the grid points of run.R with shorter chains, for successive halving and for shorter chains in bartMachineCV.
# Usage: Rscript calibration/cv_grid_study/run_short.R <library> <out directory of run.R> <out directory> [threads]
# Same data and folds as run.R, for all points at once. Finished problems are skipped.
a <- commandArgs(TRUE); threads <- if (length(a) > 3) as.integer(a[4]) else 6L
dir.create(a[3], showWarnings = FALSE, recursive = TRUE)
engine <- loadNamespace("bartMachine", lib.loc = c(a[1], .libPaths()))
code <- parse("calibration/cv_grid_study/run.R") # its problems and data
problems <- list()
for (e in code) if (is.call(e) && identical(e[[1]], as.name("<-")) && deparse(e[[2]])[1] %in% c("f_of", "make_data")) eval(e)
for (e in code) if (is.call(e) && identical(e[[1]], as.name("for")) && deparse(e[[2]]) != "j" && grepl("problems[[", paste(deparse(e), collapse = ""), fixed = TRUE)) eval(e)
problems[["sim-highdim-250-regression"]] <- list(sim = "friedman", n = 250, p = 200, type = "regression", reps = 2)
LENGTHS <- list(ninth = c(28, 111), third = c(83, 333), draws200 = c(250, 200)) # burn-in and kept draws; run.R: 250 and 1000
files <- list.files(a[2], "\\.rds$")
sizes <- vapply(files, function(f) { d <- readRDS(file.path(a[2], f)); sum(d$cv_secs) }, 0)
for (f in files[order(sizes)]) {
  out_file <- file.path(a[3], f); if (file.exists(out_file)) next
  d <- readRDS(file.path(a[2], f)); p <- problems[[d$problem[1]]]; data <- make_data(p, d$rep[1]); classes <- p$type == "classification"
  x <- data$x[data$train, , drop = FALSE]; y <- as.numeric(data$y[data$train])
  set.seed(d$rep[1]); fold <- sample(rep_len(1:5, length(y)))
  stopifnot(length(y) == d$n[1], ncol(x) == d$p[1])
  start <- proc.time()[["elapsed"]]
  for (len in names(LENGTHS)) { errors <- numeric(nrow(d))
    for (beta in unique(d$beta)) { rows <- which(d$beta == beta) # a setting of all points of one call
      s <- list(classification = classes, num_trees = 50L, num_burn_in = as.integer(LENGTHS[[len]][1]), thin = 1L, num_cuts = 0L, alpha = 0.95, beta = beta, k = 2, nu = 3,
        chisq_quantile = 0.58, sample_var_y = NA_real_, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE,
        num_chains = 1L, num_samples = as.integer(LENGTHS[[len]][2]), seed = 100L * d$rep[1] + 7L)
      y_hat <- engine$bart_cross_validate_cpp(x, y, s, list(s_sq_y = "mse", impute = TRUE, sig_sq_est = NULL), fold, 5L,
        cbind(d$k, d$nu, qchisq(1 - d$q, d$nu), d$alpha, d$num_trees)[rows, , drop = FALSE], threads, FALSE)
      errors[rows] <- colMeans((y_hat - y)^2) }
    d[[paste0("cv_", len)]] <- if (classes) errors else sqrt(errors) }
  saveRDS(d, out_file); cat(sprintf("%s: %.0f s\n", f, proc.time()[["elapsed"]] - start))
}
