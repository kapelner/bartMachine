#!/usr/bin/env Rscript
# Does bartMachineCV choose as well when the (nu, q) pairs of a grid share the models of one pair, reweighted (bart_refits.h, cross_validate)?
# Usage: Rscript calibration/cv_grid_study/reweighting.R run <library> <out directory of run.R> <out file> [threads]
#        Rscript calibration/cv_grid_study/reweighting.R compare <out directory of run.R> <out file, own models> <out file, shared models>
# "run" once with a library in which every point has its own models (version 2.1.0) and once with one that shares them; same data, folds and seeds.
a <- commandArgs(TRUE)
if (a[1] == "run") {
  threads <- if (length(a) > 4) as.integer(a[5]) else 6L; engine <- loadNamespace("bartMachine", lib.loc = c(a[2], .libPaths())); problems <- list()
  for (e in parse("calibration/cv_grid_study/run.R")) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && deparse(e[[2]])[1] %in% c("f_of", "make_data")) eval(e)
    if (is.call(e) && identical(e[[1]], as.name("for")) && deparse(e[[2]]) != "j" && grepl("problems[[", paste(deparse(e), collapse = ""), fixed = TRUE)) eval(e)
  }
  problems[["sim-highdim-250-regression"]] <- list(sim = "friedman", n = 250, p = 200, type = "regression", reps = 2)
  files <- list.files(a[3], "regression.*\\.rds$|real-r_.*\\.rds$")
  out <- do.call(rbind, lapply(files, function(f) {
    d <- readRDS(file.path(a[3], f)); data <- make_data(problems[[d$problem[1]]], d$rep[1])
    x <- data$x[data$train, , drop = FALSE]; y <- as.numeric(data$y[data$train]); set.seed(d$rep[1]); fold <- sample(rep_len(1:5, length(y)))
    g <- expand.grid(num_trees = c(50, 200), nq = 1:3, k = c(2, 3, 5)); g$nu <- c(3, 3, 10)[g$nq]; g$q <- c(0.9, 0.99, 0.75)[g$nq]
    s <- list(classification = FALSE, num_trees = 50L, num_burn_in = 250L, thin = 1L, num_cuts = 0L, alpha = 0.95, beta = 2, k = 2, nu = 3, chisq_quantile = 0.58,
      sample_var_y = NA_real_, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = 1000L, seed = 11L)
    secs <- system.time(y_hat <- engine$bart_cross_validate_cpp(x, y, s, list(s_sq_y = "mse", impute = TRUE, sig_sq_est = NULL), fold, 5L,
      cbind(g$k, g$nu, qchisq(1 - g$q, g$nu), 0.95, g$num_trees), threads, FALSE))[["elapsed"]]
    cat(f, secs, "\n"); data.frame(file = f, problem = d$problem[1], g, cv = sqrt(colMeans((y_hat - y)^2)), secs = secs)
  }))
  saveRDS(out, a[4])
} else {
  own <- readRDS(a[3]); shared <- readRDS(a[4]); stopifnot(identical(own$file, shared$file))
  key <- function(d) paste(d$k, d$nu, d$q, d$num_trees)
  runs <- split(seq_len(nrow(own)), own$file)
  res <- do.call(rbind, lapply(runs, function(i) { d <- readRDS(file.path(a[2], own$file[i[1]])); d <- d[d$part == "main", ]
    held_out <- d$error[match(key(own[i, ]), key(d))]; best <- min(readRDS(file.path(a[2], own$file[i[1]]))$error)
    data.frame(problem = own$problem[i[1]], own = log(held_out[which.min(own$cv[i])] / best), shared = log(held_out[which.min(shared$cv[i])] / best),
      same = which.min(own$cv[i]) == which.min(shared$cv[i]), secs_own = own$secs[i[1]], secs_shared = shared$secs[i[1]],
      refitted = mean(abs(log(shared$cv[i] / own$cv[i])) < 1e-9), worst = max(abs(log(shared$cv[i] / own$cv[i]))), typical = median(abs(log(shared$cv[i] / own$cv[i])[own$nq[i] != 1]))) }))
  m <- aggregate(cbind(own, shared, refitted, worst) ~ problem, res, mean)
  cat(sprintf("loss over the best recorded point: own models %.2f%%, shared models %.2f%%; difference %.2f (standard error %.2f over %d problems)\n", 100 * mean(m$own), 100 * mean(m$shared),
    100 * mean(m$shared - m$own), 100 * sd(m$shared - m$own) / sqrt(nrow(m)), nrow(m)))
  cat(sprintf("same point chosen in %.0f%% of the runs; out-of-fold errors differ by %.2f%% (median), at most %.1f%%\n", 100 * mean(res$same), 100 * median(res$typical), 100 * max(res$worst)))
  cat(sprintf("time: %.0f s instead of %.0f s (%.2fx)\n", sum(res$secs_shared), sum(res$secs_own), sum(res$secs_own) / sum(res$secs_shared)))
  cat("share of the 18 points that had their own models, by problem (at least 1/3):\n"); print(round(sort(tapply(res$refitted, res$problem, mean)), 2))
}
