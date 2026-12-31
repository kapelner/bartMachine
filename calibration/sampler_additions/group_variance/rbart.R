#!/usr/bin/env Rscript
# tau^2 of dbarts::rbart_vi with bartMachine's prior (fit_predict_sp_ri_rbart of calibration/study_sampler.R), on the study's data sets, n = 500.
# Usage: Rscript rbart.R OUT.csv FROM TO     (from the root of the repository; rows are appended)
suppressPackageStartupMessages(library(bartMachine))
args <- commandArgs(trailingOnly = TRUE); set_bart_machine_num_cores(1)
source("calibration/study_sampler.R")
NUM_TREES <- 200; BURN_IN <- 250; ITER <- 1000; NUM_CHAINS <- 4L; n <- 500L; G <- 20L
rows <- parallel::mclapply(as.integer(args[2]) : as.integer(args[3]), function(r) {
  seed <- 2310100L + r; set.seed(seed)
  b <- rnorm(G); X <- as.data.frame(matrix(runif((n + N_TEST) * 5), ncol = 5)); names(X) <- paste0("X", 1 : 5)
  X$g <- factor(sample(sprintf("g%02d", seq_len(G)), n + N_TEST, TRUE), levels = sprintf("g%02d", seq_len(G)))
  y <- 10 * sin(pi * X$X1 * X$X2) + 5 * X$X3 + b[as.integer(X$g)] + rnorm(n + N_TEST); tr <- seq_len(n)
  inputs <- list(X = X[tr, ], y = y[tr], X_test = X[n + 1:10, ])
  m <- fit_predict_sp_ri_matched(inputs, NULL, NULL, seed, "", 1); inputs$sig_sq_est <- m$sig_sq_est
  rb <- fit_predict_sp_ri_rbart(inputs, NULL, NULL, seed, "", 1)
  s <- function(t2, name) setNames(data.frame(mean(t2), quantile(t2, 0.025), quantile(t2, 0.975)), paste0(name, c("_mean", "_lo", "_hi")))
  cbind(r, realized = mean(b^2), s(get_linear_part(m)$tau_sq, "bartMachine"), s(as.vector(rb$tau)^2, "rbart_vi"), row.names = NULL)
}, mc.cores = as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")), mc.preschedule = FALSE)
write.table(do.call(rbind, rows), args[1], append = file.exists(args[1]), sep = ",", row.names = FALSE, col.names = !file.exists(args[1]))
