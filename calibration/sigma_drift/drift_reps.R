#!/usr/bin/env Rscript
# Over many Friedman #1 data sets (n = 200 or as given, p = 10, true sigma^2 = 1): the default burn-in (250) against a long one
# (20,000), with the defaults and with other settings. Per data set and setting: the mean of the kept sigma^2 draws, the RMSE
# of the posterior mean against f and the coverage of 95% prediction intervals for new y on 1000 test points.
# Usage: Rscript drift_reps.R <out.csv> [reps = 20] [n = 200]
args <- commandArgs(trailingOnly = TRUE)
out <- args[1]; reps <- if (length(args) > 1) as.integer(args[2]) else 20L; n <- if (length(args) > 2) as.integer(args[3]) else 200L
suppressMessages(library(bartMachine))
set_bart_machine_num_cores(as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")), verbose = FALSE)
friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
settings <- list(
  default = list(), m200 = list(num_trees = 200),
  nu10_q75 = list(nu = 10, q = 0.75), sparse = list(sparse = TRUE))
rows <- list()
for (r in seq_len(reps)) {
  set.seed(1000 + r); X <- as.data.frame(matrix(runif(n * 10), n)); f <- friedman(X); y <- f + rnorm(n)
  Xt <- as.data.frame(matrix(runif(1000 * 10), 1000)); ft <- friedman(Xt); yt <- ft + rnorm(1000)
  for (s in names(settings)) for (b in c(250L, 20000L)) {
    t0 <- proc.time()[["elapsed"]]
    m <- do.call(bartMachine, c(list(X, y, num_burn_in = b, num_samples = 1000, num_chains = 4, seed = r, verbose = FALSE), settings[[s]]))
    pint <- calc_prediction_intervals(m, Xt)
    yhat <- predict(m, Xt)
    sig <- matrix(m$fit$kept_sigsqs, ncol = 4)
    rows[[length(rows) + 1]] <- data.frame(rep = r, n = n, setting = s, burn_in = b, sigsq = mean(sig), sigsq_chain_sd = sd(colMeans(sig)),
      rmse_f = sqrt(mean((yhat - ft)^2)), cov_pi = mean(yt >= pint[, 1] & yt <= pint[, 2]), width_pi = mean(pint[, 2] - pint[, 1]),
      secs = proc.time()[["elapsed"]] - t0)
  }
  write.csv(do.call(rbind, rows), out, row.names = FALSE)
  cat("rep", r, "done\n")
}
d <- do.call(rbind, rows)
agg <- aggregate(cbind(sigsq, rmse_f, cov_pi, width_pi) ~ setting + burn_in, d, function(v) mean(v))
se <- aggregate(cbind(sigsq, rmse_f, cov_pi, width_pi) ~ setting + burn_in, d, function(v) sd(v) / sqrt(length(v)))
print(cbind(agg, se = se[, -(1:2)]), digits = 3)
