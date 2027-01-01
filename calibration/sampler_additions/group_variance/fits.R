#!/usr/bin/env Rscript
# bartMachine's interval of tau^2 on the data of run_grouped() (calibration/study_sampler.R; replicates 1 to 100 are the study's own data sets).
# Usage: Rscript fits.R OUT_DIR DESIGN PRIOR FROM TO [long]
#   DESIGN n-G-tau2, e.g. 500-20-1.  PRIOR "default" or "shape,share": InvGamma(shape, share * s0), s0 = sig_sq_est; no engine code is changed,
#   the engine already reads both numbers.  long: 20 times as many draws after a burn-in of 5,000.
# A row per replicate is appended to OUT_DIR/DESIGN_PRIOR[_long].csv; replicates already there are skipped, so a chunk can be run again.
suppressPackageStartupMessages(library(bartMachine))
args <- commandArgs(trailingOnly = TRUE)
design <- as.numeric(strsplit(args[2], "-")[[1]]); n <- design[1]; G <- design[2]; TAU2 <- design[3]
prior <- args[3]; long <- "long" %in% args[-(1:5)]
WORKERS <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")); set_bart_machine_num_cores(1)
N_TEST <- 1000L; DRAWS <- if (long) 20000L else 1000L; BURN <- if (long) 5000L else 250L
file <- file.path(args[1], paste0(args[2], "_", prior, if (long) "_long", ".csv"))

change <- NULL  # the shape and rate (on the scale of the transformed response) given to the engine
if (prior != "default") {
  original <- bartMachine:::additions_for_engine
  assignInNamespace("additions_for_engine", function(...) c(original(...), change), "bartMachine")
}
quantiles <- function(x, w = rep(1, length(x))) { o <- order(x); cdf <- cumsum(w[o]) / sum(w); x[o][c(which(cdf >= 0.025)[1], which(cdf >= 0.975)[1])] }

one <- function(r) {
  # the study's seeds for its 100 replicates, others beyond them
  seed <- if (r <= 100 && G == 20 && TAU2 == 1) 2310000L + 100L * match(n, c(500, 2000)) + r else 50000000L + 10000L * match(n, c(500, 2000)) + r
  set.seed(seed)
  b <- rnorm(G) * sqrt(TAU2); labels <- sprintf("g%02d", seq_len(G))
  X <- as.data.frame(matrix(runif((n + N_TEST) * 5), ncol = 5)); names(X) <- paste0("X", 1 : 5)
  X$g <- factor(sample(labels, n + N_TEST, TRUE), levels = labels)
  f <- 10 * sin(pi * X$X1 * X$X2) + 5 * X$X3 + b[as.integer(X$g)]
  y <- f + rnorm(n + N_TEST)
  tr <- seq_len(n); te <- n + seq_len(N_TEST)
  s0 <- var(resid(lm(y ~ X1 + X2 + X3 + X4 + X5, data.frame(X, y)[tr, ])))
  shape <- 1; rate <- s0
  if (prior != "default") {
    p <- as.numeric(strsplit(prior, ",")[[1]]); shape <- p[1]; rate <- p[2] * s0
    change <<- list(group_var_shape = shape, group_var_rate = rate / diff(range(y[tr]))^2)
  }
  seconds <- system.time(m <- bartMachine(X[tr, ], y[tr], num_trees = 200, num_burn_in = BURN, num_samples = DRAWS, num_chains = 4, seed = seed,
    verbose = FALSE, random_intercepts = "g"))[["elapsed"]]
  stopifnot(abs(m$sig_sq_est / s0 - 1) < 1e-6)
  lp <- get_linear_part(m); t2 <- lp$tau_sq; B <- lp$random_intercepts; ci <- quantile(t2, c(0.025, 0.975), names = FALSE)
  present <- colnames(B); b_in <- b[match(present, labels)]; k <- length(present)
  chains <- matrix(t2, ncol = 4)
  # tau^2 is the last draw of a sweep: given the intercepts of the same draw, (rate + sum b^2 / 2) / tau^2 ~ Gamma(shape + G / 2, 1), independent over the draws
  pit <- pgamma((rate + rowSums(B^2) / 2) / t2, shape + k / 2)
  # what the same prior gives when the intercepts are known
  ideal <- (rate + sum(b_in^2) / 2) / qgamma(c(0.975, 0.025), shape + k / 2)
  row <- data.frame(r, s0, realized = mean(b_in^2), tau_mean = mean(t2), lo = ci[1], hi = ci[2], ideal_mean = (rate + sum(b_in^2) / 2) / (shape + k / 2 - 1),
    ideal_lo = ideal[1], ideal_hi = ideal[2], rhat = posterior::rhat(chains), ess_bulk = posterior::ess_bulk(chains), ess_tail = posterior::ess_tail(chains),
    ks_p = suppressWarnings(ks.test(pit, "punif")$p.value), sum_b2 = mean(rowSums(B^2)), sum_var_b = sum(apply(B, 2, var)), mean_b_error = mean(B) - mean(b_in),
    rmse_b = sqrt(mean((colMeans(B) - b_in)^2)), seconds)
  if (prior != "default") {  # other priors by importance weights: they enter the posterior through tau^2 only
    ln_now <- -(shape + 1) * log(t2) - rate / t2
    for (alt in c("hc", "ht3")) {
      lw <- (if (alt == "hc") -0.5 * log(t2) - log1p(t2 / s0) else -0.5 * log(t2) - 2 * log1p(t2 / (3 * s0))) - ln_now
      w <- exp(lw - max(lw)); q <- quantiles(t2, w)
      row[paste0(alt, c("_mean", "_lo", "_hi", "_ess"))] <- c(weighted.mean(t2, w), q, sum(w)^2 / sum(w^2))
    }
  }
  if (!long) {
    post <- bart_machine_get_posterior(m, X[te, ]); q <- t(apply(post$y_hat_posterior_samples, 1, quantile, c(0.025, 0.975)))
    pint <- calc_prediction_intervals(m, X[te, ])
    row <- cbind(row, rmse_f = sqrt(mean((post$y_hat - f[te])^2)), ci_coverage = mean(q[, 1] <= f[te] & f[te] <= q[, 2]), ci_width = mean(q[, 2] - q[, 1]),
      pi_coverage = mean(pint[, 1] <= y[te] & y[te] <= pint[, 2]), pi_width = mean(pint[, 2] - pint[, 1]))
  }
  row
}
todo <- as.integer(args[4]) : as.integer(args[5])
if (file.exists(file)) todo <- setdiff(todo, read.csv(file)$r)
for (batch in split(todo, ceiling(seq_along(todo) / (4 * WORKERS)))) {
  rows <- parallel::mclapply(batch, one, mc.cores = WORKERS, mc.preschedule = FALSE)
  bad <- vapply(rows, inherits, NA, "try-error"); if (any(bad)) stop(rows[[which(bad)[1]]])
  write.table(do.call(rbind, rows), file, append = file.exists(file), sep = ",", row.names = FALSE, col.names = !file.exists(file))
}
cat("done", basename(file), length(todo), "\n")
