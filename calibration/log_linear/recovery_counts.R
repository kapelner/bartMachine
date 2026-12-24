#!/usr/bin/env Rscript
# Do the count models recover known rates? n = 500 training rows, 5 uniform predictors, exposures between 0.5 and 2, the rate mu exp(sin(pi x1 x2) + x3 - 1),
# for a small and a larger overall rate mu, Poisson and negative binomial (kappa = 2). Over the replicates, at 500 new rows: the RMSE and the bias of
# log(rate), the coverage of the 95% credible intervals of the rate and of the 95% prediction intervals of a new count, the RMSE of the constant rate and of
# a Poisson GLM with linear terms on the same data, and the seconds per fit. Defaults of the package (50 trees).
# Usage: Rscript recovery_counts.R <library> [replicates = 20] [out.csv]
args <- commandArgs(trailingOnly = TRUE)
suppressMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
REPS <- if (length(args) > 1) as.integer(args[2]) else 20L
set_bart_machine_num_cores(as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")), verbose = FALSE)
KAPPA <- 2
rows <- list()
for (truth in c("poisson", "negative_binomial")) for (mu in c(0.5, 5)) for (r in seq_len(REPS)) {
  set.seed(1000 * r + 10 * (truth == "poisson") + (mu == 5))
  n <- 500
  X <- as.data.frame(matrix(runif(2 * n * 5), 2 * n)); names(X) <- paste0("x", 1 : 5)
  e <- runif(2 * n, 0.5, 2)
  rate <- mu * exp(sin(pi * X$x1 * X$x2) + X$x3 - 1)
  y <- if (truth == "poisson") rpois(2 * n, e * rate) else rnbinom(2 * n, mu = e * rate, size = KAPPA)
  a <- seq_len(n); b <- n + a
  g <- exp(as.matrix(cbind(1, X[b, ])) %*% coef(glm(y[a] ~ ., poisson, X[a, ], offset = log(e[a]))))
  for (family in c("poisson", "negative_binomial")) {
    secs <- system.time(m <- bart_machine_count(X[a, ], y[a], family = family, exposure = e[a], seed = r, num_chains = 4))[["elapsed"]]
    p <- predict(m, X[b, ], exposure = e[b])$summary
    mean_true <- e[b] * rate[b]
    k <- if (family == "poisson") c(NA, NA) else quantile(m$dispersion, c(0.025, 0.975))
    rows[[length(rows) + 1]] <- data.frame(truth, mu, family, rep = r, rmse_log = sqrt(mean(log(p$y_hat / mean_true)^2)), bias_log = mean(log(p$y_hat / mean_true)),
      rmse_constant = sqrt(mean(log(sum(y[a]) / sum(e[a]) / rate[b])^2)), rmse_glm = sqrt(mean(log(g / rate[b])^2)),
      cov_ci = mean(p$ci_lower <= mean_true & mean_true <= p$ci_upper), cov_pi = mean(p$pi_lower <= y[b] & y[b] <= p$pi_upper),
      kappa_covered = if (truth == "poisson") NA else unname(k[1] <= KAPPA & KAPPA <= k[2]), prior_sd = m$prior_sd, secs)
  }
}
d <- do.call(rbind, rows)
if (length(args) > 2) write.csv(d, args[3], row.names = FALSE)
s <- aggregate(cbind(rmse_log, bias_log, rmse_constant, rmse_glm, cov_ci, cov_pi, prior_sd, secs) ~ family + mu + truth, d, mean)
s$rmse_log_se <- aggregate(rmse_log ~ family + mu + truth, d, function(v) sd(v) / sqrt(length(v)))$rmse_log
s$cov_ci_se <- aggregate(cov_ci ~ family + mu + truth, d, function(v) sd(v) / sqrt(length(v)))$cov_ci
print(format(s, digits = 3), row.names = FALSE)
cat("kappa in its 95% interval, negative binomial fits of negative binomial counts:", mean(d$kappa_covered[d$family == "negative_binomial"], na.rm = TRUE), "\n")
