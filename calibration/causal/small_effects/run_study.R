# Does sparse = TRUE shrink small average effects in bart_machine_causal()? It was the default there when this was run. See README.md.
# Usage: Rscript run_study.R <first replicate> <last replicate> <out dir>; appends to <out dir>/part_<first replicate>.csv
# Each data set is fit with sparse = TRUE and FALSE, with the estimated propensity score (the default) and without. Other settings are the defaults,
# but with 4 chains whatever the machine. The truth is the average effect of the sample.
suppressPackageStartupMessages(library(bartMachine)); set_bart_machine_num_cores(1, verbose = FALSE)
a <- commandArgs(TRUE); reps <- as.integer(a[1]):as.integer(a[2]); file <- file.path(a[3], sprintf("part_%03d.csv", reps[1]))
grid <- expand.grid(setting = c("randomized", "confounded", "targeted"), effect = c("0", "0.5", "1.5"), n = c(200, 500), p = c(5, 20), stringsAsFactors = FALSE)
simulate <- function(g) {   # randomized: Friedman's function, a coin flip; the others: the surfaces of calibration/causal/run_study.R
  n <- g$n; noise <- as.data.frame(matrix(runif(n * (g$p - 5)), n)); if (g$p > 5) names(noise) <- paste0("u", seq_len(g$p - 5))
  if (g$setting == "randomized") {
    X <- as.data.frame(matrix(runif(n * 5), n)); names(X) <- paste0("x", 1:5)
    mu <- 10 * sin(pi * X$x1 * X$x2) + 20 * (X$x3 - 0.5)^2 + 10 * X$x4 + 5 * X$x5; e <- rep(0.5, n)
  } else {
    X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rbinom(n, 1, 0.5), x5 = runif(n))
    mu <- 1 + 2 * sin(X$x1) + X$x2^2 / 2 + 2 * X$x3 * X$x4
    e <- if (g$setting == "confounded") pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2) else 0.8 * pnorm(3 * (mu - mean(mu)) / sd(mu) - 0.5 * X$x1) + 0.05 + runif(n) / 10
  }
  tau <- if (g$effect == "1.5") 1 + X$x5 else rep(as.numeric(g$effect), n)   # 1.5: from 1 to 2, by x5
  z <- rbinom(n, 1, e); if (g$p > 5) X <- cbind(X, noise)
  list(X = X, z = z, y = mu + tau * z + rnorm(n), truth = mean(tau), tau = tau)
}
for (r in reps) for (i in seq_len(nrow(grid))) {
  g <- grid[i, ]; set.seed(100000 * i + r); d <- simulate(g)
  for (ps in c(TRUE, FALSE)) for (sp in c(TRUE, FALSE)) {
    t <- system.time(f <- bart_machine_causal(d$X, d$z, d$y, propensity = ps, sparse = sp, num_chains = 4, seed = r))[[3]]
    ate <- colMeans(f$cate_draws); q <- quantile(ate, c(0.025, 0.975), names = FALSE)
    row <- data.frame(g, rep = r, propensity = ps, sparse = sp, est = mean(ate), truth = d$truth, lower = q[1], upper = q[2],
                      pehe = sqrt(mean((rowMeans(f$cate_draws) - d$tau)^2)), secs = t)
    write.table(row, file, sep = ",", row.names = FALSE, col.names = !file.exists(file), append = file.exists(file))
  }
}
