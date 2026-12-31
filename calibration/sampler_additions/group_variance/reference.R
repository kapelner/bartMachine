#!/usr/bin/env Rscript
# What an ideal analysis covers, without BART: the interval of tau^2 with (a) the intercepts known, (b) y - f known (group means with the noise
# variance 1 known), under bartMachine's prior and others. Data as in run_grouped() of calibration/study_sampler.R.
# Usage: Rscript reference.R OUT.csv [replicates = 4000] [cores = 6]
args <- commandArgs(trailingOnly = TRUE)
out <- args[1]; REPS <- if (length(args) > 1) as.integer(args[2]) else 4000L; CORES <- if (length(args) > 2) as.integer(args[3]) else 6L

LT <- seq(log(1e-5), log(1e4), length.out = 4001)  # grid of log tau^2
T2 <- exp(LT)
ln_ig <- function(a, r) -a * LT - r / T2                    # inverse gamma, as a density of log tau^2 (constants left out)
PRIORS <- list(  # given s0; each the log density of log tau^2
  "IG(1, s0), the package's" = function(s0) ln_ig(1, s0),
  "IG(1, 0.1 s0)" = function(s0) ln_ig(1, 0.1 * s0),
  "IG(0.5, 0.05 s0)" = function(s0) ln_ig(0.5, 0.05 * s0),
  "IG(0.01, 0.01)" = function(s0) ln_ig(0.01, 0.01),
  "half-Cauchy(sqrt(s0)) on tau" = function(s0) 0.5 * LT - log1p(T2 / s0),
  "half-t3(sqrt(s0)) on tau" = function(s0) 0.5 * LT - 2 * log1p(T2 / (3 * s0)),
  "uniform on tau" = function(s0) 0.5 * LT)
ln_lik <- function(means, vars) { v <- outer(T2, vars, "+"); -0.5 * rowSums(log(v)) - 0.5 * as.vector((1 / v) %*% means^2) }
summarize <- function(lp) { p <- exp(lp - max(lp)); p <- p / sum(p); cdf <- cumsum(p); c(mean = sum(p * T2), lo = T2[which(cdf >= 0.025)[1]], hi = T2[which(cdf >= 0.975)[1]]) }

one <- function(r, n, G, tau2) {
  set.seed(7000000L + r)
  b <- rnorm(G, 0, sqrt(tau2)); g <- sample(G, n, TRUE); X <- matrix(runif(n * 5), n); e <- rnorm(n)
  y <- 10 * sin(pi * X[, 1] * X[, 2]) + 5 * X[, 3] + b[g] + e
  s0 <- sum(.lm.fit(cbind(1, X), y)$residuals^2) / (n - 1)  # as sig_sq_est
  size <- tabulate(g, G); means <- as.vector(tapply(b[g] + e, factor(g, seq_len(G)), mean)); have <- size > 0
  known <- ln_lik(b, rep(0, G)); noisy <- ln_lik(means[have], 1 / size[have])
  do.call(rbind, lapply(names(PRIORS), function(p) { lp <- PRIORS[[p]](s0)
    k <- summarize(known + lp); m <- summarize(noisy + lp)
    data.frame(n, G, tau2, prior = p, given = c("intercepts", "y - f"), s0, realized = mean(b^2), rbind(k, m)) }))
}
settings <- rbind(expand.grid(n = c(500, 2000), G = 20, tau2 = c(0.1, 1, 4)), expand.grid(n = 500, G = c(5, 100), tau2 = c(0.1, 1)))
res <- do.call(rbind, lapply(seq_len(nrow(settings)), function(i) with(settings[i, ], {
  d <- do.call(rbind, parallel::mclapply(seq_len(REPS), one, n = n, G = G, tau2 = tau2, mc.cores = CORES))
  do.call(rbind, lapply(split(d, list(d$prior, d$given), drop = TRUE), function(s) data.frame(n, G, tau2, prior = s$prior[1], given = s$given[1], reps = nrow(s),
    s0 = mean(s$s0), coverage = mean(s$lo <= tau2 & tau2 <= s$hi), above = mean(s$lo > tau2), below = mean(s$hi < tau2),
    coverage_realized = mean(s$lo <= s$realized & s$realized <= s$hi), post_mean = mean(s$mean), median_width = median(s$hi - s$lo)))) })))
res$se <- sqrt(res$coverage * (1 - res$coverage) / res$reps)
num <- vapply(res, is.numeric, NA); res[num] <- lapply(res[num], round, 4)
write.csv(res[order(res$G, res$n, res$tau2, res$given), ], out, row.names = FALSE)
