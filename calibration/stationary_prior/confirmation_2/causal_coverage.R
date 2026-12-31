#!/usr/bin/env Rscript
# Part (c): why do the 95% intervals of the individual causal effects cover too little with 200 trees and alpha = 0.3?
# The data sets are those of sim-causal (../../study_wrappers.R, simulate_causal()) with the heterogeneity of the effect scaled by h:
# tau(x) = 1.5 + h (0.5 x2 + x5 - 0.5), h = 1 being the study's. Arms change one thing at a time. The effects are estimated at 300 fixed new units, the same in
# all replicates, so that bias and sampling variance can be told apart at every unit. One unit of work = one data set with all arms.
# Usage, through ../run_chunks.sh: causal_coverage.R <out dir> <repository root> <replicates, e.g. 1-100> [set of arms: main|long]
args <- commandArgs(trailingOnly = TRUE)
source(file.path(args[2], "calibration", "stationary_prior", "common.R"))
r <- as.integer(strsplit(args[3], "-")[[1]]); reps <- r[1]:r[length(r)]
set_ <- if (length(args) > 3) args[4] else "main"
# P(root splits), P(child splits): 0.95, 0.2375 today; 0.3, 0.075 with alpha = 0.3
CAUSAL_ARMS <- list(
  base            = list(),
  m50_a30         = list(num_trees = 50, alpha = 0.3),
  m200            = list(num_trees = 200),
  m200_a30        = list(num_trees = 200, alpha = 0.3),
  m200_a30_deep   = list(num_trees = 200, alpha = 0.3, beta = 0.337),    # root 0.3, child 0.2375: few splits at the root, today's chance of a second split
  m200_shallow    = list(num_trees = 200, alpha = 0.95, beta = 3.663),   # root 0.95, child 0.075: today's root, the candidate's chance of a second split
  base_sparse     = list(sparse = TRUE),
  m200_a30_sparse = list(num_trees = 200, alpha = 0.3, sparse = TRUE),
  m200_a30_k1     = list(num_trees = 200, alpha = 0.3, k = 1),           # leaves twice as wide a priori
  bcf             = list(method = "bcf"))                                # a forest of its own for the effect, its own defaults
if (set_ == "long") CAUSAL_ARMS <- lapply(CAUSAL_ARMS[c("base", "m200_a30")], c, list(num_burn_in = 20000))
SETTINGS <- list(hill_h0 = list("hill", 0, 500), hill_h1 = list("hill", 1, 500), hill_h2 = list("hill", 2, 500), targeted_h1 = list("targeted", 1, 500), binary_h1 = list("binary", 1, 500), hill_h1_n2000 = list("hill", 1, 2000))
if (set_ == "long") SETTINGS <- SETTINGS["hill_h1"]
covariates <- function(n) data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rbinom(n, 1, 0.5), x5 = runif(n))
truth <- function(X, setting, h) {
  mu <- 1 + 2 * sin(X$x1) + X$x2^2 / 2 + 2 * X$x3 * X$x4; tau <- 1.5 + h * (0.5 * X$x2 + X$x5 - 0.5)
  if (setting == "binary") { a <- (mu - 2) / 2; b <- a + tau / 2; list(mu = mu, a = a, b = b, ite = pnorm(b) - pnorm(a), f0 = pnorm(a)) } else list(mu = mu, tau = tau, ite = tau, f0 = mu)
}
set.seed(1300000L); X_new <- covariates(300)
units <- list()
for (i in reps) for (s in names(SETTINGS)) units[[length(units) + 1]] <- list(setting = s, rep = i, id = paste(s, set_, sprintf("%03d", i), sep = "__"))
run_units(units, function(u) {
  s <- SETTINGS[[u$setting]]; n <- s[[3]]; seed <- 1300000L + 1000L * match(s[[1]], c("hill", "targeted", "binary")) + 100000L * (n > 500) + u$rep
  set.seed(seed)  # the same covariates, treatments and errors for every h
  X <- covariates(n); t <- truth(X, s[[1]], s[[2]])
  e <- if (s[[1]] == "targeted") 0.8 * pnorm(3 * (t$mu - mean(t$mu)) / sd(t$mu) - 0.5 * X$x1) + 0.05 + runif(n) / 10 else pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2)
  z <- rbinom(n, 1, e)
  y <- if (s[[1]] == "binary") factor(rbinom(n, 1, pnorm(ifelse(z == 1, t$b, t$a))), levels = 0:1) else t$mu + t$tau * z + rnorm(n)
  tn <- truth(X_new, s[[1]], s[[2]])
  arms <- if (s[[1]] == "binary") CAUSAL_ARMS[names(CAUSAL_ARMS) != "bcf"] else CAUSAL_ARMS
  do.call(rbind, lapply(names(arms), function(a) {
    t0 <- proc.time()[["elapsed"]]
    m <- do.call(bart_machine_causal, c(list(X = X, treatment = z, y = y, num_chains = 4, seed = seed), arms[[a]]))
    secs <- proc.time()[["elapsed"]] - t0
    q <- predict(m, X_new); d <- q$cate_draws; avg <- colMeans(d); dev <- sweep(d, 2, avg)  # effect = average over the new units + deviation from it
    ci <- apply(d, 1, quantile, c(0.025, 0.975)); cd <- apply(dev, 1, quantile, c(0.025, 0.975))
    data.frame(setting = u$setting, rep = u$rep, arm = a, unit = seq_len(nrow(X_new)), truth = tn$ite, mean = rowMeans(d), sd = apply(d, 1, sd), lo = ci[1, ], hi = ci[2, ],
      dev_sd = apply(dev, 1, sd), dev_lo = cd[1, ], dev_hi = cd[2, ], avg = mean(avg), avg_sd = sd(avg), f0 = tn$f0, f0_hat = q$mu_0,
      cov_train = mean(m$cate_draws |> apply(1, quantile, c(0.025, 0.975)) |> (\(v) v[1, ] <= t$ite & t$ite <= v[2, ])()), secs = secs)
  }))
}, args[1])
