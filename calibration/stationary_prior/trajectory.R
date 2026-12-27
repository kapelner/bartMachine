#!/usr/bin/env Rscript
# How long is long enough? 4 chains of SWEEPS sweeps for every arm on a few simulated data sets, keeping every 100th sweep. Per window of
# SWEEPS / 20 sweeps, all chains pooled: the test RMSE of f (or of P(y = 1 | x)), the coverage of 95% prediction intervals, the mean of sigma^2. Window 0 is the default run
# (250 + 250 sweeps per chain), window -1 the pooled second half of the chains.
# Usage: trajectory.R <out dir> <repository root> <sweeps> [reps] [arms, comma-separated]
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "common.R")); load_study_definitions(args[2])
SWEEPS <- as.integer(args[3]); REPS <- if (length(args) > 3) as.integer(args[4]) else 2L
arms <- if (length(args) > 4) strsplit(args[5], ",")[[1]] else names(ARMS)
cells <- rbind(expand.grid(sim = c("sim-friedman", "sim-step"), n = c(1000L, 200L), setting = "regression", stringsAsFactors = FALSE),
  data.frame(sim = "sim-friedman", n = c(1000L, 200L), setting = "classification"))
units <- list()
for (r in seq_len(REPS)) for (i in seq_len(nrow(cells)))
  units[[length(units) + 1]] <- c(as.list(cells[i, ]), rep = r, id = paste(cells$sim[i], cells$setting[i], cells$n[i], r, sep = "_"))
units <- units[order(-vapply(units, function(u) u$n * (1 + (u$setting == "regression")), numeric(1)))]
KEPT <- 1000L; NW <- 20L
one_arm <- function(u) {
  d <- simulate(u$sim, u$n, 6000000L + 10000L * match(u$sim, names(dgps)) + u$n + u$rep, 1000L, u$setting)
  reg <- u$setting == "regression"
  yy <- if (reg) d$y else factor(d$y, levels = 0:1)
  stat <- function(post, sig) {
    mu <- rowMeans(post)
    cov <- NA
    if (reg) { e <- post + rep(sqrt(sig), each = nrow(post)) * rnorm(length(post)); q <- apply(e, 1, quantile, c(0.025, 0.975)); cov <- mean(d$yt >= q[1, ] & d$yt <= q[2, ]) }
    c(rmse = sqrt(mean((mu - d$ft)^2)), cov_pi = cov, sigsq = mean(sig))
  }
  one <- function(m) {
    post <- bart_machine_get_posterior(m, d$Xt)$y_hat_posterior_samples
    if (!reg && m$y_levels[1] != "1") post <- 1 - post
    list(post = post, sig = if (reg) m$fit$kept_sigsqs else rep(NA_real_, ncol(post)))
  }
  s <- one(fit_arm(d$X, yy, u$arm, 250L, u$rep))
  rows <- list(c(window = 0, stat(s$post, s$sig)))
  m <- fit_arm(d$X, yy, u$arm, 250L, u$rep, num_samples = 4L * KEPT, thin = SWEEPS %/% KEPT)
  s <- one(m); size <- as.numeric(object.size(m)); rm(m)
  within <- rep(seq_len(KEPT), 4)
  for (w in seq_len(NW)) { i <- which(ceiling(within / (KEPT / NW)) == w); rows[[w + 1]] <- c(window = w, stat(s$post[, i], s$sig[i])) }
  i <- which(within > KEPT / 2); rows[[NW + 2]] <- c(window = -1, stat(s$post[, i], s$sig[i]))
  cbind(data.frame(sim = u$sim, setting = u$setting, n = u$n, arm = u$arm, rep = u$rep, sweeps = SWEEPS), do.call(rbind, rows))
}
unit <- function(u) do.call(rbind, lapply(if (u$setting == "regression") arms else intersect(arms, CLASS_ARMS), function(a) one_arm(c(u, arm = a))))
run_units(units, unit, args[1])
