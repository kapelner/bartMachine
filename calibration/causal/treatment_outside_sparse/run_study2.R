# The second study: binary responses and real covariates. See "Second study" in README.md.
# Usage: Rscript run_study2.R <first replicate> <last replicate> <out dir> <data dir> [processes = 6] [minutes = 18]
# Resumable as run_study.R: one file per data set. <data dir> is filled by fetch_data.sh; nothing in it is run.
suppressPackageStartupMessages(library(bartMachine))
a <- commandArgs(TRUE); reps <- as.integer(a[1]):as.integer(a[2]); out <- a[3]; dir <- a[4]
processes <- if (length(a) > 4) as.integer(a[5]) else 6L; until <- Sys.time() + 60 * (if (length(a) > 5) as.numeric(a[6]) else 18)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
E <- c("none", "small", "large"); g <- function(...) expand.grid(..., stringsAsFactors = FALSE)
grid <- rbind(
  g(family = "sim-binary", source = "none", surface = "sparse", setting = c("randomized", "confounded", "targeted"), effect = E, n = c(500, 1000), p = c(20, 100)),
  g(family = "sim-rare", source = "none", surface = "sparse", setting = c("randomized", "confounded", "targeted"), effect = E, n = 1000, p = c(20, 100)),
  g(family = "real-x-continuous", source = c("ihdp", "acic", "crime"), surface = c("sparse", "dense"), setting = c("randomized", "targeted"), effect = E, n = 500, p = NA),
  g(family = "real-x-binary", source = c("ihdp", "acic", "crime"), surface = c("sparse", "dense"), setting = c("randomized", "targeted"), effect = E, n = 500, p = NA))
base_rate <- c("sim-binary" = 0.4, "sim-rare" = 0.1, "real-x-binary" = 0.4)            # P(y = 1) under control
target <- list("sim-binary" = c(small = 0.10, large = 0.25), "sim-rare" = c(small = 0.05, large = 0.12), "real-x-binary" = c(small = 0.10, large = 0.25))
std <- function(v) (v - mean(v)) / sd(v)
load_frame <- function(file) { e <- new.env(); x <- as.data.frame(e[[load(file.path(dir, file), e)[1]]]); stopifnot(is.data.frame(x)); x }
tables <- local({
  crime <- read.csv(file.path(dir, "crime/communities.data"), header = FALSE, na.strings = "?")[, -(1:5)]
  crime <- crime[, colSums(is.na(crime)) == 0]; crime <- crime[, -ncol(crime)]   # the last column is the response of the source
  ihdp <- load_frame("ihdp/ihdp.RData"); ihdp$treat <- NULL
  list(ihdp = ihdp, acic = load_frame("acic/input_2016.RData"), crime = crime) })
grid$p[is.na(grid$p)] <- vapply(tables[grid$source[is.na(grid$p)]], ncol, 0L)
ranks <- lapply(tables, function(x) lapply(x, function(v) if (is.factor(v)) v else (rank(v) - 0.5) / length(v)))   # ties: the average rank
varied <- lapply(tables, function(x) which(vapply(x, function(v) max(table(v)) < 0.95 * length(v), NA)))
# a constant and a shift on the scale of the log odds, so that the mean probability under control and the mean effect in a population are as wanted
calibrate <- function(index, by, rate, effect) {
  c0 <- uniroot(function(c) mean(plogis(c + index)) - rate, c(-20, 20))$root
  c(c0, if (effect == 0) 0 else uniroot(function(d) mean(plogis(c0 + index + d * by) - plogis(c0 + index)) - effect, c(0, 20))$root) }
sim_x <- function(setting, n) if (setting == "randomized") setNames(as.data.frame(matrix(runif(n * 5), n)), paste0("x", 1:5)) else
  data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rbinom(n, 1, 0.5), x5 = runif(n))
sim_mu <- function(setting, X) if (setting == "randomized") 10 * sin(pi * X$x1 * X$x2) + 20 * (X$x3 - 0.5)^2 + 10 * X$x4 + 5 * X$x5 else
  1 + 2 * sin(X$x1) + X$x2^2 / 2 + 2 * X$x3 * X$x4
set.seed(20261230)   # the population of each simulated setting: the mean and sd of mu and the two constants
constants <- lapply(seq_len(nrow(grid)), function(i) { s <- grid[i, ]; if (!startsWith(s$family, "sim")) return(NULL)
  X <- sim_x(s$setting, 1e5); mu <- sim_mu(s$setting, X); by <- if (s$effect == "large") (1 + X$x5) / 1.5 else rep(1, 1e5)
  c(mean(mu), sd(mu), calibrate(1.2 * std(mu), by, base_rate[[s$family]], if (s$effect == "none") 0 else target[[s$family]][[s$effect]])) })
simulated <- function(s, k) {   # the surfaces and assignments of run_study.R; P(y = 1) = plogis(c + 1.2 (mu - mean) / sd + d z), d larger with x5 for the large effect
  n <- s$n; X <- sim_x(s$setting, n); mu <- sim_mu(s$setting, X)
  e <- switch(s$setting, randomized = rep(0.5, n), confounded = pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2),
    targeted = 0.8 * pnorm(3 * std(mu) - 0.5 * X$x1) + 0.05 + runif(n) / 10)
  index <- k[3] + 1.2 * (mu - k[1]) / k[2]; by <- if (s$effect == "large") (1 + X$x5) / 1.5 else 1
  z <- rbinom(n, 1, e); p0 <- plogis(index); p1 <- plogis(index + k[4] * by)
  noise <- as.data.frame(matrix(runif(n * (s$p - 5)), n)); names(noise) <- paste0("u", seq_len(s$p - 5))
  list(X = cbind(X, noise), z = z, y = rbinom(n, 1, ifelse(z == 1, p1, p0)) == 1, tau = p1 - p0)
}
real_x <- function(s) {   # rows of a real table; a new response surface and assignment in every data set, both functions of the ranks of the covariates
  x <- tables[[s$source]]; u <- ranks[[s$source]]; can <- varied[[s$source]]
  part <- function(j, simple) { v <- u[[j]]; if (is.factor(v)) return(rnorm(nlevels(v))[as.integer(v)])
    switch(sample(if (simple) 2 else 4, 1), v, as.numeric(v > 0.6), 4 * (v - 0.5)^2, sin(2 * pi * v)) }
  scaled <- function(v) if (sd(v) > 0) std(v) else v
  sparse <- s$surface == "sparse"; active <- sample(can, if (sparse) 5 else round(length(can) / 2))
  mu <- Reduce(`+`, lapply(active, function(j) (if (sparse) sample(c(-1, 1), 1) * runif(1, 0.5, 1.5) else rnorm(1)) * scaled(part(j, !sparse))))
  if (sparse) mu <- mu + scaled(part(active[1], FALSE)) * scaled(part(active[2], FALSE))
  mu <- std(mu); other <- scaled(part(sample(setdiff(can, active), 1), FALSE))   # a covariate that only drives the assignment
  e <- if (s$setting == "randomized") rep(0.5, nrow(x)) else 0.05 + 0.9 * pnorm(0.6 * mu + 0.4 * other)
  first <- u[[active[which(!vapply(u[active], is.factor, NA))[1]]]]; by <- if (s$effect == "large") 0.5 + first else rep(1, nrow(x))
  rows <- sample(nrow(x), s$n); z <- rbinom(s$n, 1, e[rows])
  if (s$family == "real-x-binary") {
    k <- calibrate(1.2 * mu, by, base_rate[[s$family]], if (s$effect == "none") 0 else target[[s$family]][[s$effect]])
    p0 <- plogis(k[1] + 1.2 * mu); p1 <- plogis(k[1] + 1.2 * mu + k[2] * by)
    y <- rbinom(s$n, 1, ifelse(z == 1, p1[rows], p0[rows])) == 1; tau <- (p1 - p0)[rows]
  } else { tau <- (c(none = 0, small = 0.3, large = 1)[[s$effect]] * by)[rows]; y <- 2 * mu[rows] + tau * z + rnorm(s$n) }
  X <- droplevels(x[rows, ]); X <- X[, vapply(X, function(v) length(unique(v)) > 1, NA)]; rownames(X) <- NULL
  list(X = X, z = z, y = y, tau = tau)
}
one <- function(i, r) {
  file <- file.path(out, sprintf("part_%03d_%03d.csv", i, r))
  if (file.exists(file) || Sys.time() > until) return(NULL)
  set_bart_machine_num_cores(1, verbose = FALSE)
  s <- grid[i, ]; set.seed(10000000 + 10000 * i + r); d <- if (startsWith(s$family, "sim")) simulated(s, constants[[i]]) else real_x(s)
  u <- 1 / (ncol(d$X) + 2)   # the treatment's share with uniform splits: a factor counts once, as its dummies share the weight of one covariate
  arms <- list(sparse = list(sparse = TRUE), uniform = list(sparse = FALSE),
    exempt_u_ps = list(sparse = TRUE, .fixed_split_shares = c(treatment = u, propensity_score = u)))
  rows <- do.call(rbind, lapply(names(arms), function(arm) {
    t <- system.time(f <- do.call(bart_machine_causal, c(list(d$X, d$z, d$y, num_chains = 4, seed = r), arms[[arm]])))[[3]]
    ate <- colMeans(f$cate_draws); q <- quantile(ate, c(0.025, 0.975), names = FALSE)
    data.frame(s, rep = r, arm = arm, est = mean(ate), truth = mean(d$tau), lower = q[1], upper = q[2],
      pehe = sqrt(mean((rowMeans(f$cate_draws) - d$tau)^2)), events = if (is.logical(d$y)) mean(d$y) else NA, treated = mean(d$z), secs = t)
  }))
  write.csv(rows, paste0(file, ".tmp"), row.names = FALSE); file.rename(paste0(file, ".tmp"), file)
}
jobs <- expand.grid(i = seq_len(nrow(grid)), r = reps)
done <- parallel::mclapply(seq_len(nrow(jobs)), function(k) one(jobs$i[k], jobs$r[k]), mc.cores = processes, mc.preschedule = FALSE)
failed <- vapply(done, inherits, NA, "try-error"); if (any(failed)) print(done[failed][[1]])
cat(length(list.files(out, "^part_.*csv$")), "of", nrow(grid) * length(reps), "data sets  failed now:", sum(failed), "\n")
