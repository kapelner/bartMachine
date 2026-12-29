#!/usr/bin/env Rscript
# When does drift hurt, and what helps? Whole sequences of updates (burn-in 50) with other seeds than mechanism.R; every arm is applied in every update of its sequence.
# Needs the library with experiment.patch and the data sets in datasets/. Usage: remedies.R <reps> [first seed] [arms, separated by commas] [cases, separated by commas]
args <- commandArgs(TRUE); base <- if (length(args) > 1) as.integer(args[2]) else 500000L; source(file.path(Sys.getenv("RUN_DIR"), "code", "common.R"))
arms <- list(as_is = c(), warm_1 = c(DRIFT_WARM = 1), warm_2 = c(DRIFT_WARM = 2), warm_5 = c(DRIFT_WARM = 5), hold_25 = c(DRIFT_HOLD = 25), burn_500 = c(),
  hold_10 = c(DRIFT_HOLD = 10), mix_50 = c(DRIFT_HOLD = 25, DRIFT_MIX = 50), mix_20 = c(DRIFT_HOLD = 25, DRIFT_MIX = 20))
real <- function(name, by, header = TRUE) function(seed) {
  set.seed(seed); d <- na.omit(read.csv(file.path("datasets", paste0(name, ".csv")), header = header)); names(d)[ncol(d)] <- "y"; d <- d[sample(nrow(d), min(nrow(d), 2000)), ]
  n <- round(0.8 * nrow(d)); X <- d[setdiff(names(d), "y")]; list(X = X[1:n, ], y = d$y[1:n], test = X[-(1:n), ], f = d$y[-(1:n)], n = n, by = names(X)[by]) }
many <- function(X) 2 * rowSums(X[, 1:15])
few <- function(p, by = "V1", ...) function(seed) c(simulate(seed, p = p, ...), by = by)
# V1 does not vary before the last chunk
constant <- function(seed) { d <- simulate(seed); i <- seq_len(0.8 * d$n); e <- d$y[i] - f_few(as.matrix(d$X[i, ])); d$X$V1[i] <- 0.1; d$y[i] <- f_few(as.matrix(d$X[i, ])) + e; c(d, by = NA) }
classes <- function(seed) { d <- simulate(seed, p = 100, f = function(X) (friedman(X) - 14) / 3); d$y <- factor(ifelse(d$y > 0, "yes", "no"), levels = c("yes", "no")); d$f <- pnorm(d$f); c(d, by = "V1") }
if (length(args) > 2) arms <- arms[strsplit(args[3], ",")[[1]]]
cases <- list(few_20 = few(20), few_50 = few(50), few_200 = few(200), few_500 = few(500), few_200_constant = constant, few_200_n3000 = few(200, n = 3000),
  friedman_10 = few(10, f = friedman), friedman_100 = few(100, f = friedman), friedman_100_V3 = few(100, "V3", f = friedman), many_200 = few(200, f = many), class_100 = classes,
  concrete = real("r_concretedata", 1), parkinsons = real("r_parkinsonsmotor", 1, FALSE), wine_white = real("r_wine_white", 1))
tasks <- rbind(data.frame(case = names(cases), chunks = 5, order = "drift"), data.frame(case = "few_200", chunks = 5, order = "random"),
  data.frame(case = c("few_200", "friedman_10", "friedman_100", "concrete", "parkinsons"), chunks = 20, order = "random"))
if (length(args) > 3) tasks <- tasks[tasks$case %in% strsplit(args[4], ",")[[1]], ]
tasks <- tasks[rep(seq_len(nrow(tasks)), as.integer(args[1])), ]; tasks$rep <- rep(seq_len(as.integer(args[1])), each = nrow(tasks) / as.integer(args[1]))
run_tasks(tasks, function(t) {
  seed <- base + 1000 * match(t$case, names(cases)) + t$rep; d <- cases[[t$case]](seed); by <- if (t$order == "drift" && !is.na(d$by)) d$by
  chunk <- chunks_of(d, t$chunks, by); tracked <- match(if (is.na(d$by)) "V1" else d$by, names(d$X))
  look <- function(arm, m, seconds) { p <- bart_machine_get_posterior(m, d$test)$y_hat_posterior_samples; v <- get_var_counts_over_chain(m, "splits")[, tracked]
    ends <- m$fit$split_concentrations; theta <- mean(ends[nrow(ends), ]); q <- ncol(d$X); splits <- sum(m$fit$num_leaves[nrow(ends), ]) / 4 - 50
    data.frame(arm, concentration = theta, prob_if_unused = theta / q / (theta + splits), error = sqrt(mean((rowMeans(p) - d$f)^2)), rhat = median(apply(p[1:100, ], 1, function(v) rhat(matrix(v, ncol = 4)))), splits_by = mean(v), min_splits_by = min(tapply(v, rep(1:4, each = length(v) / 4), mean)), seconds) }
  fit <- function(rows) bartMachine(d$X[rows, ], d$y[rows], num_chains = 4, seed = seed)
  s <- system.time(m <- fit(seq_len(d$n)))[[3]]; r <- list(look("full", m, s)); first <- fit(chunk[[1]]); r[[2]] <- look("first", first, NA)
  for (arm in if (t$chunks == 20) setdiff(names(arms), c("warm_2", "burn_500")) else names(arms)) {
    if (length(arms[[arm]])) do.call(Sys.setenv, as.list(arms[[arm]])); m <- first
    for (i in 2:t$chunks) s <- system.time(m <- bart_machine_update(m, d$X[chunk[[i]], ], d$y[chunk[[i]]], num_burn_in = if (arm == "burn_500") 500 else 50, seed = seed + i))[[3]]
    Sys.unsetenv(c("DRIFT_WARM", "DRIFT_HOLD", "DRIFT_MIX")); r[[length(r) + 1]] <- look(arm, m, s)
  }
  do.call(rbind, r)
})
