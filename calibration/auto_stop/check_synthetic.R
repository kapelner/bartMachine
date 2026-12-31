#!/usr/bin/env Rscript
# How often does rule 1 pass when the true drift is exactly the tolerance (it should be at most ALPHA = 0.05 / 7), and when it is zero (power)? Chooses the confidence limit; no BART. Run it under a compute slot.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "stop_rules.R"))
ROWS <- 50L; LIMITS <- c("jackknife", "F1", "F", "t_along", "t_top", "t_top_corrected"); REPS <- 6000L
# covariance of the rows' differences: independent rows, decaying directions, or nearly one common direction
eig <- list(independent = rep(1, ROWS), decaying = (1:ROWS)^-1, one_direction = c(1, rep(0.05 / (ROWS - 1), ROWS - 1)))
grid <- expand.grid(C = c(4L, 8L, 16L), cov = names(eig), along = c("top", "spread", "bottom"), errors = c("normal", "skewed"), noise = c(0.01, 0.03, 0.1, 0.5, 2), true = c(1, 0), stringsAsFactors = FALSE)
grid <- subset(grid, !(true == 0 & along != "top"))
one <- function(g) {   # tolerance 1; noise = the expected s^2 / C in units of the tolerance
  e <- eig[[g$cov]]; sd <- sqrt(e / sum(e) * ROWS * g$noise * g$C)
  mu <- switch(g$along, top = c(1, rep(0, ROWS - 1)), spread = rep(1, ROWS) / sqrt(ROWS), bottom = c(rep(0, ROWS - 1), 1)) * sqrt(ROWS * g$true)
  p <- t(replicate(REPS, { z <- matrix(rnorm(ROWS * g$C), ROWS)
    if (g$errors == "skewed") { z <- matrix(rexp(ROWS * g$C) - 1, ROWS) }
    drift_parts(mu + sd * z, 1) }))
  data.frame(g, t(vapply(LIMITS, function(l) mean(passes(p, g$C, 1, limit = l)), 0)), row.names = NULL)
}
cores <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4"))
res <- do.call(rbind, parallel::mclapply(seq_len(nrow(grid)), function(i) { set.seed(i); one(grid[i, ]) }, mc.cores = cores, mc.preschedule = FALSE))
write.csv(res, file.path(here, "results", "synthetic_limit.csv"), row.names = FALSE)
cat("nominal", ALPHA, "SE", sqrt(ALPHA / REPS), "\n\nrate of passing at a drift equal to the tolerance: worst case and mean\n")
s <- subset(res, true == 1); for (f in list(max, mean)) print(aggregate(cbind(jackknife, F1, F, t_along, t_top, t_top_corrected) ~ C + errors, s, function(v) round(f(v), 4)))
cat("\nby structure, worst over noise\n"); print(aggregate(cbind(jackknife, F1, F, t_along, t_top, t_top_corrected) ~ C + cov + along, subset(s, errors == "normal"), max))
cat("\npower: rate of passing without drift\n"); print(aggregate(cbind(jackknife, F1, F, t_along, t_top, t_top_corrected) ~ noise + C, subset(res, true == 0), mean), digits = 3)
# whole chains: AR(1) chains with a decaying drift, 7 looks; the share of runs that pass at any look at which the true drift is still above the tolerance
N <- 4000L; it <- seq_len(N)
chains <- function(C, rho, kappa, rows = 20L) {
  looks <- c(250, 500, 1000, 2000, 4000); w <- WINDOWS$doubled; shape <- exp(-it / kappa); load <- rnorm(rows)
  true <- vapply(looks, function(t) { a <- w(t); (mean(shape[it > a[2, 1] & it <= a[2, 2]]) - mean(shape[it > a[1, 1] & it <= a[1, 2]]))^2 }, 0) * mean(load^2)
  x <- lapply(seq_len(C), function(c) { e <- matrix(rnorm(N * rows), N); common <- rnorm(N); z <- 0.7 * common + 0.7 * e; z[1, ] <- z[1, ] / sqrt(1 - rho^2); apply(z * sqrt(1 - rho^2), 2, function(v) as.numeric(stats::filter(v, rho, "recursive"))) + outer(shape, load) })
  pass <- vapply(looks, function(t) { a <- w(t); d <- vapply(x, function(z) colMeans(z[it > a[2, 1] & it <= a[2, 2], ]) - colMeans(z[it > a[1, 1] & it <= a[1, 2], ]), numeric(rows))
    p <- rbind(drift_parts(d, 1)); vapply(LIMITS, function(l) passes(p, C, 0.05, limit = l), NA) }, logical(length(LIMITS)))
  c(false = apply(pass[, true >= 0.05, drop = FALSE], 1, any), ever = apply(pass, 1, any))
}
cg <- expand.grid(C = c(4L, 8L, 16L), rho = c(0.9, 0.98), kappa = c(300, 1000))
cr <- do.call(rbind, parallel::mclapply(seq_len(nrow(cg)), function(i) { set.seed(1000 + i); data.frame(cg[i, ], t(rowMeans(replicate(200, chains(cg$C[i], cg$rho[i], cg$kappa[i])))), row.names = NULL) }, mc.cores = cores, mc.preschedule = FALSE))
write.csv(cr, file.path(here, "results", "synthetic_chains.csv"), row.names = FALSE); cat("\nAR(1) chains, 5 of the 7 looks, 200 runs each: false = passed while the true drift was above the tolerance\n"); print(cr, digits = 3)
