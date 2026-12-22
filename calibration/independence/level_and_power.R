#!/usr/bin/env Rscript
# Do the tests of check_assumption_independence() reject independent noise at their level, and how often do they find dependence along an order, within
# groups and in space? Results and their reading: README.md in this folder.
# Usage: Rscript calibration/independence/level_and_power.R <library> [null data sets = 200] [data sets per design = 30] [cores = 4]
a <- commandArgs(TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths())))
options(bartMachine.verbose = FALSE)
null_reps <- if (length(a) > 1) as.integer(a[2]) else 200L
power_reps <- if (length(a) > 2) as.integer(a[3]) else 30L
set_bart_machine_num_cores(if (length(a) > 3) as.integer(a[4]) else 4L, verbose = FALSE)
# the noise of each design, given the structures: rows in a random time order, groups of 10, coordinates in the unit square
noise <- list(
  independent = function(n, time, group, coords) rnorm(n),
  ar1 = function(n, time, group, coords) as.numeric(arima.sim(list(ar = 0.5), n, sd = sqrt(1 - 0.5^2)))[time],  # AR(1) in time, variance 1
  grouped = function(n, time, group, coords) sqrt(0.2) * rnorm(max(group))[group] + sqrt(0.8) * rnorm(n),        # intraclass correlation 0.2
  spatial = function(n, time, group, coords) {                                                                 # exponential covariance, range 0.2
    S <- exp(-as.matrix(dist(coords)) / 0.2)
    as.numeric(sqrt(0.5) * t(chol(S)) %*% rnorm(n)) + sqrt(0.5) * rnorm(n)
  }
)
structure_of_design <- c(ar1 = "order", grouped = "groups", spatial = "coordinates")
rows <- list()
for (n in c(200, 500)) for (design in names(noise)) {
  reps <- if (design == "independent") null_reps else power_reps
  for (r in seq_len(reps)) {
    set.seed(1e5 * match(design, names(noise)) + 1000 * n + r)
    X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
    time <- sample(n); group <- sample(rep(seq_len(n / 10), each = 10)); coords <- cbind(lat = runif(n), lon = runif(n))
    y <- 5 * X$x1 + 3 * X$x2 + noise[[design]](n, time, group, coords)
    fit <- bartMachine(X, y, seed = r, num_chains = 1)
    given <- if (design == "independent") c("order", "groups", "coordinates") else structure_of_design[[design]]
    t <- check_assumption_independence(fit, order = if ("order" %in% given) time, groups = if ("groups" %in% given) group,
                           coordinates = if ("coordinates" %in% given) coords, num_permutations = 199, bart_permutations = 39, seed = r)
    rows[[length(rows) + 1]] <- data.frame(n = n, design = design, test = t$test, p_value = t$p_value)
  }
}
res <- do.call(rbind, rows)
rate <- aggregate(p_value ~ design + test + n, res, function(p) mean(p <= 0.05))
names(rate)[4] <- "rejects_at_5pct"
print(reshape(rate, idvar = c("design", "test"), timevar = "n", direction = "wide"), row.names = FALSE, digits = 3)
null <- subset(res, design == "independent")
too_often <- vapply(split(null$p_value, null$test), function(p) pbinom(sum(p <= 0.05) - 1, length(p), 0.05, lower.tail = FALSE) < 0.001, TRUE)
if (any(too_often)) stop("rejects independent noise too often: ", paste(names(too_often)[too_often], collapse = ", "))
cat("RESULT independence-calibration ok\n")
