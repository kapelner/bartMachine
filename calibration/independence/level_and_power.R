#!/usr/bin/env Rscript
# Do the tests of check_assumption_independence() reject independent noise at their level, and how often do they find dependence along an order, within
# groups and in space? Results and their reading: README.md in this folder.
# Usage: Rscript calibration/independence/level_and_power.R <library> [null data sets = 200] [data sets per design = 30] [cores = 4]
#          [data sets per weaker design = 0]
# The weaker designs (*_weak) rank the tests: all tests of a structure see the same data sets, and are compared in pairs. If RUN_DIR is set
# (scripts/dev/run_copy.sh), every p-value is written to RUN_DIR/p_values.csv.
a <- commandArgs(TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths())))
options(bartMachine.verbose = FALSE)
null_reps <- if (length(a) > 1) as.integer(a[2]) else 200L
power_reps <- if (length(a) > 2) as.integer(a[3]) else 30L
weak_reps <- if (length(a) > 4) as.integer(a[5]) else 0L
set_bart_machine_num_cores(if (length(a) > 3) as.integer(a[4]) else 4L, verbose = FALSE)
# the noise of each design, given the structures: rows in a random time order, groups of 10, coordinates in the unit square
spatial_noise <- function(share) function(n, time, group, coords) {        # a Gaussian process with exponential covariance, range 0.2, for this
  S <- exp(-as.matrix(dist(coords)) / 0.2)                                 # share of the variance
  as.numeric(sqrt(share) * t(chol(S)) %*% rnorm(n)) + sqrt(1 - share) * rnorm(n)
}
noise <- list(
  independent = function(n, time, group, coords) rnorm(n),
  ar1 = function(n, time, group, coords) as.numeric(arima.sim(list(ar = 0.5), n, sd = sqrt(1 - 0.5^2)))[time],  # AR(1) in time, variance 1
  grouped = function(n, time, group, coords) sqrt(0.2) * rnorm(max(group))[group] + sqrt(0.8) * rnorm(n),        # intraclass correlation 0.2
  spatial = spatial_noise(0.5),
  # the weaker designs: AR(1) with coefficient 0.2 (2.5 times smaller); intraclass correlation 0.05 (4 times smaller); the spatial share of the
  # variance smaller by the same two factors, 0.2 and 0.125. All were chosen before seeing any result.
  ar1_weak = function(n, time, group, coords) as.numeric(arima.sim(list(ar = 0.2), n, sd = sqrt(1 - 0.2^2)))[time],
  grouped_weak = function(n, time, group, coords) sqrt(0.05) * rnorm(max(group))[group] + sqrt(0.95) * rnorm(n),
  spatial_weak_0.2 = spatial_noise(0.2),
  spatial_weak_0.125 = spatial_noise(0.125)
)
structure_of_design <- c(ar1 = "order", grouped = "groups", spatial = "coordinates", ar1_weak = "order", grouped_weak = "groups",
                         spatial_weak_0.2 = "coordinates", spatial_weak_0.125 = "coordinates")
rows <- list()
# without its plot, in versions that draw one by default
independence_tests <- function(...) do.call(check_assumption_independence,
  c(list(...), if ("plot" %in% names(formals(check_assumption_independence))) list(plot = FALSE)))
for (n in c(200, 500)) for (design in names(noise)) {
  weak <- grepl("_weak", design)
  reps <- if (design == "independent") null_reps else if (weak) weak_reps else power_reps
  for (r in seq_len(reps)) {
    set.seed(1e5 * match(design, names(noise)) + 1000 * n + r + if (weak) 1e7 * match(design, names(noise)) else 0)
    X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
    time <- sample(n); group <- sample(rep(seq_len(n / 10), each = 10)); coords <- cbind(lat = runif(n), lon = runif(n))
    y <- 5 * X$x1 + 3 * X$x2 + noise[[design]](n, time, group, coords)
    fit <- bartMachine(X, y, seed = r, num_chains = 1)
    given <- if (design == "independent") c("order", "groups", "coordinates") else structure_of_design[[design]]
    t <- independence_tests(fit, order = if ("order" %in% given) time, groups = if ("groups" %in% given) group,
                           coordinates = if ("coordinates" %in% given) coords, num_permutations = 199, bart_permutations = 39, seed = r)
    rows[[length(rows) + 1]] <- data.frame(n = n, design = design, data_set = r, test = t$test, p_value = t$p_value)
  }
}
res <- do.call(rbind, rows)
if (nzchar(Sys.getenv("RUN_DIR"))) write.csv(res, file.path(Sys.getenv("RUN_DIR"), "p_values.csv"), row.names = FALSE)
rate <- aggregate(p_value ~ design + test + n, res, function(p) mean(p <= 0.05))
names(rate)[4] <- "rejects_at_5pct"
print(reshape(rate, idvar = c("design", "test"), timevar = "n", direction = "wide"), row.names = FALSE, digits = 3)
# the weaker designs: each pair of tests on the same data sets, the difference in power with its standard error, and McNemar's exact test
weak_res <- res[grepl("_weak", res$design), ]
for (cell in split(weak_res, list(weak_res$design, weak_res$n), drop = TRUE)) {
  rejects <- tapply(cell$p_value <= 0.05, list(cell$data_set, cell$test), any)
  for (pair in combn(colnames(rejects), 2, simplify = FALSE)) {
    d <- rejects[, pair[1]] - rejects[, pair[2]]
    cat(sprintf("%s, n = %d, %s - %s: %.1f points (standard error %.1f), %d data sets found only by the first, %d only by the second, p = %.3g\n",
                cell$design[1], as.integer(cell$n[1]), pair[1], pair[2], 100 * mean(d), 100 * sd(d) / sqrt(length(d)), sum(d > 0), sum(d < 0),
                if (any(d != 0)) binom.test(sum(d > 0), sum(d != 0))$p.value else 1))
  }
}
null <- subset(res, design == "independent")
too_often <- vapply(split(null$p_value, null$test), function(p) pbinom(sum(p <= 0.05) - 1, length(p), 0.05, lower.tail = FALSE) < 0.001, TRUE)
if (any(too_often)) stop("rejects independent noise too often: ", paste(names(too_often)[too_often], collapse = ", "))
cat("RESULT independence-calibration ok\n")
