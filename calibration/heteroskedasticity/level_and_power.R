#!/usr/bin/env Rscript
# Do the tests of check_assumption_homoskedasticity() reject constant variance at their level, and how often do they find each kind of non-constant
# variance? Results and their reading: README.md in this folder.
# Usage: Rscript calibration/heteroskedasticity/level_and_power.R <library> [null data sets = 200] [data sets per design = 30] [cores = 4]
a <- commandArgs(TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths())))
options(bartMachine.verbose = FALSE)
null_reps <- if (length(a) > 1) as.integer(a[2]) else 200L
power_reps <- if (length(a) > 2) as.integer(a[3]) else 30L
set_bart_machine_num_cores(if (length(a) > 3) as.integer(a[4]) else 4L, verbose = FALSE)
B <- 39  # permutations of the BART test: p-values 1/40, 2/40, ...; it rejects at 5% for p <= 2/40
sds <- list(
  constant = function(X) rep(1, nrow(X)),
  linear = function(X) 0.5 + X$x1,                    # mild, monotone in x1
  fan = function(X) 0.05 + 2.5 * X$x1^2,              # strong, the vignette's
  u_shape = function(X) 0.2 + 2 * abs(X$x1 - 0.5),    # U-shaped in x1, which is also in the mean
  u_shape_x3 = function(X) 0.2 + 2 * abs(X$x3 - 0.5)  # U-shaped in x3, which is not in the mean
)
rows <- list()
for (n in c(200, 500)) for (design in names(sds)) {
  reps <- if (design == "constant") null_reps else power_reps
  for (r in seq_len(reps)) {
    set.seed(1e5 * match(design, names(sds)) + 1000 * n + r)
    X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
    y <- 5 * X$x1 + 3 * X$x2 + rnorm(n, 0, sds[[design]](X))
    fit <- bartMachine(X, y, seed = r, num_chains = 1)
    for (residuals in if (design == "constant") c("in_sample", "out_of_fold") else "in_sample") {
      t <- check_assumption_homoskedasticity(fit, residuals = residuals, num_permutations = B, seed = r)
      rows[[length(rows) + 1]] <- data.frame(n = n, design = design, residuals = residuals, test = t$test, p_value = t$p_value)
    }
  }
}
res <- do.call(rbind, rows)
rate <- aggregate(p_value ~ design + residuals + test + n, res, function(p) mean(p <= 0.05))
names(rate)[5] <- "rejects_at_5pct"
print(rate[order(rate$design, rate$residuals, rate$test, rate$n), ], row.names = FALSE, digits = 3)
# the default (in-sample residuals) must not reject constant variance clearly too often
null <- subset(res, design == "constant" & residuals == "in_sample")
too_often <- vapply(split(null$p_value, null$test), function(p) pbinom(sum(p <= 0.05) - 1, length(p), 0.05, lower.tail = FALSE) < 0.001, TRUE)
if (any(too_often)) stop("rejects constant variance too often: ", paste(names(too_often)[too_often], collapse = ", "))
cat("RESULT heteroskedasticity-calibration ok\n")
