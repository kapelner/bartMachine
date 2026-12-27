#!/usr/bin/env Rscript
# Do the tests of check_assumption_error_normality() reject normal noise at their level, and how often do they find noise that is not normal?
# Results and their reading: README.md in this folder.
# Usage: Rscript calibration/normality/level_and_power.R <library> [null data sets = 200] [data sets per design = 30] [cores = 4]
# The tests see the in-sample residuals of BART, which are shrunk and dependent, not the noise. So the same Shapiro-Wilk test is also applied to the
# noise itself (test "shapiro_wilk_on_noise"), to tell what the residuals change from what the test would do anyway. If RUN_DIR is set
# (scripts/dev/run_copy.sh), every p-value is written to RUN_DIR/p_values.csv.
a <- commandArgs(TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths())))
options(bartMachine.verbose = FALSE)
null_reps <- if (length(a) > 1) as.integer(a[2]) else 200L
power_reps <- if (length(a) > 2) as.integer(a[3]) else 30L
set_bart_machine_num_cores(if (length(a) > 3) as.integer(a[4]) else 4L, verbose = FALSE)
# every noise has mean 0 and variance 1
noise <- list(
  normal = function(n) rnorm(n),
  t5 = function(n) rt(n, 5) / sqrt(5 / 3),                                              # heavy tails, mild
  t3 = function(n) rt(n, 3) / sqrt(3),                                                  # heavy tails, strong
  skewed = function(n) (rchisq(n, 4) - 4) / sqrt(8),                                    # skewness 1.4
  outliers = function(n) rnorm(n, 0, ifelse(runif(n) < 0.05, 4, 1)) / sqrt(0.95 + 0.05 * 16),  # 5% of the rows with 4 times the sd
  uniform = function(n) runif(n, -sqrt(3), sqrt(3))                                     # light tails
)
rows <- list()
for (n in c(200, 500)) for (design in names(noise)) {
  for (r in seq_len(if (design == "normal") null_reps else power_reps)) {
    set.seed(1e5 * match(design, names(noise)) + 1000 * n + r)
    X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
    e <- noise[[design]](n)
    fit <- bartMachine(X, 5 * X$x1 + 3 * X$x2 + e, seed = r, num_chains = 1)
    t <- check_assumption_error_normality(fit, plot = FALSE)
    rows[[length(rows) + 1]] <- data.frame(n = n, design = design, data_set = r, test = c(t$test, "shapiro_wilk_on_noise"),
      p_value = c(t$p_value, shapiro.test(e)$p.value))
  }
}
res <- do.call(rbind, rows)
if (nzchar(Sys.getenv("RUN_DIR"))) write.csv(res, file.path(Sys.getenv("RUN_DIR"), "p_values.csv"), row.names = FALSE)
rate <- aggregate(p_value ~ design + test + n, res, function(p) mean(p <= 0.05))
names(rate)[4] <- "rejects_at_5pct"
print(reshape(rate, idvar = c("design", "test"), timevar = "n", direction = "wide"), row.names = FALSE, digits = 3)
# the tests of the residuals must not reject normal noise clearly too often
null <- subset(res, design == "normal" & test != "shapiro_wilk_on_noise")
too_often <- vapply(split(null$p_value, null$test), function(p) pbinom(sum(p <= 0.05) - 1, length(p), 0.05, lower.tail = FALSE) < 0.001, TRUE)
if (any(too_often)) stop("rejects normal noise too often: ", paste(names(too_often)[too_often], collapse = ", "))
cat("RESULT normality-calibration ok\n")
