#!/usr/bin/env Rscript
# Nonparametric errors (nonparametric_errors = TRUE) against bartMachine's default and heteroskedastic models: RMSE, coverage and width of prediction intervals
# and seconds per fit. Simulations: y = 10 sin(pi x1 x2) + 5 x3 + e with 5 uniform predictors, whose errors have the mean 0 and the variance 1: normal,
# skewed (exponential - 1; lognormal with the shape 1), heavy tails (t with 3 degrees of freedom), bimodal, and normal with a standard deviation that grows with
# x4 (where the assumption of one error distribution is wrong). r_forestfires: the 10 folds and the seeds of bench-forestfires-hetero in calibration/study_sampler.R.
# Usage: Rscript study.R <library with bartMachine> <output directory> [replicates = 20] (run it with scripts/dev/compute_slot.sh; R_LIBS as needed)
args <- commandArgs(trailingOnly = TRUE)
library(bartMachine, lib.loc = c(args[1], .libPaths()))
out_dir <- args[2]; REPS <- if (length(args) > 2) as.integer(args[3]) else 20L
CORES <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")); set_bart_machine_num_cores(CORES)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))))
root <- Sys.getenv("BARTMACHINE_ROOT", file.path(here, "..", ".."))
LEVELS <- c(0.5, 0.9, 0.95)

fit <- function(X, y, seed, ...) bartMachine(X, y, num_trees = 200, num_burn_in = 250, num_samples = 1000, num_chains = 4, seed = seed, verbose = FALSE, ...)
MODELS <- list(default = list(), heteroskedastic = list(heteroskedastic = TRUE), nonparametric = list(nonparametric_errors = TRUE),
  "nonparametric, nu 3 q 0.9" = list(nonparametric_errors = TRUE, error_prior = list(nu = 3, q = 0.9)))
rows <- list()
measure <- function(setting, n, rep, X, y, X_test, y_test, f_test, seed) {
  for (name in names(MODELS)) {
    seconds <- system.time(m <- do.call(fit, c(list(X, y, seed), MODELS[[name]])))[["elapsed"]]
    predict_seconds <- system.time(pi95 <- calc_prediction_intervals(m, X_test))[["elapsed"]]
    out <- c(rmse = sqrt(mean((predict(m, X_test) - f_test)^2)), seconds = seconds, interval_seconds = predict_seconds)
    for (level in LEVELS) {
      p <- if (level == 0.95) pi95 else calc_prediction_intervals(m, X_test, conf_level = level)
      out[paste0(c("coverage_", "width_", "below_", "above_"), level * 100)] <-
        c(mean(p[, 1] <= y_test & y_test <= p[, 2]), mean(p[, 2] - p[, 1]), mean(y_test < p[, 1]), mean(y_test > p[, 2]))
    }
    out["interval_score_95"] <- mean(pi95[, 2] - pi95[, 1] + 40 * pmax(0, pi95[, 1] - y_test) + 40 * pmax(0, y_test - pi95[, 2]))
    if (setting != "r_forestfires") {
      ci <- calc_credible_intervals(m, X_test)
      out["ci_coverage_95"] <- mean(ci[, 1] <= f_test & f_test <= ci[, 2])
    }
    if (grepl("^nonparametric", name)) out["clusters"] <- mean(get_error_density(m, grid = 0)$num_clusters)
    rows[[length(rows) + 1]] <<- data.frame(setting = setting, n = n, rep = rep, model = name, metric = names(out), value = unname(out))
  }
  write.csv(do.call(rbind, rows), file.path(out_dir, "results.csv"), row.names = FALSE)
}

ERRORS <- list(normal = function(X) rnorm(nrow(X)), exponential = function(X) rexp(nrow(X)) - 1,
  lognormal = function(X) (exp(rnorm(nrow(X))) - exp(0.5)) / sqrt((exp(1) - 1) * exp(1)), t3 = function(X) rt(nrow(X), 3) / sqrt(3),
  bimodal = function(X) sample(c(-1, 1), nrow(X), TRUE) * 0.95 + rnorm(nrow(X), 0, sqrt(1 - 0.95^2)),
  "sd grows with x4" = function(X) rnorm(nrow(X), 0, (0.25 + 2 * X[, 4]^2)))
f <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 5 * X[, 3]
for (n in c(250L, 1000L)) for (e in names(ERRORS)) for (r in seq_len(REPS)) {
  set.seed(2412000L + 1000L * match(e, names(ERRORS)) + r + n)
  X <- as.data.frame(matrix(runif((n + 1000) * 5), ncol = 5)); mean <- f(X); y <- mean + ERRORS[[e]](X); tr <- seq_len(n)
  measure(e, n, r, X[tr, ], y[tr], X[-tr, ], y[-tr], mean[-tr], 2412000L + r)
}

d <- read.csv(file.path(root, "datasets", "r_forestfires.csv"))
y <- d[[ncol(d)]]; X <- d[, -ncol(d), drop = FALSE]
set.seed(2360000L)
fold <- sample(rep_len(1:10, nrow(X)))
for (k in 1:10) {
  tr <- fold != k
  measure("r_forestfires", sum(tr), k, X[tr, ], y[tr], X[!tr, ], y[!tr], y[!tr], 2360000L + k)
}

all <- do.call(rbind, rows)
se <- function(v) sd(v) / sqrt(length(v))
s <- aggregate(value ~ setting + n0 + model + metric, transform(all, n0 = ifelse(setting == "r_forestfires", 0, n)), function(v) c(mean = mean(v), se = se(v)))
s <- cbind(s[1:4], as.data.frame(s$value))
write.csv(s[order(s$setting, s$n0, s$model, s$metric), ], file.path(out_dir, "summary.csv"), row.names = FALSE)

# the cost of a fit against the number of records, one chain on one core
set_bart_machine_num_cores(1)
cost <- do.call(rbind, lapply(c(500L, 2000L, 8000L, 32000L), function(n) {
  set.seed(n); X <- as.data.frame(matrix(runif(n * 5), ncol = 5)); y <- f(X) + rexp(n) - 1
  one <- function(...) { s <- system.time(m <- bartMachine(X, y, num_trees = 50, num_burn_in = 250, num_samples = 250, num_chains = 1, seed = 1, verbose = FALSE,
    run_in_sample = FALSE, ...))[["elapsed"]]; list(m = m, s = s) }
  a <- one(); h <- one(heteroskedastic = TRUE); b <- one(nonparametric_errors = TRUE)
  data.frame(n = n, seconds_default = a$s, seconds_heteroskedastic = h$s, seconds_nonparametric = b$s, clusters = mean(get_error_density(b$m, grid = 0)$num_clusters))
}))
write.csv(cost, file.path(out_dir, "cost.csv"), row.names = FALSE)
print(cost)
