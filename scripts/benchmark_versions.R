#!/usr/bin/env Rscript
# Times what users call with the bartMachine of several libraries, taking turns (A B C C B A ...), and reports the ratios to the first one with 95%
# intervals over the rounds. For "does this change cost time?". The libraries must be built with the same flags (see bart_machine_build_info()).
# It calls the functions by the arguments' names of before 2.1.0, which every version up to 3.x takes, and runs every case once before timing it
# (Java compiles while it runs).
# Usage: Rscript scripts/benchmark_versions.R name=library name=library ...   ROUNDS (default 8), CORES (default 1), CASES (regular expression): environment
args <- commandArgs(trailingOnly = TRUE)
libs <- setNames(sub("^[^=]*=", "", args), sub("=.*", "", args))
rounds <- as.integer(Sys.getenv("ROUNDS", "8"))
worker <- tempfile(fileext = ".R")
writeLines('
a <- commandArgs(TRUE); options(warn = -1, java.parameters = c("-Xmx4g", "--add-modules=jdk.incubator.vector"))
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths())))
set_bart_machine_num_cores(as.integer(a[3]), verbose = FALSE); pdf(NULL)
data <- function(n, p) { set.seed(1); X <- as.data.frame(matrix(runif(n * p), n)); list(X = X, y = 10 * sin(pi * X[[1]] * X[[2]]) + 10 * X[[3]] + rnorm(n)) }
small <- data(300, 10); large <- data(5000, 20); new <- data(5000, 10)$X
mixed <- small$X; mixed$f <- factor(sample(letters[1:5], 300, TRUE))
fit <- function(d, ...) bartMachine(d$X, d$y, seed = 1, num_chains = 1, verbose = FALSE, ...)
m <- fit(small); mm <- bartMachine(mixed, small$y, seed = 1, num_chains = 1, verbose = FALSE)
newf <- new; newf$f <- factor(sample(letters[1:5], 5000, TRUE)); folds <- rep(1:5, 60)
clear <- get0("clear_prediction_cache", asNamespace("bartMachine"), ifnotfound = function() NULL)
cases <- list(
  fit_n300 = function() for (i in 1:3) fit(small), fit_n5000 = function() fit(large, num_iterations_after_burn_in = 250),
  fit_class = function() for (i in 1:3) bartMachine(small$X, factor(small$y > 8), seed = 1, num_chains = 1, verbose = FALSE),
  predict = function() for (i in 1:5) { clear(); predict(m, new) }, predict_factor = function() for (i in 1:5) { clear(); predict(mm, newf) },
  predict_one_row = function() for (i in 1:200) predict(m, new[i, ]),
  intervals = function() { clear(); calc_credible_intervals(m, new); calc_prediction_intervals(m, new) },
  cv_grid = function() bartMachineCV(small$X, small$y, folds_vec = folds, num_tree_cvs = c(20, 50), k_cvs = c(2, 3), seed = 1, num_chains = 1, verbose = FALSE),
  importance = function() investigate_var_importance(m, num_replicates_for_avg = 8, plot = FALSE, verbose = FALSE),
  permutation = function() cov_importance_test(m, covariates = "V1", num_permutation_samples = 12, plot = FALSE, verbose = FALSE))
cases <- cases[grepl(a[4], names(cases))]
saveRDS(vapply(cases, function(f) { f(); gc(FALSE); system.time(f())[["elapsed"]] }, 0), a[2])', worker)
times <- NULL
for (round in seq_len(rounds)) for (name in if (round %% 2) names(libs) else rev(names(libs))) {
  out <- tempfile()
  cores <- as.integer(Sys.getenv("CORES", "1"))
  # pinned to that many processors, as bartMachine 1.4.5 used more than asked for in cross-validation and permutation tests
  pinned <- nzchar(Sys.which("taskset"))
  stopifnot(system2(if (pinned) "taskset" else "Rscript", c(if (pinned) c("-c", paste0("0-", cores - 1), "Rscript"), worker, shQuote(libs[[name]]), out, Sys.getenv("CORES", "1"), shQuote(Sys.getenv("CASES", "")))) == 0)
  s <- readRDS(out)
  times <- rbind(times, data.frame(round = round, build = name, case = names(s), seconds = s))
}
for (case in unique(times$case)) {
  s <- times[times$case == case, ]
  base <- s$seconds[s$build == names(libs)[1]][order(s$round[s$build == names(libs)[1]])]
  cat(sprintf("%-16s %s %.2f s", case, names(libs)[1], median(base)))
  for (name in names(libs)[-1]) {
    t <- s[s$build == name, ]; ratio <- log(t$seconds[order(t$round)] / base)
    half <- if (rounds > 1) qt(0.975, rounds - 1) * sd(ratio) / sqrt(rounds) else NA
    cat(sprintf("   %s %.2fx [%.2f, %.2f]", name, exp(mean(ratio)), exp(mean(ratio) - half), exp(mean(ratio) + half)))
  }
  cat("\n")
}
