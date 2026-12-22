#!/usr/bin/env Rscript
# CRAN policy: a package must not change the user's global state. Runs the main functions and checks that .Random.seed,
# options(), par(), the working directory, its files and the global environment are as before. Functions documented to use
# R's generator (the folds of k_fold_cv) are left out of the .Random.seed check.
# Usage: Rscript scripts/check_global_state_for_cran.R [library]
args <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = if (length(args)) c(normalizePath(args[1]), .libPaths())))
# ggplot2 loads these for its smoother and its messages, and loading them sets options of their own
for (package in c("mgcv", "callr", "cli")) suppressWarnings(requireNamespace(package, quietly = TRUE))
dir <- tempfile("state")
dir.create(dir)
setwd(dir)
grDevices::pdf(NULL)
set.seed(1)
X <- data.frame(a = runif(60), b = runif(60), c = factor(sample(letters[1:3], 60, TRUE)))
y <- X$a + (X$c == "a") + rnorm(60, sd = 0.1)
fit <- function(y, ...) bartMachine(X, y, num_trees = 5, num_burn_in = 10, num_samples = 20, verbose = FALSE, ...)
m <- fit(y)
file <- tempfile()
failed <- FALSE
state <- function() list(seed = .Random.seed, options = options(), wd = getwd(), files = list.files(dir, all.files = TRUE),
                         globals = ls(globalenv(), all.names = TRUE), par = graphics::par(no.readonly = TRUE))
check <- function(name, expr, uses_r_generator = FALSE) {
  before <- state()
  invisible(utils::capture.output(force(expr)))
  after <- state()
  for (part in setdiff(names(before), if (uses_r_generator) "seed")) {
    if (!identical(before[[part]], after[[part]])) {
      failed <<- TRUE
      cat(name, "changes", part, "\n")
    }
  }
}
check("bartMachine", fit(y))
check("bartMachine (classification)", fit(factor(y > 1)))
check("predict", predict(m, X))
check("calc_prediction_intervals", calc_prediction_intervals(m, X))
check("calc_credible_intervals", calc_credible_intervals(m, X))
check("summary", summary(m))
check("plot_convergence_diagnostics", plot_convergence_diagnostics(m))
check("bart_machine_convergence_diagnostics", bart_machine_convergence_diagnostics(m))
check("pd_plot", pd_plot(m, "a"))
check("check_assumption_error_normality", check_assumption_error_normality(m))
check("check_assumption_homoskedasticity", check_assumption_homoskedasticity(m, num_permutations = 3, seed = 1))
check("check_bart_error_assumptions", suppressWarnings(check_bart_error_assumptions(m)))   #renamed in 2.3.0
check("investigate_var_importance", investigate_var_importance(m, num_replicates = 2))
check("var_selection_by_permute", var_selection_by_permute(m, num_permutations = 3, alpha = 0.25))
check("cov_importance_test", cov_importance_test(m, "a", num_permutations = 3))
check("export and import", bart_machine_import({bart_machine_export(m, file); file}))
check("k_fold_cv", k_fold_cv(X, y, k_folds = 2, num_trees = 5), uses_r_generator = TRUE)
check("bartMachineCV", bartMachineCV(X, y, k_folds = 2, num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9))), uses_r_generator = TRUE)
cat("check_global_state_for_cran:", if (failed) "FAILED" else "ok", "\n")
quit(status = as.integer(failed))
