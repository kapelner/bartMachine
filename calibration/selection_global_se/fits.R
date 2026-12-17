#!/usr/bin/env Rscript
# The selection rules on real fits: how often they choose a useless predictor, and how many useful ones they find. Two versions of the package can be compared, as
# the models are the same: the rules are applied to the same proportions.
# Usage: Rscript calibration/selection_global_se/fits.R <library> <library of version 2.1.0> [data sets per cell = 100] [cores = 6]
# Data: Friedman's function of 5 predictors, as in Bleich et al. (2014, section 5), sigma^2 = 1 and 5 noise levels left out here, n = 250, with p = 20 or 100 predictors;
# a linear model with 5 useful predictors; pure noise; and noise with a factor of 20 levels, whose dummies are rarely used.
a <- commandArgs(TRUE); reps <- if (length(a) > 2) as.integer(a[3]) else 100L; cores <- if (length(a) > 3) as.integer(a[4]) else 6L
if (Sys.getenv("SELECT_WITH") != "") { # child: applies the rules of one version to saved proportions
  ns <- loadNamespace("bartMachine", lib.loc = c(Sys.getenv("SELECT_WITH"), .libPaths()))
  props <- readRDS(a[1]); saveRDS(lapply(props, function(p) ns$bart_select_variables_cpp(p, 0.05)[c("local", "global_max", "global_se")]), a[2]); quit()
}
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(a[1], .libPaths()))); set_bart_machine_num_cores(cores, verbose = FALSE)
make <- function(kind, p, s) { set.seed(s); n <- 250; x <- matrix(runif(n * p), n)
  y <- switch(kind, friedman = 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5], linear = x[, 1:5] %*% rep(2, 5), 0) + rnorm(n, 0, if (kind == "friedman") 3 else 1)
  if (kind == "factor") x <- cbind(x[, 1:5], outer(sample(20, n, TRUE, prob = (1:20)^-1), 1:20, "==") + 0)
  list(x = x, y = as.numeric(y), useful = if (kind %in% c("friedman", "linear")) 1:5 else integer()) }
cells <- list(c("noise", 20), c("noise", 100), c("factor", 5), c("friedman", 20), c("friedman", 100), c("linear", 20), c("linear", 100))
cat(sprintf("%-14s %-8s %24s %24s %24s\n", "", "version", "Local", "Global Max", "Global SE"))
for (cell in cells) {
  p <- as.integer(cell[2])
  props <- lapply(seq_len(reps), function(s) { d <- make(cell[1], p, s); m <- bartMachine(data.frame(d$x), d$y, num_trees = 20, num_burn_in = 10, num_samples = 10, seed = s, verbose = FALSE)
    m$engine_settings$num_burn_in <- 250L; m$engine_settings$num_samples <- 1000L
    bartMachine:::bart_permuted_inclusion_cpp(bartMachine:::training_predictors(m), bartMachine:::engine_response(m), bartMachine:::permutation_settings(m, 20),
      bartMachine:::prior_variance_settings(m), 10L, 100L, cores, FALSE) })
  f <- tempfile(); saveRDS(props, f); useful <- make(cell[1], p, 1)$useful
  for (v in 2:1) { out <- tempfile(); Sys.setenv(SELECT_WITH = a[v]); system2("Rscript", c("calibration/selection_global_se/fits.R", f, out)); Sys.unsetenv("SELECT_WITH"); chosen <- readRDS(out)
    text <- vapply(c("local", "global_max", "global_se"), function(rule) { v <- lapply(chosen, function(x) x[[rule]] + 1L)
      wrong <- if (rule == "local") 100 * mean(lengths(lapply(v, setdiff, useful))) / (ncol(props[[1]]) - length(useful)) else 100 * mean(lengths(lapply(v, setdiff, useful)) > 0)
      sprintf("%s%4.1f%% wrong", if (length(useful)) sprintf("%3.0f%% found, ", 100 * mean(vapply(v, function(x) mean(useful %in% x), 0))) else "", wrong) }, "")
    cat(sprintf("%-10s %3d %-8s %24s %24s %24s\n", cell[1], p, if (v == 2) "2.1.0" else "2.2.0", text[1], text[2], text[3])) }
}
