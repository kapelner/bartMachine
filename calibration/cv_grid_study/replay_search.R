#!/usr/bin/env Rscript
# Replays bartMachineCV's searches on the results of run.R. Usage, after scripts/dev/run test-cpp (it links the engine built there):
#   Rscript calibration/cv_grid_study/replay_search.R <out directory of run.R> [repeats]
# The random and the Bayesian search choose among the recorded points, so they need no fits. The loss is the held-out error of the point they pick in
# excess of the best recorded point, as in analyze.R, averaged over repeats, replicates and then problems.
a <- commandArgs(TRUE); repeats <- if (length(a) > 1) as.integer(a[2]) else 20
root <- normalizePath("."); lib <- file.path(root, "build", "cpp", "libcore.a"); stopifnot(file.exists(lib))
Sys.setenv(PKG_CXXFLAGS = paste0("-I", root, "/bartMachine/src -I", system.file("include", package = "RcppEigen"), " -I", system.file("include", package = "dqrng"),
  " -I", system.file("include", package = "BH"), " -fopenmp"), PKG_LIBS = paste(lib, "-fopenmp"))
Rcpp::sourceCpp("calibration/cv_grid_study/replay_search.cpp")
res <- lapply(list.files(a[1], "\\.rds$", full.names = TRUE), readRDS)
unit <- function(x, log = FALSE) { if (log) x <- log(x); if (diff(range(x)) == 0) x * 0 else (x - min(x)) / diff(range(x)) }
loss <- function(d, i) log(d$error[i] / d$best[1])
for (type in c("regression", "classification")) for (space in c("ranges of the default grid", "all recorded points")) {
  runs <- lapply(Filter(function(d) d$type[1] == type, res), function(d) {
    d$best <- min(d$error)
    regression <- type == "regression"
    if (space != "all recorded points") d <- d[d$part == "main" & (if (regression) d$k >= 2 else d$k >= 0.5 & d$k <= 2), ]
    x <- cbind(unit(d$k, TRUE), unit(d$num_trees, TRUE), if (regression) cbind(unit(d$nu, TRUE), unit(1 - d$q, TRUE)), if (length(unique(d$alpha)) > 1) cbind(unit(d$alpha), unit(d$beta)))
    list(d = d, x = x)
  })
  problem <- vapply(runs, function(r) r$d$problem[1], "")
  by_problem <- function(v) mean(tapply(v, problem, mean))
  N <- nrow(runs[[1]]$d)
  cat(sprintf("\n== %s, %s (%d points), %d runs\n", type, space, N, length(runs)))
  grid <- vapply(runs, function(r) { d <- r$d; keep <- which(d$part == "main" & if (type == "regression") d$k %in% c(2, 3, 5) & paste(d$nu, d$q) %in% c("3 0.9", "3 0.99", "10 0.75") else d$k %in% c(0.5, 1, 2))
    c(loss(d, keep[which.min(d$cv_error[keep])]), length(keep)) }, c(0, 0))
  cat(sprintf("default grid, %d points: %.2f%%;  all %d: %.2f%%, all smoothed: %.2f%%\n", grid[2, 1], 100 * by_problem(grid[1, ]), N,
    100 * by_problem(vapply(runs, function(r) loss(r$d, which.min(r$d$cv_error)), 0)),
    100 * by_problem(vapply(runs, function(r) loss(r$d, which.min(smoothed(r$x, log(r$d$cv_error)))), 0))))
  for (budget in c(6, 9, 12, 18, 24, 36)) {
    if (budget >= N) next
    out <- parallel::mclapply(seq_along(runs), function(i) { r <- runs[[i]]; y <- log(r$d$cv_error)
      rowMeans(vapply(seq_len(repeats), function(s) {
        set.seed(1000 * s + i); random <- sample(N, budget); tried <- random[seq_len(max(min(budget, ncol(r$x) + 1), round(budget / 3)))]
        while (length(tried) < budget) { rest <- setdiff(seq_len(N), tried)
          tried <- c(tried, rest[1 + next_points(r$x[tried, , drop = FALSE], y[tried], r$x[rest, , drop = FALSE], min(3, budget - length(tried)))]) }
        pick <- function(t) c(t[which.min(y[t])], t[which.min(smoothed(r$x[t, , drop = FALSE], y[t]))])
        p <- c(pick(random), pick(tried))
        c(loss(r$d, p), r$d$cv_error[p[c(1, 3)]] / min(r$d$cv_error) - 1)
      }, numeric(6))) }, mc.cores = 6)
    m <- apply(do.call(cbind, out), 1, by_problem)
    cat(sprintf("  budget %2d   random %.2f%% (smoothed choice %.2f%%)   Bayesian %.2f%% (smoothed choice %.2f%%)   CV error above the smallest: %.2f%% / %.2f%%\n",
      budget, 100 * m[1], 100 * m[2], 100 * m[3], 100 * m[4], 100 * m[5], 100 * m[6]))
  }
}
