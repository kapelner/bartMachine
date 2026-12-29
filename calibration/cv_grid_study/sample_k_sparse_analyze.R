#!/usr/bin/env Rscript
# Replays bartMachineCV on the records of sample_k_sparse.R with the default grid of today and with candidates that add to it. Each picks
# the point with the smallest out-of-fold error (cv_error) of its grid and is judged by the held-out error (error) of that point's final model.
# Loss: that error in excess of the best held-out error of all points of the problem's replicate, which cannot be known in practice.
# Standard errors are over problems (the replicates of a problem are averaged first).
#
# The rule for a change of the default, fixed before the study was run (2026-12-29). A candidate may replace the default grid if
#   1. its loss is smaller by more than two standard errors of the paired difference, and by at least half a point;
#   2. no problem's mean held-out error rises by more than 3% (geometric mean over its replicates);
#   3. the coverage of f of its picks, on the simulations, falls by at most 1 point on average and 2 points on the worst problem.
# Of several, the one with the fewest settings within one standard error of the smallest loss. The maintainer decides.
#
# Usage: Rscript calibration/cv_grid_study/sample_k_sparse_analyze.R <directory with the .rds files, searched with its subfolders>
args <- commandArgs(trailingOnly = TRUE)
files <- list.files(args[1], "\\.rds$", full.names = TRUE, recursive = TRUE)
stopifnot(length(files) > 0)
r <- do.call(rbind, lapply(files, readRDS))
cat(sprintf("%d problems, %d replicates or splits, %d points fitted\n\n", length(unique(r$problem)), nrow(unique(r[c("problem", "rep")])), nrow(r)))

fixed <- function(...) function(g) !g$sample_k & g$k %in% c(...)
both <- function(f) function(g) f(g)              # with the sparse prior and without
sparse <- function(f) function(g) g$sparse & f(g)  # as the default of bartMachine
or <- function(f, h) function(g) f(g) | h(g)
drawn <- function(g) g$sample_k
candidates <- list(
  regression = list(
    "no cross-validation (k 2, 200 trees)" = sparse(function(g) !g$sample_k & g$k == 2 & g$num_trees == 200 & g$nu == 3 & g$q == 0.9),
    "today: k 2, 3, 5" = sparse(fixed(2, 3, 5)),
    "k drawn only" = sparse(drawn),
    "+ k drawn" = sparse(or(fixed(2, 3, 5), drawn)),
    "+ k 7" = sparse(fixed(2, 3, 5, 7)),
    "+ k 7, k drawn" = sparse(or(fixed(2, 3, 5, 7), drawn)),
    "+ not sparse" = both(fixed(2, 3, 5)),
    "k drawn only, + not sparse" = both(drawn),
    "+ k drawn, not sparse" = both(or(fixed(2, 3, 5), drawn)),
    "all" = both(or(fixed(2, 3, 5, 7), drawn))),
  classification = list(
    "no cross-validation (k drawn, 200 trees)" = sparse(function(g) g$sample_k & g$num_trees == 200),
    "today: k drawn" = sparse(drawn),
    "k 0.5, 1, 2" = sparse(fixed(0.5, 1, 2)),
    "+ k 0.5, 1, 2" = sparse(or(fixed(0.5, 1, 2), drawn)),
    "+ not sparse" = both(drawn),
    "all" = both(or(fixed(0.5, 1, 2), drawn))))

by_problem <- function(x, problem) tapply(x, problem, mean, na.rm = TRUE)
show <- function(x, digits = 2) sprintf("%.*f (%.*f)", digits, mean(x), digits, sd(x) / sqrt(length(x)))
for (type in names(candidates)) {
  d <- r[r$type == type, ]
  if (!nrow(d)) next
  runs <- split(d, list(d$problem, d$rep), drop = TRUE)
  problem <- vapply(runs, function(g) as.character(g$problem[1]), "")
  picks <- lapply(candidates[[type]], function(use) do.call(rbind, lapply(runs, function(g) {
    h <- g[use(g), ]
    p <- h[which.min(h$cv_error), ]
    cbind(p, loss = 100 * (p$error / min(g$error) - 1), settings = nrow(h), cv_time = sum(h$cv_secs))
  })))
  today <- picks[[grep("^today", names(picks))]]
  cat("==", type, "\n")
  cat("Loss in %, difference to today's grid in points (standard errors over", length(unique(problem)), "problems), and by the rule above\n\n")
  cat("| grid | settings | CV time | loss | difference | error ratio | worst problem | best problem | coverage of f, change | worst problem | coverage of y | rule |\n")
  cat("|", strrep("---|", 12), "\n", sep = "")
  for (name in names(picks)) {
    p <- picks[[name]]
    diff <- by_problem(p$loss - today$loss, problem)
    ratio <- exp(by_problem(log(p$error / today$error), problem))
    cover <- by_problem(100 * (p$cover_f - today$cover_f), problem); cover <- cover[is.finite(cover)]
    se <- sd(diff) / sqrt(length(diff))
    verdict <- if (identical(p, today)) "" else paste(c(if (!(mean(diff) < -2 * se && mean(diff) <= -0.5)) "1", if (max(ratio) > 1.03) "2",
      if (mean(cover) < -1 || min(cover) < -2) "3"), collapse = ", ")
    cat(sprintf("| %s | %d | %.1fx | %s | %s | %.4f | %.3f %s | %.3f %s | %+.2f | %+.2f | %s | %s |\n", name, p$settings[1], sum(p$cv_time) / sum(today$cv_time),
      show(by_problem(p$loss, problem)), show(diff), exp(mean(log(ratio))), max(ratio), names(ratio)[which.max(ratio)], min(ratio),
      names(ratio)[which.min(ratio)], mean(cover), min(cover), if (type == "regression") sprintf("%.3f", mean(p$cover_y)) else "",
      if (identical(p, today)) "" else if (nzchar(verdict)) paste("fails", verdict) else "passes"))
  }
  all <- picks[["all"]]
  cat(sprintf("\nOf all points cross-validation picks a drawn k in %.0f%% of the runs and no sparse prior in %.0f%%. The best point on held-out data has them in %.0f%% and %.0f%%.\n",
    100 * mean(all$sample_k), 100 * mean(!all$sparse), 100 * mean(vapply(runs, function(g) g$sample_k[which.min(g$error)], NA)),
    100 * mean(vapply(runs, function(g) !g$sparse[which.min(g$error)], NA))))
  cat("\nHeld-out error of the pick divided by that of today's grid, by problem\n\n")
  others <- setdiff(names(picks), names(picks)[grep("^today", names(picks))])
  t <- sapply(picks[others], function(p) exp(by_problem(log(p$error / today$error), problem)))
  cat("| problem |", paste(others, collapse = " | "), "|\n|", strrep("---|", length(others) + 1), "\n", sep = "")
  for (i in seq_len(nrow(t))) cat("|", rownames(t)[i], "|", paste(sprintf("%.3f", t[i, ]), collapse = " | "), "|\n")
  cat("\n")
}
