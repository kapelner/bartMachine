#!/usr/bin/env Rscript
# Replays bartMachineCV on the records of num_cuts.R: the default grid alone (num_cuts 0, as bartMachineCV does today) against
# the default grid crossed with num_cuts 0 and 100 (num_cuts_cvs = list(NULL, 100)). Each picks the point with the smallest
# out-of-fold error (cv_error) of its grid, and is judged by the held-out error (error) of the final model of that point.
# Loss: that error in excess of the best held-out error of all 36 (regression) or 12 (classification) points, which cannot be
# known in practice (as in analyze.R). Standard errors are over problems (the replicates of one problem are averaged first).
# A pick of the cuts is "wrong" when the best point without the cuts has the lower held-out error, and the other way round.
#
# Usage: Rscript calibration/cv_grid_study/num_cuts_analyze.R <out directory of num_cuts.R>
args <- commandArgs(trailingOnly = TRUE)
files <- list.files(args[1], "\\.rds$", full.names = TRUE)
r <- do.call(rbind, lapply(files, readRDS))
cat(sprintf("%d problems, %d replicates or splits, %d fits\n\n", length(unique(r$problem)), nrow(unique(r[c("problem", "rep")])), nrow(r)))

pick <- function(g) g[which.min(g$cv_error), ]
runs <- do.call(rbind, lapply(split(r, list(r$problem, r$rep), drop = TRUE), function(g) {
  best <- min(g$error)
  none <- g[g$num_cuts == 0, ]; cuts <- g[g$num_cuts == 100, ]
  a <- pick(none); b <- pick(g)
  data.frame(problem = g$problem[1], rep = g$rep[1], type = g$type[1], n = g$n[1],
    loss_default = a$error / best - 1, loss_with_cuts = b$error / best - 1, ratio = b$error / a$error,
    picks_cuts = b$num_cuts == 100,
    # which num_cuts is better on held-out data, each with its own CV-picked point and with its best point
    cuts_better_cv = pick(cuts)$error < a$error, cuts_better_best = min(cuts$error) < min(none$error),
    cover_f_default = a$cover_f, cover_f_with_cuts = b$cover_f, cover_y_default = a$cover_y, cover_y_with_cuts = b$cover_y,
    cv_secs_default = sum(none$cv_secs), cv_secs_with_cuts = sum(g$cv_secs))
}))
runs$wrong <- runs$picks_cuts != runs$cuts_better_cv

mean_se <- function(x, cluster) {
  m <- tapply(x, cluster, mean, na.rm = TRUE); m <- m[is.finite(m)]
  sprintf("%.2f (%.2f)", mean(m), sd(m) / sqrt(length(m)))
}
for (type in c("regression", "classification")) {
  x <- runs[runs$type == type, ]
  if (!nrow(x)) next
  cat("==", type, "(loss in %, standard errors over", length(unique(x$problem)), "problems)\n")
  cat(sprintf("  default grid             loss %s\n", mean_se(100 * x$loss_default, x$problem)))
  cat(sprintf("  with num_cuts 100 too    loss %s\n", mean_se(100 * x$loss_with_cuts, x$problem)))
  cat(sprintf("  difference               %s points\n", mean_se(100 * (x$loss_with_cuts - x$loss_default), x$problem)))
  cat(sprintf("  held-out error ratio     geometric mean %.4f, worst %.3f (%s), best %.3f (%s)\n", exp(mean(log(x$ratio))),
    max(x$ratio), x$problem[which.max(x$ratio)], min(x$ratio), x$problem[which.min(x$ratio)]))
  cat(sprintf("  picks the cuts in %.0f%% of runs; wrong num_cuts in %.0f%% (n <= 300: %.0f%%, n > 300: %.0f%%)\n",
    100 * mean(x$picks_cuts), 100 * mean(x$wrong), 100 * mean(x$wrong[x$n <= 300]), 100 * mean(x$wrong[x$n > 300])))
  if (type == "regression") {
    cat(sprintf("  coverage of y            %.3f -> %.3f\n", mean(x$cover_y_default, na.rm = TRUE), mean(x$cover_y_with_cuts, na.rm = TRUE)))
  }
  if (any(is.finite(x$cover_f_default))) {
    worst <- function(v) min(tapply(v, x$problem, mean, na.rm = TRUE), na.rm = TRUE)
    cat(sprintf("  coverage of f            mean %.3f -> %.3f, worst problem %.3f -> %.3f\n", mean(x$cover_f_default, na.rm = TRUE),
      mean(x$cover_f_with_cuts, na.rm = TRUE), worst(x$cover_f_default), worst(x$cover_f_with_cuts)))
  }
  cat(sprintf("  CV time                  %.1f -> %.1f s per run (sum of the fold fits)\n\n", mean(x$cv_secs_default), mean(x$cv_secs_with_cuts)))
  per <- aggregate(cbind(ratio = log(x$ratio), picks = x$picks_cuts, wrong = x$wrong, better_best = x$cuts_better_best) ~ problem + n,
    data = x, FUN = mean)
  per$ratio <- round(exp(per$ratio), 3)
  per <- per[order(per$ratio), ]
  print(format(per, digits = 3), row.names = FALSE)
  cat("\n")
}
