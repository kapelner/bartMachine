#!/usr/bin/env Rscript
# Successive halving and shorter chains in bartMachineCV, replayed on the results of run_short.R. Usage:
#   Rscript calibration/cv_grid_study/replay_halving.R <out directory of run_short.R> [repeats]
# Loss as in analyze.R: the held-out error of the point that is picked, in excess of the best recorded point.
a <- commandArgs(TRUE); repeats <- if (length(a) > 1) as.integer(a[2]) else 200
res <- lapply(list.files(a[1], "\\.rds$", full.names = TRUE), readRDS)
LENGTHS <- c(draws200 = 450 / 1250, third = 1 / 3, ninth = 1 / 9)
for (type in c("regression", "classification")) {
  runs <- Filter(function(d) d$type[1] == type, res); problem <- vapply(runs, function(d) d$problem[1], "")
  by_problem <- function(v) 100 * mean(tapply(v, problem, mean))
  loss <- function(d, i) log(d$error[i] / min(d$error))
  cat(sprintf("\n== %s, %d runs of %d problems\n", type, length(runs), length(unique(problem))))
  cat("rank correlation of the errors with short chains and with full ones, over the points of the default tree prior (median, smallest)\n")
  for (len in names(LENGTHS)) { r <- vapply(runs, function(d) { m <- d$part == "main"; cor(d[[paste0("cv_", len)]][m], d$cv_error[m], method = "spearman") }, 0)
    cat(sprintf("  %-9s %.2f  %.2f (%s)\n", len, median(r), min(r), problem[which.min(r)])) }
  in_grid <- function(d) which(d$part == "main" & if (type == "regression") d$k %in% c(2, 3, 5) & paste(d$nu, d$q) %in% c("3 0.9", "3 0.99", "10 0.75") else d$k %in% c(0.5, 1, 2))
  cat("the default grid with chains of each length for the comparison (the final model is always of full length), and the difference to full chains (standard error over problems)\n")
  full <- vapply(runs, function(d) { g <- in_grid(d); loss(d, g[which.min(d$cv_error[g])]) }, 0)
  cat(sprintf("  %-9s %.2f%%\n", "full", by_problem(full)))
  for (len in names(LENGTHS)) { l <- vapply(runs, function(d) { g <- in_grid(d); loss(d, g[which.min(d[[paste0("cv_", len)]][g])]) }, 0)
    diff <- tapply(l - full, problem, mean)
    cat(sprintf("  %-9s %.2f%%  %+.2f (%.2f)  sweeps %.0f%%\n", len, by_problem(l), 100 * mean(diff), 100 * sd(diff) / sqrt(length(diff)), 100 * LENGTHS[[len]])) }
  for (space in c("ranges of the default grid", "all recorded points")) {
    cat("searches in the", space, "\n")
    for (budget in c(6, 9, 12, 18)) {
      m <- vapply(seq_along(runs), function(i) { d <- runs[[i]]
        points <- if (space == "all recorded points") seq_len(nrow(d)) else which(d$part == "main" & if (type == "regression") d$k >= 2 else d$k >= 0.5 & d$k <= 2)
        last <- max(1, round(budget / 3))
        if (9 * last > length(points) || budget > length(points)) return(c(NA, NA))
        rowMeans(vapply(seq_len(repeats), function(s) { set.seed(1000 * s + i)
          random <- sample(points, budget); p <- sample(points, 9 * last)
          p <- p[order(d$cv_ninth[p])][seq_len(3 * last)]; p <- p[order(d$cv_third[p])][seq_len(last)]
          c(loss(d, random[which.min(d$cv_error[random])]), loss(d, p[which.min(d$cv_error[p])])) }, c(0, 0))) }, c(0, 0))
      if (!anyNA(m)) cat(sprintf("  budget %2d  random %.2f%%  halving %.2f%%\n", budget, by_problem(m[1, ]), by_problem(m[2, ])))
    }
  }
}
