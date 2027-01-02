#!/usr/bin/env Rscript
# Step 1a of the SizeBART question: how much does the number of trees matter in the recorded runs of calibration/cv_grid_study
# (92 replicates or splits of 31 problems)? No new fits. Usage: Rscript calibration/sizebart/replay_cv_grid.R
#
# Everything but the number of trees is held at one point of the factorial, so the differences are due to the number of trees
# (and to Monte Carlo and test-set noise, which makes "best in hindsight" look better than any method could be).
files <- list.files("calibration/cv_grid_study/results", "\\.rds$", full.names = TRUE)
res <- lapply(files, readRDS)
se <- function(x) sd(x) / sqrt(length(x))
by_problem <- function(r, v) { m <- tapply(r[[v]], r$problem, mean); m[!is.na(m)] }
show <- function(name, x) cat(sprintf("  %-58s %+6.2f%% (%.2f)  largest %+6.1f%%  smallest %+6.1f%%\n", name, 100 * mean(x), 100 * se(x), 100 * max(x), 100 * min(x)))
for (type in c("regression", "classification")) {
  runs <- Filter(function(d) d$type[1] == type, res)
  settings <- if (type == "regression") expand.grid(k = c(2, 3, 5), nuq = c("3 0.9", "3 0.99", "10 0.75"), stringsAsFactors = FALSE) else
    data.frame(k = c(0.5, 1, 2), nuq = "3 0.9")
  rows <- do.call(rbind, lapply(runs, function(d) do.call(rbind, lapply(seq_len(nrow(settings)), function(s) {
    at <- function(tr) d[d$part == "main" & d$k == settings$k[s] & paste(d$nu, d$q) == settings$nuq[s] & d$num_trees == tr, ]
    a <- at(50); b <- at(200); stopifnot(nrow(a) == 1, nrow(b) == 1, is.finite(a$error), is.finite(b$error))
    cv <- if (a$cv_error <= b$cv_error) a else b
    data.frame(problem = d$problem[1], rep = d$rep[1], k = settings$k[s], nuq = settings$nuq[s], l50 = log(a$error), l200 = log(b$error), lcv = log(cv$error),
      pick200 = cv$num_trees == 200, right = (cv$error <= min(a$error, b$error)), c50 = a$cover_f, c200 = b$cover_f, ccv = cv$cover_f,
      w50 = a$width_f, w200 = b$width_f, cy50 = a$cover_y, cy200 = b$cover_y, t50 = a$secs, t200 = b$secs, tcv = a$cv_secs + b$cv_secs + cv$secs)
  }))))
  one <- function(r, name) {
    cat("\n", name, ": ", nrow(r), " runs, ", length(unique(r$problem)), " problems\n", sep = "")
    d <- data.frame(problem = r$problem, a = r$l200 - r$l50, b = r$lcv - r$l50, c = pmin(r$l50, r$l200) - r$l50, e = r$lcv - r$l200, best = r$lcv - pmin(r$l50, r$l200))
    show("log error, 200 against 50 trees", by_problem(d, "a"))
    show("cross-validated against 50", by_problem(d, "b"))
    show("cross-validated against 200", by_problem(d, "e"))
    show("the best in hindsight against 50", by_problem(d, "c"))
    show("cross-validated against the best in hindsight", by_problem(d, "best"))
    cat(sprintf("  CV picks 200 trees in %.0f%%; its pick is the better one in %.0f%% of the runs\n", 100 * mean(r$pick200), 100 * mean(r$right)))
    cat(sprintf("  |200 against 50| above 2%% in %.0f%% of the problems, above 5%% in %.0f%%\n", 100 * mean(abs(by_problem(d, "a")) > .02), 100 * mean(abs(by_problem(d, "a")) > .05)))
    cat(sprintf("  coverage of f: 50 %.1f%% (worst %.1f), 200 %.1f%% (worst %.1f), CV %.1f%%; of y: 50 %.1f%%, 200 %.1f%%; width of f, 200 / 50: %.2f\n",
      100 * mean(by_problem(r, "c50")), 100 * min(by_problem(r, "c50")), 100 * mean(by_problem(r, "c200")), 100 * min(by_problem(r, "c200")), 100 * mean(by_problem(r, "ccv")),
      100 * mean(by_problem(r, "cy50")), 100 * mean(by_problem(r, "cy200")), exp(mean(log(r$w200 / r$w50)))))
    cat(sprintf("  seconds: 50 trees %.0f, 200 trees %.0f, CV over the two and the final fit %.0f\n", sum(r$t50), sum(r$t200), sum(r$tcv)))
    invisible(by_problem(d, "a"))
  }
  cat("\n======", type, "\n")
  def <- if (type == "regression") rows[rows$k == 2 & rows$nuq == "3 0.9", ] else rows[rows$k == 1, ]
  a <- one(def, if (type == "regression") "default prior (k 2, nu 3, q 0.9)" else "k 1")
  cat("  by problem, 200 against 50, %:\n"); print(round(100 * sort(a), 1))
  one(rows, "averaged over the default grid's other settings")
}
