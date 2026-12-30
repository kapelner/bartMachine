#!/usr/bin/env Rscript
# Tables and rules of the study of constant_variance_share. Log densities are natural logarithms per held-out response, times 100. Ratios are geometric means. A
# difference is averaged over the replicates of a problem and the two numbers of trees (50, 200); standard errors are over problems, and within one problem over replicates.
#
# THE RULES, fixed before any result of study.R's sets "study" and "long" was seen (2026-12-30). They only recommend: the maintainer decides, and no default is changed.
# Rule 0 (the pilot, on replicates 901-920, not used again): the variance forest follows the residuals during the first part, which gives it the whole burn-in, unless
#   letting it wait has a higher log density over the pilot's problems by more than two standard errors and 0.5.
# Rule 1, useful as an option: against "none", on the problems with a jump in 4% and 10% of the rows, some length lowers the held-out RMSE by at least 5% on average and by
#   more than two standard errors, without a log density on those problems that is lower by more than 0.5.
# Rule 2, recommended as the default. A length (quarter, half, all500) qualifies if it meets rule 1 and
#   2a. its log density over all problems is not lower than that of none (mean difference at least -0.3, and not below 0 by more than two standard errors), and on no single
#       problem lower by more than 2 and two standard errors of that problem;
#   2b. over the problems without a jump its RMSE is at most 0.5% higher, and on no single one more than 3% and two standard errors;
#   2c. coverage of f (simulations) falls by at most 1 point on average and 2 on any problem; coverage of y in each third of the true noise is on average not farther from 95 by
#       more than 0.5 points;
#   2d. the median R-hat of f and of log s, averaged over problems, rise by at most 0.02;
#   2e. the time rises by at most 10%, or for all500, whose burn-in is longer, its log density over all problems exceeds that of the best of quarter and half by more than two
#       standard errors.
#   2f. the set "long" finds no change of the posterior where chains converge: on problems with a median R-hat of f and log s of at most 1.05 for none and half, the distance
#       between half and none is at most 1.5 times that between none and none with another seed (geometric mean over problems).
#   Of those that qualify, the shortest whose RMSE on the jump problems is within one standard error of the best one's.
# none500 separates what the longer burn-in of all500 does from what its start does. noise4 is the problem where the noise explanation is the true one: always shown by itself.
#
# Usage: Rscript calibration/hetero_mean_first/analyze.R <directory with the .rds files, searched with its subfolders>
files <- list.files(commandArgs(TRUE)[1], "\\.rds$", full.names = TRUE, recursive = TRUE)
if (anyDuplicated(basename(files))) stop("several records of the same problem and replicate")
records <- lapply(files, readRDS)
set_of <- vapply(records, function(r) r$set[1], "")
se <- function(x) if (length(x) > 1) sd(x) / sqrt(length(x)) else NA
show <- function(x, digits = 2) sprintf("%.*f (%.*f)", digits, mean(x), digits, se(x))
ratio <- function(x) sprintf("%.3f (%.3f)", exp(mean(x)), exp(mean(x)) * se(x))
row <- function(...) cat("|", paste(c(...), collapse = " | "), "|\n")
header <- function(...) { row(...); cat("|", strrep("---|", length(c(...))), "\n", sep = "") }

load_set <- function(set) {
  r <- do.call(rbind, records[set_of == set])
  if (is.null(r)) return(NULL)
  per <- table(r$problem, r$config)
  cat(sprintf("\n# Set %s: %d files, %d fits, %d problems; fits per problem and setting: %s; without a finite RMSE, log density or R-hat of f: %d\n", set, sum(set_of == set), nrow(r),
    nrow(per), paste(sort(unique(c(per))), collapse = ", "), sum(!is.finite(r$rmse) | !is.finite(r$density) | !is.finite(r$rhat_f))))
  r
}
# per problem and replicate (the numbers of trees averaged), the difference of config a and b of a column; log: of its logarithm
paired <- function(r, column, a, b = "none", log = FALSE, trees = unique(r$num_trees)) {
  r <- r[r$num_trees %in% trees, ]; v <- if (log) log(r[[column]]) else r[[column]]
  key <- paste(r$problem, r$rep, r$num_trees); i <- r$config == a; j <- match(key[i], key[r$config == b]); d <- v[i] - v[r$config == b][j]
  m <- aggregate(d, list(problem = r$problem[i], rep = r$rep[i]), mean)
  list(mean = tapply(m$x, m$problem, mean), se = tapply(m$x, m$problem, se))
}
kind_of <- function(p) ifelse(startsWith(p, "real"), "real", ifelse(grepl("jump", p), "jump", ifelse(grepl("noise4", p), "noise4", ifelse(grepl("constant", p), "constant noise", "varying noise"))))
off <- function(r) { for (c in c("cover_low", "cover_mid", "cover_high")) r[[paste0("off_", c)]] <- abs(ave(r[[c]], r$problem, r$num_trees, r$config, FUN = mean) - 95); r }

if (!is.null(pilot <- load_set("pilot"))) {
  cat("\nAgainst none\n\n"); header("setting", "problem", "RMSE, ratio", "RMSE of f, ratio", "log density", "R-hat of log s", "time, ratio")
  for (a in setdiff(unique(pilot$config), "none")) for (p in unique(pilot$problem)) { q <- pilot[pilot$problem == p, ]
    v <- function(column, log = FALSE) { x <- paired(q, column, a, log = log); c(x$mean, x$se) }
    f <- v("rmse", TRUE); g <- v("rmse_f", TRUE); l <- v("density"); h <- v("rhat_s"); t <- v("secs", TRUE)
    row(a, p, sprintf("%.3f (%.3f)", exp(f[1]), f[2]), sprintf("%.3f (%.3f)", exp(g[1]), g[2]), sprintf("%.2f (%.2f)", l[1], l[2]), sprintf("%.3f (%.3f)", h[1], h[2]), sprintf("%.2f", exp(t[1]))) }
  for (s in c("quarter", "half")) { w <- paste0(s, "_waits"); b <- paste0(s, "_follows"); l <- paired(pilot, "density", w, b)$mean
    cat(sprintf("Rule 0, %s, waits less follows: log density %s, RMSE ratio %s, time ratio %s\n", s, show(l), ratio(paired(pilot, "rmse", w, b, log = TRUE)$mean), ratio(paired(pilot, "secs", w, b, log = TRUE)$mean))) }
}

if (!is.null(r <- load_set("study"))) {
  r <- off(r); configs <- c("quarter", "half", "all500", "none500", "constant")
  for (trees in list(c(50, 200), 50, 200)) {
    cat("\n## Against none, trees:", paste(trees, collapse = " and "), "\n\n"); header("setting", "group", "problems", "held-out RMSE, ratio", "RMSE of f, ratio", "log density x 100", "time, ratio")
    for (a in configs) for (g in c("all", "jump", "noise4", "varying noise", "constant noise", "real")) {
      v <- function(column, log = FALSE) { x <- paired(r, column, a, log = log, trees = trees)$mean; x[g == "all" | kind_of(names(x)) == g] }
      row(a, g, length(v("rmse")), ratio(v("rmse", TRUE)), if (g %in% c("all", "real")) "" else ratio(v("rmse_f", TRUE)), show(v("density")), ratio(v("secs", TRUE))) }
  }
  cat("\n## By problem: held-out RMSE ratio to none; difference of the log density x 100\n\n"); header("problem", "RMSE of none, 200 trees", paste("RMSE,", configs), paste("log density,", configs[1:4]))
  for (p in unique(r$problem)) { q <- r[r$problem == p, ]
    one <- function(a, column, log) { x <- paired(q, column, a, log = log); if (log) sprintf("%.3f (%.3f)", exp(x$mean), exp(x$mean) * x$se) else sprintf("%.2f (%.2f)", x$mean, x$se) }
    row(p, signif(mean(q$rmse[q$config == "none" & q$num_trees == 200]), 3), vapply(configs, one, "", "rmse", TRUE), vapply(configs[1:4], one, "", "density", FALSE)) }
  cat("\n## Coverage in % and R-hat, means over problems\n\n"); header("setting", "group", "f", "y", "y, low noise", "middle", "high", "R-hat of f, median", "90% quantile", "R-hat of log s, median", "90% quantile")
  for (a in c("none", configs)) for (g in c("jump", "noise4", "varying noise", "constant noise", "real")) { q <- r[r$config == a & kind_of(r$problem) == g, ]
    m <- function(column) { x <- mean(tapply(q[[column]], q$problem, mean)); if (is.finite(x)) x else NA }
    row(a, g, sprintf("%.1f", vapply(c("cover_f", "cover_y", "cover_low", "cover_mid", "cover_high"), m, 0)), sprintf("%.3f", vapply(c("rhat_f", "rhat_f90", "rhat_s", "rhat_s90"), m, 0))) }
}

if (!is.null(long <- load_set("long"))) {  # distances between the posteriors of pairs of settings, in posterior standard deviations, root mean square over the test rows
  cat("\n## Long chains, 50 trees: distance of posterior means at the test rows, in posterior standard deviations\n\n")
  header("problem", "median R-hat of f: none, half", "of log s: none, half", "f: none and half", "none and none, another seed", "log s: none and half", "none and none, another seed", "log density, half less none", "RMSE, half / none")
  distances <- lapply(split(long, long$problem), function(q) {
    by_rep <- vapply(split(q, q$rep), function(z) { s <- setNames(z$summary, z$config)
      d <- function(a, b, v) { sdv <- paste0("sd_", v); sqrt(mean((s[[a]][[v]] - s[[b]][[v]])^2 / ((s[[a]][[sdv]]^2 + s[[b]][[sdv]]^2) / 2))) }
      c(d("none", "half", "f"), d("none", "none_again", "f"), d("none", "half", "ls"), d("none", "none_again", "ls")) }, numeric(4))
    d <- rowMeans(by_rep); med <- function(c, v) median(q[[v]][q$config == c]); rf <- c(med("none", "rhat_f"), med("half", "rhat_f")); rs <- c(med("none", "rhat_s"), med("half", "rhat_s"))
    l <- paired(q, "density", "half"); e <- paired(q, "rmse", "half", log = TRUE)
    row(q$problem[1], sprintf("%.3f, %.3f", rf[1], rf[2]), sprintf("%.3f, %.3f", rs[1], rs[2]), sprintf("%.3f", d), sprintf("%.2f (%.2f)", l$mean, l$se), sprintf("%.3f (%.3f)", exp(e$mean), e$se))
    list(converged = max(rf, rs) <= 1.05, f = log(d[1] / d[2]), s = log(d[3] / d[4])) })
  use <- Filter(function(d) d$converged, distances)
  far <- if (length(use)) c(f = exp(mean(vapply(use, function(d) d$f, 0))), s = exp(mean(vapply(use, function(d) d$s, 0)))) else c(f = NA, s = NA)
  cat(sprintf("\nRule 2f: %d of %d problems converged; distance half to none over none to none: f %.2f, log s %.2f (at most 1.5): %s\n", length(use), length(distances), far[1], far[2],
    if (anyNA(far)) "not decided" else if (all(far <= 1.5)) "pass" else "FAIL"))
}

if (!is.null(r)) {
  cat("\n# The rules\n\n")
  jump_problems <- function(x) x[grepl("jump(4|10)-", names(x))]
  verdicts <- sapply(c("quarter", "half", "all500"), function(a) {
    rm <- paired(r, "rmse", a, log = TRUE); de <- paired(r, "density", a); j <- jump_problems(rm$mean); plain <- !grepl("jump", names(rm$mean))
    cf <- paired(r, "cover_f", a)$mean; cf <- cf[is.finite(cf)]
    thirds <- vapply(c("off_cover_low", "off_cover_mid", "off_cover_high"), function(c) { x <- paired(r, c, a)$mean; mean(x[is.finite(x)]) }, 0)
    time <- exp(mean(paired(r, "secs", a, log = TRUE)$mean)); gain <- sapply(c("quarter", "half"), function(b) { x <- paired(r, "density", a, b)$mean; mean(x) - 2 * se(x) })
    checks <- c(rule1 = mean(j) <= log(0.95) && mean(j) < -2 * se(j) && mean(jump_problems(de$mean)) >= -0.5,
      `2a` = mean(de$mean) >= -0.3 && mean(de$mean) >= -2 * se(de$mean) && !any(de$mean < -2 & de$mean < -2 * de$se),
      `2b` = mean(rm$mean[plain]) <= log(1.005) && !any(rm$mean[plain] > log(1.03) & rm$mean[plain] > 2 * rm$se[plain]),
      `2c` = mean(cf) >= -1 && min(cf) >= -2 && all(thirds <= 0.5), `2d` = mean(paired(r, "rhat_f", a)$mean) <= 0.02 && mean(paired(r, "rhat_s", a)$mean) <= 0.02,
      `2e` = if (a == "all500") all(gain > 0) else time <= 1.1)
    cat(sprintf("%s: RMSE on jumps %s; log density there %s, over all %s, lowest %.2f (%s); RMSE without jumps %s, highest %.3f (%s); coverage of f %+.2f, lowest %+.2f (%s); distance of the coverage of y from 95 by thirds %s; R-hat of f %+.3f, of log s %+.3f; time %.2f\n    %s\n",
      a, ratio(j), show(jump_problems(de$mean)), show(de$mean), min(de$mean), names(de$mean)[which.min(de$mean)], ratio(rm$mean[plain]), exp(max(rm$mean[plain])), names(which.max(rm$mean[plain])), mean(cf), min(cf),
      names(which.min(cf)), paste(sprintf("%+.2f", thirds), collapse = " "), mean(paired(r, "rhat_f", a)$mean), mean(paired(r, "rhat_s", a)$mean), time, paste(names(checks), ifelse(checks, "pass", "FAIL"), collapse = ", ")))
    checks
  })
  cat("\nUseful as an option (rule 1):", paste(colnames(verdicts)[verdicts["rule1", ]], collapse = ", "), "\nQualify as the default (rules 1 and 2a-2e; 2f above):",
    if (any(ok <- apply(verdicts, 2, all))) paste(colnames(verdicts)[ok], collapse = ", ") else "none", "\n")
  if (any(ok)) {
    m <- sapply(colnames(verdicts)[ok], function(a) mean(jump_problems(paired(r, "rmse", a, log = TRUE)$mean))); best <- names(which.min(m))
    within <- vapply(names(m), function(a) { x <- jump_problems(paired(r, "rmse", a, best, log = TRUE)$mean); a == best || mean(x) <= se(x) }, NA)
    cat("Recommended length, the shortest within one standard error of the best:", names(m)[within][1], "\n")
  }
}
