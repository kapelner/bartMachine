#!/usr/bin/env Rscript
# Replays bartMachineCV on the records of study.R with the RMSE and with the log density as the loss, with and without heteroskedastic models, and judges
# the final model of what each chooses on held-out data. All log densities are natural logarithms per response, times 100: a difference of 1 is a held-out density
# that is about 1% higher. Standard errors are over problems (the replicates of a problem are averaged first).
#
# THE RULES, fixed before any result was seen (2026-12-29). They only recommend: the maintainer decides, and no default is changed by this study.
# Rule 1, the loss. The log density is recommended as the default loss of a regression, with the grid of today, if against the RMSE
#   1a. the held-out log density of its picks is higher by more than two standard errors of the paired difference, and by at least 0.5;
#   1b. their held-out RMSE is not worse by more than 0.5% on average, nor by more than 3% on any problem (geometric means);
#   1c. the coverage of f of its picks, on the simulations, falls by at most 1 point on average and 2 points on the worst problem;
#   1d. the coverage of y of its picks is on average (over problems) not farther from 95% by more than 0.2 points.
# Rule 2, heteroskedastic_cvs = c(FALSE, TRUE) with the log density as the default, against today's default (RMSE, constant variance), if
#   2a. 1a holds with at least 1 instead of 0.5, as it is more work, over all problems and also over the real data sets alone, because the simulations with
#       varying noise were chosen for this question;
#   2b. 1b, 1c and 1d hold;
#   2c. on the simulations with constant normal noise its held-out log density is at most 0.5 below that of the log density without heteroskedastic models on
#       average, and at most 2 on the worst problem.
# Rule 3, what to advise somebody who wants good prediction intervals: of "never" (constant variance), "always" (heteroskedastic), "test" (heteroskedastic if the
#   Breusch-Pagan or the White test of check_assumption_homoskedasticity() rejects at 2.5% each) and "compare" (heteroskedastic_cvs), all with the log density as the loss, the
#   simplest, in this order, whose held-out log density is within one standard error (of the paired difference) of the highest mean.
# Rule 4, shared models. Pairs of nu and q may share models under the log density as they do under the RMSE if choosing by the shared models costs at most 0.2 of
#   held-out log density against models of their own on average, or less than two standard errors of that difference, and the median absolute difference of their
#   out-of-fold log densities is not larger than that between two seeds.
# Expected beforehand: no score of y can see credible intervals for f that are too narrow at k = 5, so the coverage of f of the picks is reported, whatever it is.
#
# Usage: Rscript calibration/cv_log_density/analyze.R <directory with the .rds files, searched with its subfolders>
args <- commandArgs(trailingOnly = TRUE)
files <- list.files(args[1], "\\.rds$", full.names = TRUE, recursive = TRUE)
stopifnot(length(files) > 0)
r <- do.call(rbind, lapply(files, readRDS))
if (anyDuplicated(basename(files))) stop("there are several records of the same problem and replicate")
r$density <- 100 * r$density; r$cv_density <- 100 * r$cv_density; r$density_true <- 100 * r$density_true
runs <- split(r, list(r$problem, r$rep), drop = TRUE)
problem <- vapply(runs, function(g) as.character(g$problem[1]), "")
varies <- vapply(runs, function(g) g$varies[1], NA)
all_problems <- sort(unique(problem))
group_of <- setNames(ifelse(startsWith(all_problems, "real"), "real", ifelse(grepl("tails", all_problems), "tails",
  ifelse(varies[match(all_problems, problem)], "varying noise", "constant noise"))), all_problems)
cat(sprintf("%d problems, %d replicates or splits, %d points fitted (24 each: %s)\n", length(all_problems), length(runs), nrow(r), all(vapply(runs, nrow, 0L) == 24)))
print(table(replicates = tapply(rep(1, length(runs)), problem, sum)))
bad <- !is.finite(r$cv_density) | !is.finite(r$density) | !is.finite(r$cv_rmse) | !is.finite(r$rmse)
cat("points without a finite score:", sum(bad), "\n\n")

rejects <- vapply(runs, function(g) { p <- g[which(!is.na(g$p_bp)), ]; min(p$p_bp, p$p_white, na.rm = TRUE) < 0.025 }, NA)
constant <- function(g) !g$heteroskedastic
least <- function(g, use, by) { h <- g[use, ]; h[if (by == "rmse") which.min(h$cv_rmse) else which.max(h$cv_density), ] }
pick <- function(choose) do.call(rbind, lapply(seq_along(runs), function(i) choose(runs[[i]], i)))
picks <- list(
  "default model (k 2, 200 trees)" = pick(function(g, i) g[!g$heteroskedastic & g$k == 2 & g$num_trees == 200 & g$nu == 3 & g$q == 0.9, ]),
  "RMSE (today)" = pick(function(g, i) least(g, constant(g), "rmse")),
  "log density (never)" = pick(function(g, i) least(g, constant(g), "density")),
  "RMSE, both kinds" = pick(function(g, i) least(g, TRUE, "rmse")),
  "log density, both kinds (compare)" = pick(function(g, i) least(g, TRUE, "density")),
  "log density, heteroskedastic (always)" = pick(function(g, i) least(g, g$heteroskedastic, "density")),
  "log density, by the tests (test)" = pick(function(g, i) least(g, g$heteroskedastic == rejects[i], "density")),
  "best held-out log density (unknowable)" = pick(function(g, i) g[which.max(g$density), ]))
today <- picks[["RMSE (today)"]]

mean_of <- function(x, keep = TRUE) { m <- tapply(x[keep], problem[keep], mean, na.rm = TRUE); m[is.finite(m)] }
se <- function(x) sd(x) / sqrt(length(x))
show <- function(x, digits = 2) sprintf("%.*f (%.*f)", digits, mean(x), digits, se(x))
off <- function(p) mean_of(100 * abs(p$cover_y - 0.95))
work <- function(name) { # seconds of the folds' models of its grid, one thread, each point by itself
  kinds <- if (grepl("default", name)) NULL else if (grepl("both", name)) c(FALSE, TRUE) else if (grepl("always", name)) TRUE else if (grepl("tests|best", name)) NA else FALSE
  if (is.null(kinds)) return(0)
  if (is.na(kinds[1])) return(NA)
  sum(r$cv_secs[r$heteroskedastic %in% kinds])
}
base_work <- work("RMSE (today)")

table_for <- function(keep, title) {
  cat("\n### ", title, " (", length(unique(problem[keep])), " problems)\n\n", sep = "")
  cat("| choice | held-out log density x 100, less that of today | held-out RMSE, ratio to today | worst problem | RMSE of f, ratio | coverage of f | worst problem | coverage of y | its distance from 95%, points | heteroskedastic | work of the folds |\n")
  cat("|", strrep("---|", 11), "\n", sep = "")
  for (name in names(picks)) {
    p <- picks[[name]]
    ratio <- mean_of(log(p$rmse / today$rmse), keep); ratio_f <- mean_of(log(p$rmse_f / today$rmse_f), keep); cover <- mean_of(100 * p$cover_f, keep)
    cat(sprintf("| %s | %s | %.4f (%.4f) | %.3f %s | %s | %s | %s | %.1f | %.2f | %.0f%% | %s |\n", name, show(mean_of(p$density - today$density, keep)), exp(mean(ratio)), se(ratio), exp(max(ratio)),
      sub("-regression", "", names(ratio)[which.max(ratio)]), if (length(ratio_f)) sprintf("%.4f", exp(mean(ratio_f))) else "", if (length(cover)) sprintf("%.1f", mean(cover)) else "",
      if (length(cover)) sprintf("%.1f", min(cover)) else "", mean(mean_of(100 * p$cover_y, keep)), mean(mean_of(100 * abs(p$cover_y - 0.95), keep)),
      100 * mean(p$heteroskedastic[keep]), if (is.na(work(name))) "" else sprintf("%.1fx", work(name) / base_work)))
  }
}
cat("## What each choice gives\n\nToday: the RMSE, with constant variance. Differences and ratios are of the final models (standard errors over problems).\n")
table_for(rep(TRUE, length(runs)), "All problems")
for (group in unique(group_of)) table_for(group_of[problem] == group, group)

cat("\n## What is chosen: shares of the replicates in %\n\n| choice | k 2 | k 3 | k 5 | nu 3, q 0.9 | nu 3, q 0.99 | nu 10, q 0.75 | 50 trees | heteroskedastic |\n|", strrep("---|", 9), "\n", sep = "")
for (name in names(picks)[-1]) {
  p <- picks[[name]]
  pair <- p$pair[!p$heteroskedastic]
  cat("|", name, "|", paste(sprintf("%.0f", 100 * c(mean(p$k == 2), mean(p$k == 3), mean(p$k == 5), if (length(pair)) vapply(1:3, function(i) mean(pair == i), 0) else rep(NA, 3),
    mean(p$num_trees == 50), mean(p$heteroskedastic))), collapse = " | "), "|\n")
}
cat("\nCoverage of f (simulations) of the final models at each k, whatever is chosen, and their held-out scores less those of k = 2:\n\n| k | heteroskedastic | coverage of f | log density x 100 | RMSE ratio |\n|---|---|---|---|---|\n")
for (h in c(FALSE, TRUE)) for (k in c(2, 3, 5)) {
  at <- function(k) r[r$heteroskedastic == h & r$k == k, ]; a <- at(k); b <- at(2)
  a <- a[order(a$problem, a$rep, a$num_trees, a$pair), ]; b <- b[order(b$problem, b$rep, b$num_trees, b$pair), ]
  cat(sprintf("| %g | %s | %.1f | %s | %.4f |\n", k, h, mean(tapply(100 * a$cover_f, a$problem, mean), na.rm = TRUE), show(tapply(a$density - b$density, a$problem, mean)),
    exp(mean(tapply(log(a$rmse / b$rmse), a$problem, mean)))))
}

cat("\n## The choice of heteroskedastic models where the truth is known\n\n")
cat("right: heteroskedastic where the noise varies, and not where it is constant. better: the share of the replicates in which the kind chosen has the higher held-out log density\n\n")
kind <- function(name) picks[[name]]$heteroskedastic
hetero_best <- picks[["log density, heteroskedastic (always)"]]$density > picks[["log density (never)"]]$density
cat("| problem | noise | compare chooses it | by RMSE | tests reject | log density x 100: always - never | compare - never | test - never | true - never |\n|", strrep("---|", 9), "\n", sep = "")
never <- picks[["log density (never)"]]
for (name in all_problems) {
  at <- problem == name
  gain <- function(other) sprintf("%.1f (%.1f)", mean((picks[[other]]$density - never$density)[at]), se((picks[[other]]$density - never$density)[at]))
  cat(sprintf("| %s | %s | %.0f%% | %.0f%% | %.0f%% | %s | %s | %s | %s |\n", sub("-regression", "", name), group_of[[name]], 100 * mean(kind("log density, both kinds (compare)")[at]),
    100 * mean(kind("RMSE, both kinds")[at]), 100 * mean(rejects[at]), gain("log density, heteroskedastic (always)"), gain("log density, both kinds (compare)"),
    gain("log density, by the tests (test)"), if (is.na(never$density_true[at][1])) "" else sprintf("%.1f", mean((never$density_true - never$density)[at]))))
}
known <- !is.na(varies)
cat("\n| rule | right, varying noise | right, constant noise | right, constant noise with heavy tails | better, simulations | better, real data |\n|", strrep("---|", 6), "\n", sep = "")
for (rule in list(c("never", NA), c("always", NA), c("test", "log density, by the tests (test)"), c("compare", "log density, both kinds (compare)"), c("compare by RMSE", "RMSE, both kinds"))) {
  chosen <- if (rule[1] == "never") rep(FALSE, length(runs)) else if (rule[1] == "always") rep(TRUE, length(runs)) else kind(rule[2])
  g <- group_of[problem]
  cat(sprintf("| %s | %.0f%% | %.0f%% | %.0f%% | %.0f%% | %.0f%% |\n", rule[1], 100 * mean(chosen[g == "varying noise"]), 100 * mean(!chosen[g == "constant noise"]),
    100 * mean(!chosen[g == "tails"]), 100 * mean((chosen == hetero_best)[known]), 100 * mean((chosen == hetero_best)[!known])))
}

cat("\n## Coverage of 95% prediction intervals of y by tercile of the true noise, where it varies\n\n| choice | lowest noise | middle | highest noise |\n|---|---|---|---|\n")
for (name in names(picks)) {
  p <- picks[[name]]
  cat(sprintf("| %s | %.1f | %.1f | %.1f |\n", name, mean(mean_of(100 * p$cover_y_low)), mean(mean_of(100 * p$cover_y_mid)), mean(mean_of(100 * p$cover_y_high))))
}

cat("\n## Shared models of the pairs of nu and q\n\n")
plain <- lapply(runs, function(g) g[!g$heteroskedastic, ])
regret <- vapply(plain, function(g) g$density[which.max(g$shared)] - g$density[which.max(g$own)], 0)
seed_regret <- vapply(plain, function(g) g$density[which.max(g$other_seed)] - g$density[which.max(g$own)], 0)
flat <- do.call(rbind, plain)
others <- flat[flat$shared != flat$own, ]
cat(sprintf("same point chosen as with models of their own: %.0f%% (with another seed: %.0f%%)\n", 100 * mean(vapply(plain, function(g) which.max(g$shared) == which.max(g$own), NA)),
  100 * mean(vapply(plain, function(g) which.max(g$other_seed) == which.max(g$own), NA))))
cat(sprintf("held-out log density x 100 of the choice less that with own models: %s (another seed: %s)\n", show(mean_of(regret)), show(mean_of(seed_regret))))
cat(sprintf("|difference| of the out-of-fold log densities x 100: median %.2f, 95%% %.2f, largest %.2f, over the %.0f%% of the points that were reweighted; between two seeds: %.2f, %.2f, %.2f\n",
  100 * median(abs(others$shared - others$own)), 100 * quantile(abs(others$shared - others$own), 0.95), 100 * max(abs(others$shared - others$own)), 100 * nrow(others) / nrow(flat),
  100 * median(abs(flat$other_seed - flat$own)), 100 * quantile(abs(flat$other_seed - flat$own), 0.95), 100 * max(abs(flat$other_seed - flat$own))))
cat(sprintf("mean difference (bias): %.3f\n", 100 * mean(others$shared - others$own)))
secs <- function(what) sum(vapply(runs, function(g) g[[what]][1], 0))
cat(sprintf("time: %.0f s instead of %.0f s (%.2fx)\n", secs("secs_shared"), secs("secs_own"), secs("secs_own") / secs("secs_shared")))
cat("out-of-fold log densities of study.R's k_fold_cv() equal those of the engine's grid: ", isTRUE(all.equal(flat$own * 100, flat$cv_density)), "\n", sep = "")

cat("\n## The rules\n\n")
verdict <- function(name, ok, numbers) cat(sprintf("%s: %s  [%s]\n", name, if (ok) "holds" else "FAILS", numbers))
gain_rule <- function(p, least, keep = TRUE) { d <- mean_of((p$density - today$density), keep); list(ok = mean(d) > 2 * se(d) && mean(d) >= least, text = show(d)) }
common <- function(p, rule) {
  ratio <- mean_of(log(p$rmse / today$rmse)); cover <- mean_of(100 * (p$cover_f - today$cover_f)); distance <- mean(off(p)) - mean(off(today))
  verdict(paste0(rule, "b, RMSE of y"), exp(mean(ratio)) <= 1.005 && exp(max(ratio)) <= 1.03, sprintf("%.4f, worst %.3f %s", exp(mean(ratio)), exp(max(ratio)), names(ratio)[which.max(ratio)]))
  verdict(paste0(rule, if (rule == "2") "b" else "c", ", coverage of f"), mean(cover) >= -1 && min(cover) >= -2, sprintf("%+.2f, worst %+.2f %s", mean(cover), min(cover), names(cover)[which.min(cover)]))
  verdict(paste0(rule, if (rule == "2") "b" else "d", ", coverage of y"), distance <= 0.2, sprintf("distance from 95%% %+.2f", distance))
}
p <- picks[["log density (never)"]]; g <- gain_rule(p, 0.5)
verdict("1a, log density of y", g$ok, g$text); common(p, "1")
p <- picks[["log density, both kinds (compare)"]]; g <- gain_rule(p, 1); real <- gain_rule(p, 1, group_of[problem] == "real")
verdict("2a, all problems", g$ok, g$text); verdict("2a, real data", real$ok, real$text); common(p, "2")
cost <- mean_of(p$density - never$density, group_of[problem] == "constant noise")
verdict("2c, constant noise", mean(cost) >= -0.5 && min(cost) >= -2, sprintf("%s, worst %.2f %s", show(cost), min(cost), names(cost)[which.min(cost)]))
rules <- c(never = "log density (never)", always = "log density, heteroskedastic (always)", test = "log density, by the tests (test)", compare = "log density, both kinds (compare)")
scores <- lapply(rules, function(name) mean_of(picks[[name]]$density - today$density))
top <- names(which.max(vapply(scores, mean, 0)))
within <- vapply(scores, function(s) mean(scores[[top]] - s) <= se(scores[[top]] - s) || identical(s, scores[[top]]), NA)
cat("3:", paste(sprintf("%s %s", names(scores), vapply(scores, show, "")), collapse = "; "), "\n   highest:", top, "; advice:", names(which(within))[1], "\n")
for (group in c("real", "varying noise", "constant noise", "tails")) cat("  ", group, ":", paste(sprintf("%s %s", names(rules), vapply(rules, function(name)
  show(mean_of(picks[[name]]$density - today$density, group_of[problem] == group)), "")), collapse = "; "), "\n")
d <- mean_of(regret)
verdict("4, shared models", (mean(d) >= -0.2 || mean(d) > -2 * se(d)) && median(abs(others$shared - others$own)) <= median(abs(flat$other_seed - flat$own)), show(d))
