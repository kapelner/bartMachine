#!/usr/bin/env Rscript
# The tables of study.R's records, and the rule for recommending another default of variance_prior_sd.
#
# THE RULE, fixed before any result of this study was seen (2026-12-30). It only recommends: the maintainer decides, and the study changes no default.
# Everything is at the other defaults of the package, 50 mean trees and 50 variance trees, paired with the default 1.5 within every replicate. A problem is a
# simulation at one n, or a data set; the replicates of a problem are averaged first, and all means and standard errors are over problems. Log densities are x 100.
# Step 1, on the part "choice". Of 0.3, 0.5, 0.75, 1 and 2, a value is a candidate if against 1.5
#   benefit: the held-out RMSE is lower by at least 1% (geometric mean), and by more than two standard errors;
#   G1: the held-out log density is not lower by more than 1 on average, over all problems and over the real data alone;
#   G2: where the noise varies (groups "varying" and "local noise"), the coverage of y in the third with the most noise is on average at most 1 point farther below
#       95% (coverage above 95% counts as 95%), and on no problem by more than 3 points;
#   G3: the coverage of f, on the simulations, is lower by at most 1 point on average, and on no problem by more than 3 points down to below 90%;
#   G4: on no problem is the RMSE higher by more than 3%.
#   The candidate with the lowest mean RMSE goes on. If there is none, the default stays.
# Step 2, on the part "confirm". The value must have: an RMSE lower than at 1.5 by more than two standard errors (the 1% is not asked for again), and G1 to G4.
# Step 3, on "confirm" with 200 mean trees: its RMSE is not higher on average, and G1 holds.
# If all hold, the value is recommended as the new default; else 1.5, and the report says what a user gains and pays with the others.
# The reason for G1: heteroskedastic = TRUE is chosen for its intervals, and 1 is about 1% of the density of a held-out response, which nobody will notice.
#
# Not part of the rule, reported: 20 and 5 variance trees (is the effect of a value the same with every number?), and whether choosing the value by the out-of-fold log
# density or RMSE does better than any fixed one. The latter would be called worthwhile if it gains more than 1 of log density, or more than 1% of RMSE without
# a loss of more than 1 of log density, against the best fixed value, by more than two standard errors, on "confirm".
#
# Usage: Rscript analyze.R <directory with the .rds files, searched with its subfolders> [replicates of a simulation, 20] [splits of a data set, 10]
args <- commandArgs(trailingOnly = TRUE)
reps_sim <- if (length(args) > 1) as.integer(args[2]) else 20L; reps_real <- if (length(args) > 2) as.integer(args[3]) else 10L
files <- list.files(args[1], "-rep[0-9]+[.]rds$", full.names = TRUE, recursive = TRUE)
if (!length(files)) stop("there are no records")
if (anyDuplicated(basename(files))) stop("there are several records of the same problem and replicate: the shards did more than their part")
r <- do.call(rbind, lapply(files, readRDS))
VALUES <- c(0.3, 0.5, 0.75, 1, 1.5, 2)
per_record <- 26L
count <- table(unique(r[c("id", "rep")])$id); expected <- ifelse(startsWith(names(count), "sim-"), reps_sim, reps_real)
complete <- length(count) == 78 && all(count == expected) && all(table(paste(r$id, r$rep)) == per_record)
measures <- c("rmse", "ln", "cover_y")
cat(sprintf("%d problems (of 78), %d replicates or splits, %d fits and %d cross-validations; complete: %s; without a finite result: %d; engine: %s\n\n", length(count), length(files), nrow(r), sum(r$cv),
  complete, sum(!is.finite(as.matrix(r[measures])) | r$rmse <= 0) + sum(!is.finite(r$cv_ln[r$cv])), paste(unique(substr(r$sha, 1, 8)), collapse = ", ")))
r$key <- paste(r$id, r$rep)
se <- function(x) sd(x) / sqrt(length(x))
show <- function(x, digits = 1) if (length(x) < 2) "" else sprintf("%.*f (%.*f)", digits, mean(x), digits, se(x))
ratio <- function(x) if (length(x) < 2) "" else sprintf("%.3f (%.3f)", exp(mean(x)), exp(mean(x)) * se(x))
info <- unique(r[c("id", "part", "group", "n", "p")]); info <- info[order(info$part, info$group, info$id), ]
pick <- function(sd, trees = 50, variance_trees = 50) {  # sd NA: the constant variance
  a <- if (is.na(sd)) r[r$variance_trees == 0 & r$num_trees == trees, ] else r[r$num_trees == trees & r$variance_trees == variance_trees & r$sd %in% sd, ]
  a[order(a$key), ]
}
# one number per problem: log ratios of errors, differences of the others, b being the reference
compare <- function(a, b) {
  stopifnot(identical(a$key, b$key))
  below <- function(x) pmax(95 - x, 0)
  d <- data.frame(id = a$id, rmse = log(a$rmse / b$rmse), rmse_f = log(a$rmse_f / b$rmse_f), ln = a$ln - b$ln, cover_f = a$cover_f - b$cover_f, cover_f_a = a$cover_f, cover_y = a$cover_y,
    low = a$low, mid = a$mid, high = a$high, high_a = a$high, high_b = b$high, rmse_ln_s = a$rmse_ln_s)
  m <- aggregate(d[-1], d["id"], mean); m$less <- below(m$high_a) - below(m$high_b)  # of the mean coverage of the problem
  cbind(info[match(m$id, info$id), c("part", "group")], m)
}
ok <- function(x) x[is.finite(x)]

table_of <- function(part, title, rows, against, trees = 50) {
  cat("\n### ", title, "\n\n| variance | RMSE, all problems | constant | weak | varying | local noise | jump | real | worst problem | log density, all | constant | weak | varying | local noise | jump | real |\n|",
    strrep("---|", 16), "\n", sep = "")
  groups <- c("constant", "weak", "varying", "local noise", "jump", "real")
  for (i in seq_along(rows)) {
    m <- compare(rows[[i]], against); m <- m[m$part %in% part, ]
    cat("|", names(rows)[i], "|", ratio(m$rmse), "|", paste(vapply(groups, function(g) ratio(m$rmse[m$group == g]), ""), collapse = " | "), "|",
      sprintf("%.3f %s", exp(max(m$rmse)), m$id[which.max(m$rmse)]), "|", show(m$ln), "|", paste(vapply(groups, function(g) show(m$ln[m$group == g]), ""), collapse = " | "), "|\n")
  }
}
truth_table <- function(part, rows, against) {
  cat("\n| variance | RMSE of f, all | constant | weak | varying | local noise | jump | coverage of f | lowest of a problem | coverage of y, all problems | real | noise varies: low third | middle | high | RMSE of log s(x) |\n|", strrep("---|", 15), "\n", sep = "")
  for (i in seq_along(rows)) {
    m <- compare(rows[[i]], against); m <- m[m$part %in% part, ]; s <- m[m$group != "real", ]; v <- m[m$group %in% c("varying", "local noise"), ]
    cat("|", names(rows)[i], "|", ratio(s$rmse_f), "|", paste(vapply(c("constant", "weak", "varying", "local noise", "jump"), function(g) ratio(s$rmse_f[s$group == g]), ""), collapse = " | "), "|",
      sprintf("%.1f | %.1f %s | %.1f | %.1f | %.1f | %.1f | %.1f | %.3f |\n", mean(s$cover_f_a), min(s$cover_f_a), s$id[which.min(s$cover_f_a)], mean(m$cover_y), mean(m$cover_y[m$group == "real"]), mean(v$low), mean(v$mid),
        mean(v$high), mean(s$rmse_ln_s)))
  }
}
all_rows <- function(trees, variance_trees = 50) c(list("constant" = pick(NA, trees)), setNames(lapply(VALUES, pick, trees = trees, variance_trees = variance_trees), paste("sd", VALUES)))
base <- pick(1.5); base200 <- pick(1.5, 200)
cat("## Against the default 1.5\n\nRatios of the RMSE and differences of the log density (x 100), paired; standard errors over problems in parentheses. constant: heteroskedastic = FALSE.\n")
for (part in c("choice", "confirm")) {
  table_of(part, paste0(part, ", 50 mean trees, 50 variance trees"), all_rows(50), base); truth_table(part, all_rows(50), base)
  table_of(part, paste0(part, ", 200 mean trees, 50 variance trees"), all_rows(200), base200); truth_table(part, all_rows(200), base200)
}
cat("\n## Against a constant variance\n")
for (part in c("choice", "confirm")) for (trees in c(50, 200)) table_of(part, paste0(part, ", ", trees, " mean trees"), all_rows(trees)[-1], pick(NA, trees))

cat("\n## Fewer variance trees (50 mean trees, both parts), against 1.5 with 50 variance trees\n")
for (vt in c(50, 20, 5)) table_of(c("choice", "confirm"), paste(vt, "variance trees"), all_rows(50, vt)[-1], base)
cat("\n| variance trees | sd: mean over all problems of the RMSE ratio to 1.5 with the same trees |", paste(VALUES, collapse = " | "), "|\n|", strrep("---|", 8), "\n", sep = "")
for (vt in c(50, 20, 5)) cat("|", vt, "| |", paste(vapply(VALUES, function(v) ratio(compare(pick(v, variance_trees = vt), pick(1.5, variance_trees = vt))$rmse), ""), collapse = " | "), "|\n")

cat("\n## The prior: the standard deviation of log s^2(x), and the central 95% of s(x) / sigma_0, by the number of variance trees (exact moments, and 200,000 draws)\n\n| variance_prior_sd | variance trees | sd | mean | 2.5% | 97.5% | exp(sd) |\n|---|---|---|---|---|---|---|\n")
set.seed(1)
for (d in VALUES) for (m in c(1, 5, 20, 50, 200)) {
  c0 <- m / d^2; total <- 0; for (t in seq_len(m)) total <- total + log(c0) - log(rgamma(2e5, c0 + 0.5))
  cat(sprintf("| %g | %d | %.3f | %.3f | %.2f | %.2f | %.2f |\n", d, m, sqrt(m * trigamma(c0 + 0.5)), m * (log(c0) - digamma(c0 + 0.5)), exp(quantile(total, 0.025) / 2), exp(quantile(total, 0.975) / 2), exp(d)))
}

cat("\n## Every problem: RMSE ratio to 1.5, and log density less that of 1.5 (50 mean trees)\n\n| part | group | problem | n | p |", paste("constant |", paste(VALUES[VALUES != 1.5], collapse = " | ")), "| constant |",
  paste(VALUES[VALUES != 1.5], collapse = " | "), "|\n|", strrep("---|", 17), "\n", sep = "")
rows <- lapply(all_rows(50)[paste(c("constant", paste("sd", VALUES[VALUES != 1.5])))], compare, base)
for (i in seq_len(nrow(info))) {
  at <- match(info$id[i], rows[[1]]$id)
  # the standard error over the replicates of the problem, for the value 0.75 only, is in the records
  cat("|", info$part[i], "|", info$group[i], "|", info$id[i], "|", info$n[i], "|", info$p[i], "|", paste(vapply(rows, function(m) sprintf("%.3f", exp(m$rmse[at])), ""), collapse = " | "), "|",
    paste(vapply(rows, function(m) sprintf("%.1f", m$ln[at]), ""), collapse = " | "), "|\n")
}

cat("\n## The rule\n\n")
judge <- function(v, part, trees, step) {
  m <- compare(pick(v, trees), pick(1.5, trees)); m <- m[m$part == part, ]; real <- m$group == "real"; noisy <- m$group %in% c("varying", "local noise"); s <- m[!real, ]
  benefit <- switch(step, choice = mean(m$rmse) <= log(0.99) && mean(m$rmse) < -2 * se(m$rmse), confirm = mean(m$rmse) < -2 * se(m$rmse), trees = mean(m$rmse) <= 0)
  g1 <- mean(m$ln) >= -1 && mean(m$ln[real]) >= -1
  g2 <- mean(m$less[noisy]) <= 1 && max(m$less[noisy]) <= 3
  g3 <- mean(s$cover_f) >= -1 && !any(s$cover_f < -3 & s$cover_f_a < 90)
  g4 <- max(m$rmse) <= log(1.03)
  said <- function(x) if (x) "holds" else "FAILS"
  cat(sprintf("%s, %d mean trees, sd %g: benefit %s [%s]; G1 %s [all %s, real %s]", part, trees, v, said(benefit), ratio(m$rmse), said(g1), show(m$ln), show(m$ln[real])))
  if (step != "trees") cat(sprintf("; G2 %s [%+.2f, worst %+.2f %s]; G3 %s [%+.2f, worst %+.2f %s]; G4 %s [%.3f %s]", said(g2), mean(m$less[noisy]), max(m$less[noisy]), m$id[noisy][which.max(m$less[noisy])], said(g3),
    mean(s$cover_f), min(s$cover_f), s$id[which.min(s$cover_f)], said(g4), exp(max(m$rmse)), m$id[which.max(m$rmse)]))
  cat("\n")
  c(passes = if (step == "trees") benefit && g1 else benefit && g1 && g2 && g3 && g4, rmse = mean(m$rmse))
}
others <- VALUES[VALUES != 1.5]
first <- sapply(others, judge, part = "choice", trees = 50, step = "choice")
candidates <- others[first["passes", ] == 1]
cat("\n(for information, the other part and 200 trees at every value)\n"); for (v in others) { judge(v, "confirm", 50, "confirm"); judge(v, "confirm", 200, "trees") }
if (!length(candidates)) {
  cat("\nRECOMMENDATION: no value is a candidate on the first part: 1.5 stays\n")
} else {
  v <- candidates[which.min(first["rmse", first["passes", ] == 1])]
  cat("\nStep 1 chooses", v, "\n")
  second <- judge(v, "confirm", 50, "confirm")[["passes"]] == 1; third <- judge(v, "confirm", 200, "trees")[["passes"]] == 1
  cat(sprintf("Step 2 %s, step 3 %s\nRECOMMENDATION: %s%s\n", if (second) "holds" else "FAILS", if (third) "holds" else "FAILS", if (second && third) v else "1.5 stays", if (complete) "" else " (THE RECORDS ARE INCOMPLETE)"))
}

cat("\n## Would cross-validating the value help?\n\nEvery replicate takes the value with the best out-of-fold score (5 folds, one chain, the values", paste(VALUES, collapse = ", "), "); against each fixed value on the same part.\n")
g <- r[r$cv, ]; by_key <- split(g, g$key)
chosen <- function(score, constant) { a <- do.call(rbind, lapply(by_key, function(h) { if (!constant) h <- h[h$variance_trees > 0, ]; h[which.max(if (score == "log density") h$cv_ln else -h$cv_rmse), ] })); a[order(a$key), ] }
cat("\n| part | chosen by | constant variance among the choices | against | RMSE ratio | log density | shares of ", paste(c("constant", VALUES), collapse = ", "), " in % |\n|", strrep("---|", 7), "\n", sep = "")
for (part in c("choice", "confirm")) for (score in c("log density", "RMSE")) for (constant in c(FALSE, TRUE)) {
  a <- chosen(score, constant); share <- 100 * prop.table(table(factor(ifelse(is.na(a$sd), "constant", a$sd), levels = c("constant", VALUES))[a$part == part]))
  for (v in c(NA, VALUES)) {
    m <- compare(a, pick(v)); m <- m[m$part == part, ]
    cat("|", part, "|", score, "|", if (constant) "yes" else "no", "|", if (is.na(v)) "constant" else v, "|", ratio(m$rmse), "|", show(m$ln), "|", paste(sprintf("%.0f", share), collapse = ", "), "|\n")
  }
}
cat(sprintf("\nseconds of a fit, one thread, mean: constant %.1f, sd 0.3 %.1f, sd 1.5 %.1f (50 mean trees)\n", mean(pick(NA)$secs), mean(pick(0.3)$secs), mean(pick(1.5)$secs)))
