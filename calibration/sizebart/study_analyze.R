#!/usr/bin/env Rscript
# The analysis of RULE-4.md. Usage: study_analyze.R <folder with the csv files of study.R> [compact output file, .rds]
args <- commandArgs(TRUE); files <- list.files(args[1], "__[0-9]+[.]csv$", full.names = TRUE, recursive = TRUE)
d <- do.call(rbind, lapply(files, read.csv)); if (length(args) > 1) { o <- d; o$value <- signif(o$value, 6); for (v in intersect(c("data", "arm", "metric"), names(o))) o[[v]] <- factor(o[[v]]); saveRDS(o, args[2], compress = "xz") }
f <- d[d$metric == "failed", ]; bad <- d[!is.finite(d$value), ]; folds <- sum(f$arm %in% c("t50", "t200") & f$value == 0) * 5
cat(length(files), "units,", length(unique(d$data)), "data sets,", nrow(f), "fits and", folds, "fits of folds; failed", sum(f$value), "; non-finite values", nrow(bad), "\n"); if (nrow(bad)) print(table(bad$data, bad$metric))
real <- function(x) startsWith(x, "ctr23"); se <- function(x) sd(x) / sqrt(length(x))
val <- function(metric) { q <- d[d$metric == metric, ]; tapply(q$value, list(paste(q$data, q$rep, sep = "__"), q$arm), mean) }
E <- log(val("error")); cve <- val("cv_error"); pick <- ifelse(cve[rownames(E), "t50"] <= cve[rownames(E), "t200"], "t50", "t200"); ds <- sub("__.*", "", rownames(E))
with_cv <- function(m) cbind(m, cv = m[cbind(seq_len(nrow(m)), match(pick[rownames(m)], colnames(m)))])
E <- with_cv(E); get <- function(metric, log = FALSE) { m <- with_cv(val(metric)); m <- m[intersect(rownames(E), rownames(m)), ]; if (log) log(m) else m }
cpu <- get("cpu"); cv_cpu <- val("cv_cpu")[rownames(cpu), c("t50", "t200")]; cpu[, "cv"] <- cpu[, "cv"] + rowSums(cv_cpu)
by <- function(x) tapply(x, sub("__.*", "", names(x)), mean); dif <- function(m, a, b) by(setNames(m[, a] - m[, b], rownames(m)))
arms <- c("t50", "t100", "t200", "cv", "size", "t50_long", "t200_long", "size_long")
pc <- get("pi_cover"); ps <- get("pi_score", TRUE); cc <- get("ci_cover"); cs <- get("ci_score", TRUE); L <- log(cpu)
for (grp in c("REAL", "SIMULATED")) { in_grp <- function(x) x[real(names(x)) == (grp == "REAL")]
  cat("\n====", grp, "\n"); for (a in arms) { b <- if (endsWith(a, "long")) "t200_long" else "t200"; e <- in_grp(dif(E, a, b)); z <- in_grp(dif(E, a, "t50")); t <- in_grp(dif(L, a, b))
    cat(sprintf("%-10s error to 200 trees of its burn-in %+6.2f%% (%.2f)  to t50 %+6.2f%% (%.2f)  CPU to 200 %5.2f  y: covered %.3f score %+5.1f%%", a, 100 * mean(e), 100 * se(e), 100 * mean(z), 100 * se(z), exp(mean(t)), mean(in_grp(by(pc[, a]))), 100 * mean(in_grp(dif(ps, a, b)))),
      if (grp != "REAL") sprintf("  f: covered %.3f score %+5.1f%%", mean(by(cc[, a])), 100 * mean(dif(cs, a, b))), "\n") } }
cat("\n==== the rule\n")
for (a in c("size", "size_long")) { l <- if (a == "size") "" else "_long"; ref <- paste0("t200", l); fixed <- if (a == "size") c("t50", "t100", "t200") else c("t50_long", "t200_long")
  e <- dif(E, a, ref); R <- real(names(e)); c1 <- vapply(list(e[R], e[!R]), function(x) mean(x) + 2 * se(x) <= 0.01, NA)
  c2 <- vapply(list(TRUE, FALSE), function(g) { s <- real(names(e)) == g; !any(vapply(fixed, function(b) mean(dif(L, b, a)[s]) <= 0 && mean(dif(E, b, a)[s]) < 0, NA)) }, NA)
  t <- exp(mean(dif(L, a, ref))); c3 <- t <= 0.5 || mean(e[R]) < -2 * se(e[R])
  c4 <- c(y = mean(by(pc[, a]) - by(pc[, ref])) >= -0.01, f = mean(by(cc[, a]) - by(cc[, ref])) >= -0.01, score_y = mean(dif(ps, a, ref)) <= 0.01, score_f = mean(dif(cs, a, ref)) <= 0.01)
  s1 <- tapply(E[, a] - E[, ref], ds, sd); n1 <- table(ds); s1 <- s1 * sqrt(1 / as.numeric(n1[names(s1)]) + ifelse(real(names(s1)), 0.25, 0)); lose <- names(e)[e > 0.05 & e > 2 * s1[names(e)]]
  cat(sprintf("%-10s 1 as accurate as 200: real %s, simulated %s | 2 beats cheaper sizes: real %s, simulated %s | 3 time %.2f of 200: %s | 4 %s | 5 losers %d: %s (%s)\n", a, c1[1], c1[2], c2[1], c2[2], t, c3, paste(names(c4), c4, collapse = ", "), length(lose), length(lose) <= 2, paste(lose, collapse = " "))) }
cat("\n==== M\n"); for (a in c("size", "size_long")) { m <- val("M")[, a]; r <- val("M_rhat")[, a]; es <- val("M_ess")[, a]; cat(sprintf("%-10s mean M: median over fits %.0f (%.0f to %.0f); above 180 in %.0f%%; R-hat median %.2f, below 1.05 in %.0f%%, below 1.1 in %.0f%%; effective draws of 1000: median %.0f\n", a, median(m), min(m), max(m), 100 * mean(m > 180), median(r, na.rm = TRUE), 100 * mean(r < 1.05, na.rm = TRUE), 100 * mean(r < 1.1, na.rm = TRUE), median(es)))
  cat("  accepted:", paste(vapply(c("stump_birth", "stump_death", "partner_birth", "partner_death", "graft_birth", "graft_death"), function(q) sprintf("%s %.3f", q, mean(val(paste0("accepted_", q))[, a], na.rm = TRUE)), ""), collapse = ", "), "\n") }
cat("\n==== by data set: error in % to 200 trees of the same burn-in (SE over replicates), mean M\n"); M <- by(val("M")[, "size"]); Ml <- by(val("M")[, "size_long"]); e <- sapply(c("t50", "t100", "cv", "size"), function(a) dif(E, a, "t200")); el <- dif(E, "size_long", "t200_long")
for (n in rownames(e)) cat(sprintf("%-15s", n), sprintf("%s %+6.1f ", colnames(e), 100 * e[n, ]), sprintf(" long %+6.1f  M %.0f, long %.0f", 100 * el[n], M[n], Ml[n]), "\n")
