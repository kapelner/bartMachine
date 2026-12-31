#!/usr/bin/env Rscript
# Tables and rules of the study of the collapsing noise estimate. Usage: analyze.R <directory of the .rds files of study.R> <replicates planned>
#
# WORDS. A held-out row has COLLAPSED if s(x) < sd(y) / 1000 in more than half of the draws, a fit if at least 1% of its rows have; a problem COLLAPSES if at least 20% of its
# replicates have with the default settings. A row has NO DENSITY if its predictive density times sd(y) is below exp(-20), that of a normal more than 6 sds away.
# CELL score: 100 x the mean log of the predictive probability of being within 0.05 sd(y) of the response, at least 0.001: bounded on both sides, unlike the log density.
# Means over replicates, then over problems, with standard errors over problems; ratios are geometric means.
#
# THE RULES, fixed before any result of this study was seen (2026-12-30). They only recommend: the maintainer decides.
# R1, harm. On the problems that collapse, the default against the constant variance: the CRPS is higher by at least 1%, or the RMSE by at least 2%, or the coverage of 95%
#    intervals is below 93%, each by more than two standard errors. If none holds, a collapse costs the log density of single rows only.
# R2, a change of the model (in this order: sd1, sd0.75, trees5, floor0.01, floor0.03, floor0.1) is recommended if R1 finds harm or the default leaves at least 0.5% of the
#    rows of the collapsing problems without density, and if it
#    a. cuts the share of rows without density on the collapsing problems by at least 90%, or to at most 0.02%;
#    b. has there a CRPS at most 0.5% higher and a cell score at most 2 lower than the default;
#    c. has on the other problems a CRPS at most 0.2% higher on average, a log density lower by at most 0.3 in the median problem, coverage at most 0.5 points farther from 95,
#       and on no single one of them (cont_tiny included) a CRPS higher by more than 2% and two standard errors.
# R3, a warning is recommended if the smallest false-alarm rate among the thresholds 5, 10, 20, 30, 50% of the share of the most frequent response that catch at least 80% of
#    the collapsed fits of the simulations belongs to a threshold that on the REAL data catches at least 80% too and warns in at most 10% of the fits that did not collapse; and
#    if the model it would point to (ordinal for 3 to 10 values, else count for whole numbers, else hurdle) has on the warned problems a CRPS not higher by more than 1% on average.
# R4, else: document it, or do nothing if fewer than 2 of the real data sets collapse.
args <- commandArgs(TRUE)
files <- list.files(args[1], "\\.rds$", full.names = TRUE, recursive = TRUE); stopifnot(!anyDuplicated(basename(files)))
r <- do.call(rbind, lapply(files, readRDS)); reps <- as.integer(args[2])
units <- unique(r[c("id", "rep", "planned")])
cat(sprintf("%d replicates of %d problems (planned %d of 80), commits %s; fits %d of %d planned; fits with a non-finite f, s or log density %d, without a finite CRPS or RMSE %d\n", nrow(units), length(unique(r$id)),
  80 * reps, paste(unique(substr(r$sha, 1, 8)), collapse = " "), nrow(r), sum(units$planned), sum(r$nonfinite > 0), sum(!is.finite(r$crps) | !is.finite(r$rmse))))
cat("problems with fewer replicates:", paste(names(which(table(units$id) < reps)), collapse = " "), "\n")
se <- function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))
show <- function(x, digits = 2) if (sum(!is.na(x)) == 0) "" else sprintf("%.*f (%.*f)", digits, mean(x, na.rm = TRUE), digits, se(x))
row <- function(...) cat("|", paste(c(...), collapse = " | "), "|\n"); header <- function(...) { row(...); cat("|", strrep("---|", length(c(...))), "\n", sep = "") }
key <- paste(r$id, r$rep); base <- r[r$name == "default", ]; rownames(base) <- paste(base$id, base$rep)
r$collapsed <- r$low_rows >= 1; base$collapsed <- base$low_rows >= 1
per <- tapply(base$collapsed, base$id, mean); collapsing <- names(per)[per >= 0.2]; others <- setdiff(names(per), collapsing)
# per problem: the mean over replicates of a column, or of its difference to (log ratio to) another setting in the same replicate
value <- function(name, column, ids) { q <- r[r$name == name & r$id %in% ids, ]; tapply(q[[column]], q$id, mean) }
versus <- function(name, column, ids, to = "default", log = FALSE, fun = mean) { a <- r[r$name == name & r$id %in% ids, ]; b <- r[r$name == to, ]; v <- b[[column]][match(paste(a$id, a$rep), paste(b$id, b$rep))]
  x <- if (log) log(a[[column]] / v) else a[[column]] - v; tapply(x, a$id, fun) }
ratio <- function(x) sprintf("%.3f (%.3f)", exp(mean(x, na.rm = TRUE)), exp(mean(x, na.rm = TRUE)) * se(x))
all <- names(per); real <- all[startsWith(all, "real")]; sim <- setdiff(all, real); nine <- intersect(c("constant", "default", "sd1", "sd0.75", "trees5", "floor0.01", "floor0.03", "floor0.1", "long"), r$name)

cat("\n## Every problem, default settings (long: burn-in 2500)\n\n")
header("problem", "n", "most frequent response, %", "different", "fits collapsed, %", "long", "rows collapsed, %", "long", "at a tie, %", "rows without density, %", "long", "constant", "chains: least, most % of draws x rows", "min s / sd(y)",
  "CRPS / constant", "RMSE / constant", "coverage", "constant")
for (i in c(sim, real)) { v <- function(name, column) value(name, column, i); p <- function(x, d = 2) sprintf("%.*f", d, x)
  row(i, v("default", "n"), p(100 * v("default", "top_share"), 1), round(v("default", "distinct")), p(100 * per[[i]], 0), p(100 * v("long", "collapsed"), 0), p(v("default", "low_rows")), p(v("long", "low_rows")),
    p(100 * mean(r$at_tie[r$name == "default" & r$id == i], na.rm = TRUE), 0), p(v("default", "none"), 3), p(v("long", "none"), 3), p(v("constant", "none"), 3), paste(p(v("default", "low_least"), 1), p(v("default", "low_most"), 1)), sprintf("%.1e", v("default", "min_s")),
    ratio(versus("default", "crps", i, "constant", TRUE, function(x) mean(x))), sprintf("%.3f", exp(versus("default", "rmse", i, "constant", TRUE))), p(v("default", "cover"), 1), p(v("constant", "cover"), 1)) }

sets <- list("collapsing" = collapsing, "collapsing, simulated" = intersect(collapsing, sim), "collapsing, real" = intersect(collapsing, real), "others" = others, "others, real" = intersect(others, real))
for (s in names(sets)) if (length(ids <- sets[[s]]) > 1) {
  cat(sprintf("\n## Problems: %s (%d)\n\n", s, length(ids)))
  header("setting", "problems", "rows collapsed, %", "rows without density, %", "CRPS / default", "RMSE / default", "cell score - default", "log density x 100 - default: median problem", "coverage", "width / default", "time / default")
  for (a in unique(r$name[order(match(r$name, c(nine, "count", "hurdle", "ordinal")))])) { x <- versus(a, "crps", ids, log = TRUE); if (length(x)) row(a, length(x), show(value(a, "low_rows", ids)), show(value(a, "none", ids), 3), ratio(x), ratio(versus(a, "rmse", ids, log = TRUE)),
    show(versus(a, "cell", ids)), sprintf("%.2f", median(versus(a, "ln", ids))), show(value(a, "cover", ids), 1), ratio(versus(a, "width", ids, log = TRUE)), sprintf("%.2f", exp(mean(versus(a, "secs", ids, log = TRUE))))) }
}

cat("\n## R1\n"); harm <- FALSE
if (length(collapsing) > 1) { c1 <- versus("default", "crps", collapsing, "constant", TRUE); c2 <- versus("default", "rmse", collapsing, "constant", TRUE); c3 <- value("default", "cover", collapsing)
  h <- c(crps = mean(c1) - 2 * se(c1) > 0 && mean(c1) >= log(1.01), rmse = mean(c2) - 2 * se(c2) > 0 && mean(c2) >= log(1.02), coverage = mean(c3) + 2 * se(c3) < 93); harm <- any(h)
  cat("CRPS / constant", ratio(c1), "; RMSE / constant", ratio(c2), "; coverage", show(c3), "; harm:", paste(names(h), h), "\n") }
none <- mean(value("default", "none", collapsing)); cat(sprintf("rows of the collapsing problems without density: %.3f%%; R2 applies: %s\n", none, harm || none >= 0.5))
cat("\n## R2\n\n"); header("setting", "a", "b", "c", "worst single problem of the others: CRPS", "passes")
for (a in c("sd1", "sd0.75", "trees5", "floor0.01", "floor0.03", "floor0.1")) { left <- mean(value(a, "none", collapsing)); x <- versus(a, "crps", collapsing, log = TRUE); w <- versus(a, "cell", collapsing); y <- versus(a, "crps", others, log = TRUE)
  off <- mean(abs(value(a, "cover", others) - 95) - abs(value("default", "cover", others) - 95)); ln <- median(versus(a, "ln", others)); e <- versus(a, "crps", others, log = TRUE, fun = se); bad <- y > log(1.02) & y > 2 * e
  A <- left <= 0.1 * none || left <= 0.02; B <- mean(x) <= log(1.005) && mean(w) >= -2; C <- mean(y) <= log(1.002) && ln >= -0.3 && off <= 0.5 && !any(bad, na.rm = TRUE)
  row(a, sprintf("%s: %.3f%% left", A, left), sprintf("%s: %.4f, %.2f", B, exp(mean(x)), mean(w)), sprintf("%s: %.4f, %.2f, %.2f, bad: %s", C, exp(mean(y)), ln, off, paste(names(y)[which(bad)], collapse = " ")), sprintf("%s %.3f", names(which.max(y)), exp(max(y))), A && B && C) }
cat("\n## R3: a warning at a share of the most frequent response\n\n"); header("threshold", "simulations: caught", "false alarms", "real: caught", "false alarms", "real, burn-in 2500: caught", "false alarms", "real data sets warned")
long <- r[r$name == "long", ]
rates <- function(q, t) c(sum(q$collapsed & q$top_share >= t), sum(q$collapsed), sum(!q$collapsed & q$top_share >= t), sum(!q$collapsed)); txt <- function(v) c(sprintf("%d of %d", v[1], v[2]), sprintf("%d of %d (%.0f%%)", v[3], v[4], 100 * v[3] / v[4]))
s_of <- function(q) q[q$kind == "sim", ]; r_of <- function(q) q[q$kind == "real", ]
for (t in c(5, 10, 20, 30, 50) / 100) row(paste0(100 * t, "%"), txt(rates(s_of(base), t)), txt(rates(r_of(base), t)), txt(rates(r_of(long), t)), paste(unique(base$id[base$kind == "real" & base$top_share >= t]), collapse = " "))
cat("\nThe better suited model where it applies, all problems with at least 5%, CRPS / default (standard error over replicates), cell score less the default's\n\n"); header("problem", "model", "CRPS / default", "CRPS / constant", "cell score", "coverage")
for (i in unique(base$id[base$top_share >= 0.05])) for (a in c("ordinal", "count", "hurdle")) if (any(r$id == i & r$name == a)) { x <- versus(a, "crps", i, log = TRUE, fun = c)[[1]]  # by replicate: a model may apply to some only
  row(i, a, sprintf("%.3f (%.3f)", exp(mean(x)), se(x)), sprintf("%.3f", exp(versus(a, "crps", i, "constant", TRUE))), sprintf("%.1f", versus(a, "cell", i)), sprintf("%.1f", value(a, "cover", i))) }
