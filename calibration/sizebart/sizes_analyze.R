#!/usr/bin/env Rscript
# The analysis of RULE-1.md. Usage: sizes_analyze.R <folder with the csv files of sizes.R> [compact output file, .rds]
args <- commandArgs(TRUE); files <- list.files(args[1], "__[0-9]+[.]csv$", full.names = TRUE, recursive = TRUE)
d <- do.call(rbind, lapply(files, read.csv)); if (length(args) > 1) { o <- d; o$value <- signif(o$value, 6); for (v in intersect(c("data", "arm", "metric"), names(o))) o[[v]] <- factor(o[[v]]); saveRDS(o, args[2], compress = "xz") }
fails <- d[d$metric == "failed", ]; bad <- d[!is.finite(d$value), ]
cat(length(files), "units,", length(unique(d$data)), "data sets,", nrow(fails), "sizes fitted (", nrow(fails) * 6, "fits ), failed", sum(fails$value), ", non-finite values", nrow(bad), "\n"); if (nrow(bad)) print(unique(bad[c("data", "size", "metric")]))
stopifnot(!any(duplicated(d[c("data", "rep", "size", "metric")])))
w <- reshape(d[c("data", "rep", "n", "p", "size", "metric", "value")], idvar = c("data", "rep", "n", "p", "size"), timevar = "metric", direction = "wide"); names(w) <- sub("^value[.]", "", names(w))
sizes <- sort(unique(w$size)); real <- function(x) startsWith(x, "ctr23"); se <- function(x) sd(x) / sqrt(length(x))
arms <- c(paste("always", setdiff(sizes, 50)), "CV over 50, 200", "CV over all", "best in hindsight (upper bound)", "fair hindsight")
rows <- do.call(rbind, lapply(split(w, w$data), function(x) {
  M <- function(v) { m <- tapply(x[[v]], list(x$rep, x$size), mean); m[, as.character(sizes)] }
  E <- log(M("error")); C <- M("cv_error"); R <- nrow(E); b <- cbind(seq_len(R), match(50, sizes)); two <- match(c(50, 200), sizes)
  pick <- c(lapply(match(setdiff(sizes, 50), sizes), rep, R), list(two[apply(C[, two], 1, which.min)], apply(C, 1, which.min), apply(E, 1, which.min),
    vapply(seq_len(R), function(r) which.min(colMeans(E[-r, , drop = FALSE])), 0L)))
  at <- function(m, p) m[cbind(seq_len(R), p)]
  do.call(rbind, lapply(seq_along(arms), function(a) { p <- pick[[a]]; z <- at(E, p) - E[b]
    data.frame(data = x$data[1], arm = arms[a], diff = mean(z), se = sd(z) * sqrt(1 / R + if (real(x$data[1])) 0.25 else 0), size = mean(sizes[p]), pi_cover = mean(at(M("pi_cover"), p)), ci_cover = mean(at(M("ci_cover"), p)),
      pi_score = mean(log(at(M("pi_score"), p) / M("pi_score")[b])), ci_score = mean(log(at(M("ci_score"), p) / M("ci_score")[b])), cpu = sum(at(M("cpu"), p)),
      cv = sum(M("cv_cpu")[, if (a == 5) two else if (a == 6) seq_along(sizes) else integer(0)])) })) }))
show <- function(r, label) { cat("\n====", label, length(unique(r$data)), "data sets; log error ratio to always 50, in %\n")
  for (a in arms) { q <- r[r$arm == a, ]; cat(sprintf("%-32s %+6.2f (%.2f)  best %+6.1f worst %+6.1f  mean size %3.0f  y covered %.3f  f covered %.3f  interval score y %+5.1f%% f %+5.1f%%  CPU s %6.0f + CV %6.0f\n",
    a, 100 * mean(q$diff), 100 * se(q$diff), 100 * min(q$diff), 100 * max(q$diff), mean(q$size), mean(q$pi_cover), mean(q$ci_cover), 100 * mean(q$pi_score), 100 * mean(q$ci_score), sum(q$cpu), sum(q$cv))) }
  m <- w[w$size == 50 & w$data %in% r$data, ]; cat(sprintf("%-32s y covered %.3f  f covered %.3f  CPU s %.0f\n", "always 50", mean(tapply(m$pi_cover, m$data, mean)), mean(tapply(m$ci_cover, m$data, mean)), sum(m$cpu)))
  f <- r[r$arm == "fair hindsight", ]; big <- f$diff < log(0.95) & f$diff < -2 * f$se; cv <- r[r$arm == "CV over all", ]; ok <- function(q) mean(q$diff) <= log(0.99) && mean(q$diff) < -2 * se(q$diff)
  cat("condition 1 (fair hindsight):", ok(f), "\ncondition 2 (CV over all):", ok(cv), "\ncondition 3 (10% of the data sets gain 5%):", mean(big) >= 0.1, sprintf("(%d of %d)", sum(big), nrow(f)), if (any(big)) f$data[big], "\n") }
show(rows[real(rows$data), ], "REAL"); show(rows[!real(rows$data), ], "SIMULATED")
cat("\n==== by data set: log error ratio to 50 trees in % (SE) at each size; fair hindsight\n")
for (x in split(rows, rows$data)) cat(sprintf("%-15s", x$data[1]), sprintf("%3s: %+6.1f (%.1f) ", setdiff(sizes, 50), 100 * x$diff[1:4], 100 * x$se[1:4]), sprintf(" CV %+5.1f  fair %+5.1f (%.1f) size %.0f", 100 * x$diff[6], 100 * x$diff[8], 100 * x$se[8], x$size[8]), "\n")
