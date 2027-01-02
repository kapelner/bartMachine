#!/usr/bin/env Rscript
# The summary of long.R. Usage: long_analyze.R <folder with its csv files, or results/long.rds> [compact output file, .rds]
args <- commandArgs(TRUE); d <- if (endsWith(args[1], ".rds")) readRDS(args[1]) else do.call(rbind, lapply(list.files(args[1], "__[0-9]+[.]csv$", full.names = TRUE, recursive = TRUE), read.csv))
if (length(args) > 1) saveRDS(transform(d, value = signif(value, 6)), args[2], compress = "xz")
v <- function(m) { q <- d[d$metric == m, ]; tapply(q$value, list(paste(q$data, q$rep, sep = "__"), q$arm), mean) }
E <- log(v("error")); cat(nrow(E), "units,", sum(is.finite(E)), "fits,", sum(!is.finite(d$value)), "non-finite values\n"); ds <- sub("__.*", "", rownames(E)); m <- function(x) tapply(x, ds, mean)
se <- function(x) tapply(x, ds, function(z) sd(z) * sqrt(1 / length(z) + 0.25)); A <- v("M_first_half"); B <- v("M_second_half"); S <- v("M_chain_sd"); t <- log(v("cpu"))
for (n in unique(ds)) { cat(sprintf("%-13s error to 200 trees:", n)); for (a in c("t50", "from34", "from200")) cat(sprintf("  %s %+6.1f%% (%.1f)", a, 100 * m(E[, a] - E[, "t200"])[n], 100 * se(E[, a] - E[, "t200"])[n]))
  for (a in c("from34", "from200")) cat(sprintf(" | %s M %.0f then %.0f, SD between chains %.0f", a, m(A[, a])[n], m(B[, a])[n], m(S[, a])[n])); cat("\n") }
cat("mean over data sets of the log error ratio to 200 trees, %:", paste(c("t50", "from34", "from200"), vapply(c("t50", "from34", "from200"), function(a) sprintf("%+.1f (%.1f)", 100 * mean(m(E[, a] - E[, "t200"])), 100 * sd(m(E[, a] - E[, "t200"])) / sqrt(length(unique(ds)))), ""), collapse = ", "), "\n")
cat("CPU to 200 trees:", paste(c("t50", "from34", "from200"), vapply(c("t50", "from34", "from200"), function(a) sprintf("%.2f", exp(mean(t[, a] - t[, "t200"]))), ""), collapse = ", "), "\n")
