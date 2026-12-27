#!/usr/bin/env Rscript
# Usage: Rscript calibration/sample_k/analyze.R <directory of run.R>. Ratios of held-out errors to k = 2 with the same number of trees (for the cross-validated arms: to cross-validation),
# the geometric mean over problems of the mean over replicates, with a 95% interval over problems.
d <- do.call(rbind, lapply(list.files(commandArgs(TRUE)[1], "rds$", full.names = TRUE), readRDS))
d$source <- ifelse(grepl("^sim", d$problem), "simulated", "real")
ratio <- function(a, b, what = "error") { # rows of a over rows of b, by problem
  m <- merge(aggregate(a[[what]], a["problem"], mean), aggregate(b[[what]], b["problem"], mean), by = "problem"); l <- log(m$x.x / m$x.y); n <- length(l)
  se <- sd(l) / sqrt(n); sprintf("%.3f (%.3f-%.3f), better on %d of %d, worst %.2f", exp(mean(l)), exp(mean(l) - qt(.975, n - 1) * se), exp(mean(l) + qt(.975, n - 1) * se), sum(l < 0), n, exp(max(l)))
}
for (type in unique(d$type)) for (src in c("real", "simulated")) { e <- d[d$type == type & d$source == src, ]; cat("\n", type, src, "\n")
  for (m in c(50, 200)) for (arm in c("sampled", "sampled, prior centred on k = 2")) cat(sprintf("  %-34s %3d trees: %s\n", arm, m, ratio(e[e$arm == arm & e$m == m, ], e[e$arm == "k = 2" & e$m == m, ])))
  cv <- e[e$arm == "cross-validated", ]
  for (m in c(50, 200)) cat(sprintf("  %-34s %3d trees, to cross-validation: %s; time %s\n", "sampled", m, ratio(e[e$arm == "sampled" & e$m == m, ], cv), sub(" .*", "", ratio(e[e$arm == "sampled" & e$m == m, ], cv, "time"))))
  cat(sprintf("  sampled, the rest cross-validated, to cross-validation: %s; time %s\n", ratio(e[e$arm == "sampled, the rest cross-validated", ], cv), sub(" .*", "", ratio(e[e$arm == "sampled, the rest cross-validated", ], cv, "time")))) }
cat("\nCoverage of 95% intervals: f (simulations), y (regression), and k\n"); d$arm <- sub("sampled, prior centred on k = 2", "centred", d$arm)
print(aggregate(cbind(cover_f, width_f, k) ~ arm + m + type, d[d$source == "simulated" & d$arm %in% c("k = 2", "sampled", "centred"), ], mean), digits = 3)
print(aggregate(cover_y ~ arm + m + source, d[d$type == "regression" & d$arm %in% c("k = 2", "sampled", "centred"), ], mean), digits = 3)
