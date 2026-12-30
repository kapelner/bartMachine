#!/usr/bin/env Rscript
# Looked at after the results: explanations, not part of the rules. Usage: after.R <directory of the .rds files>
r <- do.call(rbind, lapply(list.files(commandArgs(TRUE)[1], "\\.rds$", full.names = TRUE, recursive = TRUE), readRDS)); k <- paste(r$id, r$rep)
of <- function(name, column) { q <- r[r$name == name, ]; q[[column]][match(k, paste(q$id, q$rep))] }
r$wide <- r$width / of("constant", "width"); r$worse <- r$crps / of("constant", "crps"); se <- function(x) sd(x) / sqrt(length(x))
hetero <- c("default", "long", "sd1", "sd0.75", "trees5", "floor0.01", "floor0.03", "floor0.1")
cat("## Fits whose 95% intervals are on average more than 5 times as wide as the constant model's, or whose CRPS is more than twice its CRPS\n\n")
for (a in hetero) { q <- r[r$name == a & (r$wide > 5 | r$worse > 2), ]; cat(a, ":", nrow(q), "of", sum(r$name == a), "; real data", sum(q$kind == "real"), "of", sum(r$name == a & r$kind == "real"),
  "; largest mean width / sd(y)", sprintf("%.2g", max(r$width[r$name == a])), "real", sprintf("%.2g", max(r$width[r$name == a & r$kind == "real"])), "\n") }
cat("\n## Problems, medians over the 20 replicates\n\n| problem | setting | CRPS / constant | RMSE / constant (geometric mean, se) | mean width / constant | rows without density, % | such rows with a draw of s < sd(y) / 1000, % | coverage |\n|---|---|---|---|---|---|---|---|\n")
for (i in c("real-ctr23_solar_flare", "real-r_wine_red", "real-ctr23_auction_verification", "sim-count_low-1000", "sim-region30-1000", "sim-region60-250", "sim-region60-1000", "sim-tobit60-1000", "sim-tobit90-1000", "sim-zero80-1000", "sim-zero95-1000"))
  for (a in hetero) { q <- r[r$id == i & r$name == a, ]; x <- log(q$rmse / of("constant", "rmse")[r$id == i & r$name == a]); cat(sprintf("| %s | %s | %.3f | %.3f (%.3f) | %.3g | %.3f | %.0f | %.1f |\n", i, a, median(q$worse), exp(mean(x)), exp(mean(x)) * se(x), median(q$wide), mean(q$none), 100 * mean(q$none_low, na.rm = TRUE), mean(q$cover))) }
cat("\n## The most frequent response's share and collapsed fits, default (long)\n\n")
d <- r[r$name == "default", ]; l <- r[r$name == "long", ]
for (kind in c("sim", "real")) for (b in list(c(0, .05), c(.05, .2), c(.2, .4), c(.4, .55), c(.55, .75), c(.75, 1.01))) { i <- d$kind == kind & d$top_share >= b[1] & d$top_share < b[2]; j <- l$kind == kind & l$top_share >= b[1] & l$top_share < b[2]
  if (any(i)) cat(sprintf("%s, %.0f to %.0f%%: %d fits of %d problems, collapsed %.0f%% (%.0f%%)\n", kind, 100 * b[1], 100 * min(b[2], 1), sum(i), length(unique(d$id[i])), 100 * mean(d$low_rows[i] >= 1), 100 * mean(l$low_rows[j] >= 1))) }
e <- r[r$id == "real-ctr23_auction_verification" & r$name %in% c("default", "long"), ]
cat("\nauction_verification, smallest s / sd(y):", tapply(e$min_s, e$name, function(v) paste(signif(range(v), 2), collapse = " to ")), "(default, long); median log density x 100 of a row less the constant model's:",
  round(mean((r$ln_median - of("constant", "ln_median"))[r$id == e$id[1] & r$name == "default"])), "\n")
