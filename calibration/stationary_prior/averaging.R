#!/usr/bin/env Rscript
# How much of the long chains' error is averaging error? On the data sets that have the third fit (as many draws of the same long chains, every 40th sweep):
# the RMSE of the long and of the spread-out fit against today's default at burn-in 250, and their ratio, pooled over the functions of one n, SEs over data sets.
# Usage: averaging.R <screen dir> <results csv>
args <- commandArgs(trailingOnly = TRUE)
s <- do.call(rbind, lapply(list.files(args[1], "[.]csv$", full.names = TRUE), read.csv)); s <- s[s$metric %in% c("rmse_f", "rmse_p"), ]
k <- c("setting", "n", "sim", "rep")
w <- function(arm, fit, nm) { x <- s[s$arm %in% arm & s$fit == fit, c(k, "arm", "value")]; names(x)[6] <- nm; x }
b <- w("base", "short", "ref"); b$arm <- NULL
d <- merge(merge(w(unique(s$arm), "long", "long"), w(unique(s$arm), "long_spread", "spread")), b)
d$long_vs_default <- log(d$long / d$ref); d$spread_vs_default <- log(d$spread / d$ref); d$averaging_error <- log(d$long / d$spread)
out <- NULL
for (g in split(d, d[c("arm", "n", "setting")], drop = TRUE)) {
  r <- g[1, c("setting", "n", "arm")]
  for (v in c("long_vs_default", "spread_vs_default", "averaging_error")) {
    a <- aggregate(g[[v]], g["sim"], function(z) c(mean(z), var(z) / length(z)))$x
    r[[v]] <- exp(mean(a[, 1])); r[[paste0(v, "_se")]] <- exp(mean(a[, 1])) * sqrt(sum(a[, 2])) / nrow(a)
  }
  out <- rbind(out, cbind(r, data_sets = nrow(g)))
}
i <- 4:9; out[i] <- round(out[i], 4); write.csv(out, args[2], row.names = FALSE); options(width = 180); print(out, row.names = FALSE)
