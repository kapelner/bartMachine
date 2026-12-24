#!/usr/bin/env Rscript
# The README's screening rule: per arm and fit, the mean log ratio of its RMSE (of f, or of P(y = 1 | x)) to today's default at burn-in 250 over all functions
# and both n, with its SE over data sets (the cells are fixed). An arm is dropped if either fit is worse by more than 5% and by more than 2 SEs.
# Usage: first_look.R <screen dir> <results csv> [first replicate] [last replicate]
args <- commandArgs(trailingOnly = TRUE)
s <- do.call(rbind, lapply(list.files(args[1], "[.]csv$", full.names = TRUE), read.csv))
r <- if (length(args) > 3) as.integer(args[3:4]) else c(1, 5)
s <- s[s$metric %in% c("rmse_f", "rmse_p") & s$fit != "long_spread" & s$rep >= r[1] & s$rep <= r[2], ]
ref <- s[s$arm == "base" & s$fit == "short", c("sim", "setting", "n", "rep", "value")]; names(ref)[5] <- "ref"
s <- merge(s, ref); s$l <- log(s$value / s$ref)
g <- c("setting", "arm", "fit", "sim", "n")
x <- aggregate(l ~ ., s[c(g, "l")], function(v) c(mean(v), var(v) / length(v), length(v)))
pool <- function(z) data.frame(ratio = exp(mean(z$l[, 1])), se = exp(mean(z$l[, 1])) * sqrt(sum(z$l[, 2])) / nrow(z), log_ratio = mean(z$l[, 1]), log_se = sqrt(sum(z$l[, 2])) / nrow(z),
  data_sets = sum(z$l[, 3]), cells = nrow(z))
o <- do.call(rbind, by(x, x[c("fit", "arm", "setting")], function(z) cbind(z[1, 1:3], pool(z))))
o$worse <- o$ratio > 1.05 & o$log_ratio > 2 * o$log_se
o$dropped <- o$arm != "base" & paste(o$setting, o$arm) %in% paste(o$setting, o$arm)[o$worse]
w <- aggregate(ratio ~ setting + arm, o, max); names(w)[3] <- "larger_ratio"
o <- merge(o, w); o <- o[order(o$setting, o$larger_ratio, o$arm, o$fit), ]
i <- vapply(o, is.numeric, TRUE); o[i] <- lapply(o[i], signif, 4)
write.csv(o, args[2], row.names = FALSE); options(width = 160); print(o, row.names = FALSE)
