#!/usr/bin/env Rscript
# Real regression at burn-in 250 with the 3 planned folds, with all 10 and with the 7 added ones alone (README, "Extra folds"): ratio of the test RMSE to today's default.
# The estimator is that of analyze_confirm.R: mean log ratio per data set, averaged per source, SE between sources. Usage: extra_folds.R <confirm_folds10 dir> <results csv>
args <- commandArgs(trailingOnly = TRUE)
d <- do.call(rbind, lapply(list.files(args[1], "[.]csv$", full.names = TRUE, recursive = TRUE), read.csv))
d <- d[!grepl("^c_", d$setting) & d$metric %in% c("rmse_y", "cov_pi", "iscore_pi"), ]
ref <- d[d$arm == "base", c("setting", "rep", "metric", "value")]; names(ref)[4] <- "ref"
d <- merge(d[d$arm != "base", ], ref); d$l <- ifelse(d$metric == "cov_pi", d$value - d$ref, log(d$value / d$ref))
d$src <- sub("_(MCAR|MAR|MNAR_self|MNAR_y)$", "", d$setting)
out <- NULL
for (m in c("rmse_y", "iscore_pi", "cov_pi")) for (a in unique(d$arm)) for (f in c("planned 1-3", "all 1-10", "added 4-10")) {
  x <- d[d$metric == m & d$arm == a & d$rep %in% switch(f, "planned 1-3" = 1:3, "all 1-10" = 1:10, "added 4-10" = 4:10), ]
  cell <- aggregate(l ~ setting + src, x, mean); v <- tapply(cell$l, cell$src, mean); e <- mean(v); se <- sd(v) / sqrt(length(v)); g <- if (m == "cov_pi") identity else exp
  out <- rbind(out, data.frame(metric = m, arm = a, folds = f, estimate = g(e), se = se * (if (m == "cov_pi") 1 else exp(e)), upper95 = g(e + 1.96 * se), median = g(median(v)),
    sources = length(v), worst = g(if (m == "cov_pi") min(v) else max(v)), worst_source = names(v)[if (m == "cov_pi") which.min(v) else which.max(v)]))
}
for (i in c("estimate", "se", "upper95", "median", "worst")) out[[i]] <- round(out[[i]], 4)
write.csv(out, args[2], row.names = FALSE); options(width = 170); print(out, row.names = FALSE)
