#!/usr/bin/env Rscript
# Part (b): the candidate against today's default on the same replicates; how the numbers are read is in README.md. Usage: analyze_components.R <out dir of components.R> <results csv>
a <- commandArgs(trailingOnly = TRUE); options(width = 200)
d <- do.call(rbind, lapply(list.files(a[1], "[.]csv$", full.names = TRUE), read.csv))
d <- d[!grepl("ranger|^cpu_|^accuracy|^order_mad|^ref_mad|^share_censored|_mean_bartmachine$|ess_p", d$metric), ]
d$n[d$component == "bench-forestfires-hetero"] <- 466  # its folds train on 465 or 466 rows
key <- c("component", "setting", "n", "rep", "metric")
d <- merge(d[d$arm == "m200_a30", c(key, "value")], setNames(d[d$arm == "base", c(key, "value")], c(key, "today")))
d$ratio <- grepl("^(rmse|brier|log_loss|mae|cate_rmse|secs|seconds|ci_width|pi_width|width|ate_ci_width|prob_ci_width)", d$metric)
d$cmp <- ifelse(d$ratio, log(d$value / d$today), d$value - d$today)
g <- c("component", "setting", "n", "metric", "ratio")
o <- aggregate(cbind(today, value, cmp) ~ ., d[c(g, "today", "value", "cmp")], mean); s <- aggregate(cmp ~ ., d[c(g, "cmp")], function(v) c(sd(v) / sqrt(length(v)), length(v)))
o$se <- s$cmp[, 1]; o$reps <- s$cmp[, 2]; o$ratio_or_difference <- ifelse(o$ratio, exp(o$cmp), o$cmp); o$se <- ifelse(o$ratio, o$se * o$ratio_or_difference, o$se)
cover <- grepl("cover", o$metric) | grepl("^cov_", o$metric); main <- grepl("^(rmse|brier|log_loss|mae_p|cate_rmse)", o$metric)
o$reading <- ifelse(main & o$cmp > 0 & o$ratio_or_difference - 1 > 2 * o$se, "loses accuracy", ifelse(cover & o$value < 0.93 & -o$cmp > 2 * o$se, "loses coverage", ifelse(main & 1 - o$ratio_or_difference > 2 * o$se, "gains accuracy", "")))
o <- o[order(o$component, o$setting, o$n, o$metric), c("component", "setting", "n", "metric", "today", "value", "ratio_or_difference", "se", "reps", "reading")]; names(o)[6] <- "candidate"
for (v in c("today", "candidate", "ratio_or_difference", "se")) o[[v]] <- signif(o[[v]], 4); write.csv(o, a[2], row.names = FALSE)
print(o[main[order(o$component)] | TRUE, ][grepl("^(rmse|brier|cate_rmse|mae_p|secs|seconds)|cover|^cov_", o$metric) & !grepl("level_", o$metric), ], row.names = FALSE)
