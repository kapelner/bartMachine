#!/usr/bin/env Rscript
# Part (a): the new real data against today's default at burn-in 250, and the rule of README.md. A source's value is the mean over its folds of the log
# ratio of the test RMSE (regression) or of the paired difference in score divided by the score of the constant prediction (classification); the estimate is the
# mean over the sources and its SE the standard deviation between sources / sqrt(sources). Usage: analyze_real.R <directory with the out dirs of confirm_real.R> <results dir>
a <- commandArgs(trailingOnly = TRUE); options(width = 200)
d <- do.call(rbind, lapply(list.files(a[1], "^new_.*[.]csv$", full.names = TRUE, recursive = TRUE), read.csv))
d$class <- startsWith(d$name, "new_c_")
ref <- d[d$arm == "base" & d$burn_in == 250, c("name", "fold", "metric", "value")]; names(ref)[4] <- "ref"
const <- ref[grepl("_const$", ref$metric), ]; const$metric <- sub("_const$", "", const$metric); const <- aggregate(ref ~ name + metric, const, mean); names(const)[3] <- "const"
d <- merge(d[!grepl("_const$", d$metric), ], ref); d <- merge(d, const, all.x = TRUE)
scores <- d$metric %in% c("brier", "log_loss"); diffs <- d$metric %in% c("cov_pi", "ece")
d$cmp <- ifelse(scores, (d$value - d$ref) / d$const, ifelse(diffs, d$value - d$ref, log(d$value / d$ref)))
d$ratio <- !scores & !diffs
s <- aggregate(cbind(value, cmp) ~ class + name + n + p + arm + burn_in + metric + ratio, d, mean)
s$se <- aggregate(cmp ~ class + name + n + p + arm + burn_in + metric + ratio, d, function(v) sd(v) / sqrt(length(v)))$cmp
s$folds <- aggregate(cmp ~ class + name + n + p + arm + burn_in + metric + ratio, d, length)$cmp
keep <- s$metric %in% c("rmse_y", "cov_pi", "iscore_pi", "width_pi", "sigsq", "brier", "log_loss", "secs")
o <- s[keep & !(s$arm == "base" & s$burn_in == 250 & !s$metric %in% c("rmse_y", "cov_pi", "brier", "log_loss", "secs")), ]
o$ratio_or_difference <- ifelse(o$ratio, exp(o$cmp), o$cmp); for (v in c("value", "ratio_or_difference", "se")) o[[v]] <- signif(o[[v]], 4); o$cmp <- o$ratio <- o$class <- NULL
write.csv(o[order(o$name, o$metric, o$arm, o$burn_in), ], file.path(a[2], "real_sources.csv"), row.names = FALSE)
pool <- do.call(rbind, by(s, list(s$metric, s$arm, s$burn_in, s$class), function(z) {
  e <- mean(z$cmp); se <- sd(z$cmp) / sqrt(nrow(z)); r <- z$ratio[1]; f <- if (r) exp else identity; bad <- if (z$metric[1] == "cov_pi") which.min(z$cmp) else which.max(z$cmp)
  data.frame(family = if (z$class[1]) "classification" else "regression", metric = z$metric[1], arm = z$arm[1], burn_in = z$burn_in[1], sources = nrow(z), folds = max(z$folds), mean_value = mean(z$value),
    estimate = f(e), se = if (r) se * exp(e) else se, upper95 = f(e + 1.96 * se), median = f(median(z$cmp)), worst = f(z$cmp[bad]), worst_source = z$name[bad],
    worse = sum(z$cmp > if (r) log(1.05) else 0.01), better = sum(z$cmp < if (r) log(0.95) else -0.01)) }))
pool <- pool[order(pool$family, pool$metric, pool$arm, pool$burn_in), ]
out <- pool; for (v in c("mean_value", "estimate", "se", "upper95", "median", "worst")) out[[v]] <- signif(out[[v]], 4)
write.csv(out, file.path(a[2], "real_families.csv"), row.names = FALSE); print(out, row.names = FALSE)
cat("\nRule\n")
for (i in which(pool$arm == "m200_a30" & pool$metric %in% c("rmse_y", "brier", "log_loss"))) { z <- pool[i, ]; lim <- if (z$metric == "rmse_y") 1.02 else 0.01
  cat(sprintf("%-15s %-9s burn-in %-6d %.4f (upper %.4f, limit %.2f) %s\n", z$family, z$metric, z$burn_in, z$estimate, z$upper95, lim, if (z$upper95 <= lim) "pass" else "FAIL")) }
for (i in which(pool$metric == "cov_pi" & pool$arm == "m200_a30")) cat(sprintf("coverage of prediction intervals, burn-in %d: %.4f, at least 0.93 %s\n", pool$burn_in[i], pool$mean_value[i], if (pool$mean_value[i] >= 0.93) "pass" else "FAIL"))
