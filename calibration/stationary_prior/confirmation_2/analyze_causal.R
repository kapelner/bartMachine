#!/usr/bin/env Rscript
# Part (c): coverage, bias, sampling variance and interval width of the individual effects at the 300 fixed units, per setting and arm.
# Usage: analyze_causal.R <out dir of causal_coverage.R> <results csv>
a <- commandArgs(trailingOnly = TRUE); options(width = 230)
d <- do.call(rbind, lapply(list.files(a[1], "[.]csv$", full.names = TRUE), read.csv))
rms <- function(v) sqrt(mean(v^2)); se <- function(v) sd(v) / sqrt(length(v))
one <- function(z) {
  z <- z[order(z$rep, z$unit), ]; R <- length(unique(z$rep)); m <- function(v) matrix(v, ncol = R)  # units x replicates
  t <- m(z$truth)[, 1]; est <- m(z$mean); b <- rowMeans(est) - t; samp <- apply(est, 1, sd); post <- sqrt(rowMeans(m(z$sd)^2))
  cov <- m(z$lo <= z$truth & z$truth <= z$hi); unb <- m(z$lo - rep(b, R) <= z$truth & z$truth <= z$hi - rep(b, R))
  td <- t - mean(t); dev <- m(z$mean - z$avg); cd <- m(z$dev_lo <= rep(td, R) & rep(td, R) <= z$dev_hi)
  avg <- m(z$avg)[1, ]; asd <- m(z$avg_sd)[1, ]; far <- if (sd(t) > 0) cut(rank(abs(td), ties.method = "first"), 3, labels = FALSE) else rep(1:3, length.out = length(t))
  data.frame(setting = z$setting[1], arm = z$arm[1], reps = R, coverage = mean(cov), coverage_se = se(colMeans(cov)), coverage_near = mean(cov[far == 1, ]), coverage_middle = mean(cov[far == 2, ]), coverage_far = mean(cov[far == 3, ]),
    rmse = rms(est - t), rmse_se = se(sqrt(colMeans((est - t)^2))), rms_bias = rms(b), sampling_sd = rms(samp), posterior_sd = rms(post), width = mean(z$hi - z$lo), coverage_without_bias = mean(unb),
    slope = if (sd(t) > 0) mean(apply(dev, 2, function(v) sum(v * td) / sum(td^2))) else NA, slope_se = if (sd(t) > 0) se(apply(dev, 2, function(v) sum(v * td) / sum(td^2))) else NA,
    deviation_coverage = mean(cd), deviation_posterior_sd = rms(z$dev_sd), deviation_rmse = rms(dev - td), average_bias = mean(avg - mean(t)), average_bias_se = se(avg - mean(t)), average_sampling_sd = sd(avg), average_posterior_sd = rms(asd),
    average_coverage = mean(abs(avg - mean(t)) <= 1.96 * asd), coverage_train = mean(m(z$cov_train)[1, ]), secs = mean(m(z$secs)[1, ]))
}
o <- do.call(rbind, by(d, list(d$arm, d$setting), one))
o <- o[order(match(o$setting, unique(o$setting)), match(o$arm, unique(d$arm))), ]
# paired with today's default on the same data sets
cv <- aggregate(cbind(cov = lo <= truth & truth <= hi, sq = (mean - truth)^2) ~ setting + arm + rep, d, mean); r <- cv[cv$arm == "base", c("setting", "rep", "cov", "sq")]; names(r)[3:4] <- c("cov0", "sq0"); cv <- merge(cv, r)
p <- do.call(rbind, by(cv, list(cv$arm, cv$setting), function(z) data.frame(setting = z$setting[1], arm = z$arm[1], coverage_minus_base = mean(z$cov - z$cov0), coverage_minus_base_se = se(z$cov - z$cov0),
  rmse_ratio = exp(mean(log(z$sq / z$sq0)) / 2), rmse_ratio_se = exp(mean(log(z$sq / z$sq0)) / 2) * se(log(z$sq / z$sq0)) / 2)))
k <- match(paste(o$setting, o$arm), paste(p$setting, p$arm)); o <- cbind(o, p[k, 3:6])
for (v in names(o)[-(1:3)]) o[[v]] <- signif(o[[v]], 4); write.csv(o, a[2], row.names = FALSE)
print(o[c("setting", "arm", "reps", "coverage", "coverage_se", "coverage_minus_base", "coverage_minus_base_se", "coverage_near", "coverage_far", "rmse_ratio", "rmse_ratio_se", "coverage_train")], row.names = FALSE)
print(o[c("setting", "arm", "rmse", "rms_bias", "sampling_sd", "posterior_sd", "coverage_without_bias", "slope", "slope_se", "deviation_coverage", "deviation_posterior_sd", "deviation_rmse", "average_bias", "average_bias_se", "average_sampling_sd", "average_posterior_sd", "average_coverage", "secs")], row.names = FALSE)
