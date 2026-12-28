#!/usr/bin/env Rscript
# The tables of README.md from the output of study.R: Rscript analyze.R <out.rds>[,<more.rds>] [results.csv]
options(width = 220)
args <- commandArgs(trailingOnly = TRUE)
d <- do.call(rbind, lapply(strsplit(args[1], ",")[[1]], readRDS))
z <- qnorm(0.975)
cell <- interaction(d$row, d$quantile, d$n, d$noise, drop = TRUE)
d$sampling <- ave(d$f, cell, FUN = var)       # the true variance of the estimate at a row, over the replicates
d$bias <- ave(d$f - d$truth, cell)
by <- c("noise", "quantile", "n")

ends <- function(center, v) list(center - z * sqrt(pmax(v, 0)), center + z * sqrt(pmax(v, 0)), v)
intervals <- list(credible = list(d$lower, d$upper, d$post), ceiling = ends(d$f, d$sampling), "ceiling, no bias" = ends(d$f - d$bias, d$sampling))
for (how in c("bootstrap", "half")) for (b in c(25, 50, 100)) {
  g <- function(what) d[[paste(how, b, what, sep = "_")]]
  v <- pmax(g("between"), 0) + d$mc_f
  add <- list(raw = ends(d$f, g("raw")), se = ends(d$f, v), percentile = list(g("low"), g("high"), NA), basic = list(2 * d$f - g("high"), 2 * d$f - g("low"), NA),
    "se, bias corrected" = ends(2 * d$f - g("mean"), v), "se, larger" = ends(d$f, pmax(v, d$post)))
  names(add) <- paste0(how, " ", names(add), if (b < 100) paste0(" (", b, ")"))
  intervals <- c(intervals, add)
}
rows <- lapply(names(intervals), function(name) {
  lo <- intervals[[name]][[1]]; hi <- intervals[[name]][[2]]; v <- intervals[[name]][[3]]
  e <- data.frame(covered = lo <= d$truth & d$truth <= hi, width = hi - lo,
    score = hi - lo + 2 / 0.05 * (pmax(lo - d$truth, 0) + pmax(d$truth - hi, 0)), v = pmax(v, 0), sampling = d$sampling)
  per <- aggregate(e, d[c("replicate", by)], mean)
  a <- aggregate(per[c("covered", "width", "score", "v", "sampling")], per[by], mean)
  a$se <- aggregate(per$covered, per[by], function(x) sd(x) / sqrt(length(x)))$x
  a$ratio <- sqrt(a$v / a$sampling)             # of the root mean variances, 1 being right
  cbind(method = name, a[c(by, "covered", "se", "width", "score", "ratio")])
})
res <- do.call(rbind, rows)
res$cell <- paste0(substr(res$noise, 1, 1), " ", res$quantile, " ", res$n)
cat(length(unique(d$replicate)), "replicates\n")
for (what in c("covered", "se", "width", "score", "ratio")) {
  cat("\n", what, "\n"); print(round(tapply(res[[what]], list(factor(res$method, names(intervals)), res$cell), mean), if (what == "se") 3 else 2))
}
q <- sqrt(aggregate(cbind(sampling = d$sampling, bias = d$bias^2, noise_f = d$mc_f, credible = d$post, bootstrap_between = d$bootstrap_100_between, bootstrap_noise = d$bootstrap_100_mc,
  half_between = d$half_100_between, half_noise = d$half_100_mc, bootstrap_shift = (d$bootstrap_100_mean - d$f)^2), d[by], mean)[-(1:3)])
cat("\nroot means\n"); print(cbind(aggregate(d$f, d[by], length)[by], round(q, 3)))
cat("\nmean bias of the estimate, mean shift of the refits, and their correlation over the rows (means over the replicates)\n")
print(do.call(rbind, lapply(split(d, d[by], drop = TRUE), function(e) {
  m <- aggregate(cbind(bias, b = bootstrap_100_mean - f, h = half_100_mean - f) ~ row, e, mean)
  data.frame(e[1, by], bias = mean(m$bias), shift_bootstrap = mean(m$b), shift_half = mean(m$h), cor_bootstrap = cor(m$bias, m$b), cor_half = cor(m$bias, m$h))
})), digits = 2, row.names = FALSE)
cat("\nseconds of one fit (one thread)\n"); print(aggregate(d[c("seconds_ordinary", "bootstrap_seconds", "half_seconds")], d["n"], mean), digits = 2)
if (length(args) > 1) {
  res[c("covered", "se", "width", "score", "ratio")] <- lapply(res[c("covered", "se", "width", "score", "ratio")], round, 3)
  write.csv(res[c("method", by, "covered", "se", "width", "score", "ratio")], args[2], row.names = FALSE)
}
