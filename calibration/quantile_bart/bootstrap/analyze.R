#!/usr/bin/env Rscript
# The tables of README.md from the output of study.R in either mode: Rscript analyze.R <out.rds>[,<more.rds>] [<results.csv> [replicates to use]]
# "se": the estimate +- 1.96 sqrt(covariance of the pairs + the noise of the reported estimate, from its own two chains); "raw": +- 1.96 standard deviations of the refits.
options(width = 220)
args <- commandArgs(trailingOnly = TRUE)
d <- do.call(rbind, lapply(strsplit(args[1], ",")[[1]], readRDS))
if (length(args) > 2) d <- d[d$replicate %in% seq_len(as.integer(args[3])), ]
if (is.null(d$mc_own)) d$mc_own <- d$mc_f     # the first runs did not keep it
hows <- intersect(c("default", "bootstrap", "half"), sub("_100_mean", "", names(d)))
z <- qnorm(0.975)
cell <- interaction(d$row, d$quantile, d$n, d$noise, drop = TRUE)
d$sampling <- ave(d$f, cell, FUN = var)       # the true variance of the estimate at a row, over the replicates
d$bias <- ave(d$f - d$truth, cell)
by <- c("noise", "quantile", "n")

ends <- function(center, v) list(center - z * sqrt(pmax(v, 0)), center + z * sqrt(pmax(v, 0)), v)
intervals <- list(credible = list(d$lower, d$upper, d$post), ceiling = ends(d$f, d$sampling), "ceiling, no bias" = ends(d$f - d$bias, d$sampling))
for (how in hows) for (b in c(25, 50, 100, 200)) {
  if (all(is.na(d[[paste0(how, "_", b, "_mean")]]))) next
  g <- function(what) d[[paste(how, b, what, sep = "_")]]
  v <- pmax(g("between"), 0) + d$mc_own
  add <- list(raw = ends(d$f, g("raw")), se = ends(d$f, v), percentile = list(g("low"), g("high"), NA), basic = list(2 * d$f - g("high"), 2 * d$f - g("low"), NA),
    "se, bias corrected" = ends(2 * d$f - g("mean"), v), "se, larger" = ends(d$f, pmax(v, d$post)))
  names(add) <- paste0(how, " ", names(add), if (b != 100) paste0(" (", b, ")"))
  intervals <- c(intervals, add)
}
rows <- lapply(names(intervals), function(name) {
  lo <- intervals[[name]][[1]]; hi <- intervals[[name]][[2]]; v <- intervals[[name]][[3]]
  used <- !is.na(lo)
  e <- data.frame(covered = lo <= d$truth & d$truth <= hi, width = hi - lo,
    score = hi - lo + 2 / 0.05 * (pmax(lo - d$truth, 0) + pmax(d$truth - hi, 0)), v = pmax(rep_len(v, length(lo)), 0), sampling = d$sampling)
  per <- aggregate(e[used, ], d[used, c("replicate", by)], mean)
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
root <- function(v) aggregate(v, d[by], function(x) sqrt(mean(x)))$x
q <- list(sampling = root(d$sampling), bias = root(d$bias^2), rmse = root((d$f - d$truth)^2), noise_f = root(d$mc_f), credible = root(d$post))
for (how in hows) {
  g <- function(what) d[[paste(how, 100, what, sep = "_")]]
  q[[paste0(how, "_between")]] <- root(g("between")); q[[paste0(how, "_noise")]] <- root(g("mc")); q[[paste0(how, "_shift")]] <- root((g("mean") - d$f)^2)
}
cat("\nroot means\n"); print(cbind(unique(aggregate(d$f, d[by], length)[by]), round(as.data.frame(q), 3)))
cat("\nmean bias of the estimate, mean shift of the refits, and their correlation over the rows (means over the replicates)\n")
for (how in hows) {
  d$shift <- d[[paste0(how, "_100_mean")]] - d$f
  print(do.call(rbind, lapply(split(d, d[by], drop = TRUE), function(e) {
    m <- aggregate(cbind(bias, shift) ~ row, e, mean)
    data.frame(how, e[1, by], bias = mean(m$bias), shift = mean(m$shift), correlation = cor(m$bias, m$shift))
  })), digits = 2, row.names = FALSE)
}
cat("\nseconds of one fit (one thread), as the machine was loaded\n"); print(aggregate(d[c("seconds_ordinary", paste0(hows, "_seconds"))], d["n"], mean), digits = 2)
if (length(args) > 1) {
  res[c("covered", "se", "width", "score", "ratio")] <- lapply(res[c("covered", "se", "width", "score", "ratio")], round, 3)
  write.csv(res[c("method", by, "covered", "se", "width", "score", "ratio")], args[2], row.names = FALSE)
}
