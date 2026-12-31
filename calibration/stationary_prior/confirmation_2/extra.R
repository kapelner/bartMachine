#!/usr/bin/env Rscript
# Added after the results were seen, no part of the rule. (1) Coverage of the individual effects when the estimates of one arm get the interval widths of another:
# how much of the loss is the estimates' and how much the width's? (2) The long chains of (c) against burn-in 250 on the same 20 data sets. (3) Real regression at burn-in 250 with
# the first study's sources added. Usage: extra.R <out dir> <first study's results dir>
a <- commandArgs(trailingOnly = TRUE); rd <- function(dir, p) do.call(rbind, lapply(list.files(dir, p, full.names = TRUE), read.csv)); se <- function(v) sd(v) / sqrt(length(v))
for (s in c("hill_h1", "hill_h2", "targeted_h1", "binary_h1", "hill_h1_n2000")) {
  d <- rd(file.path(a[1], "causal"), paste0("^", s, "__main.*csv$")); b <- d[d$arm == "base", ]; m <- d[d$arm == "m200_a30", ]; stopifnot(identical(b$unit, m$unit), identical(b$rep, m$rep))
  cv <- function(e, w) { ok <- abs(e$mean - e$truth) <= 1.96 * w$sd; v <- tapply(ok, e$rep, mean); sprintf("%.3f (%.3f)", mean(v), se(v)) }
  cat(sprintf("%-14s today %s | candidate %s | candidate's estimates, today's widths %s | today's estimates, candidate's widths %s\n", s, cv(b, b), cv(m, m), cv(m, b), cv(b, m)))
}
l <- rd(file.path(a[1], "causal_long"), "csv$"); d <- rd(file.path(a[1], "causal"), "^hill_h1__main__0[01].*csv$|^hill_h1__main__020.csv$"); d <- d[d$rep <= 20, ]
cv <- function(z) tapply(z$lo <= z$truth & z$truth <= z$hi, z$rep, mean)
for (r in c("base", "m200_a30")) { x <- cv(l[l$arm == r, ]); y <- cv(d[d$arm == r, ]); cat(sprintf("%s: long %.3f, burn-in 250 %.3f, difference %.3f (%.3f), %d data sets\n", r, mean(x), mean(y), mean(x - y), se(x - y), length(x))) }
n <- rd(file.path(a[1], "real_r"), "csv$"); n <- n[n$metric == "rmse_y" & n$burn_in == 250, ]; n <- merge(n[n$arm == "m200_a30", ], n[n$arm == "base", c("name", "fold", "value")], by = c("name", "fold")); new <- tapply(log(n$value.x / n$value.y), n$name, mean)
o <- read.csv(file.path(a[2], "confirm_cells.csv")); o <- o[o$family == "real regr" & o$metric == "rmse_y" & o$arm == "m200_a30" & o$burn_in == 250, ]; old <- tapply(log(o$ratio_or_diff), sub("_(MCAR|MAR|MNAR_self|MNAR_y)$", "", o$cell), mean)
say <- function(t, v) cat(sprintf("%s: %d sources, ratio %.4f (%.4f), upper %.4f, median %.4f\n", t, length(v), exp(mean(v)), exp(mean(v)) * se(v), exp(mean(v) + 1.96 * se(v)), exp(median(v))))
say("first study", old); say("new", new); say("both", c(old, new)); say("new without its largest and smallest ratio", sort(new)[2:(length(new) - 1)])
