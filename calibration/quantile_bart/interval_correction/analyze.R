#!/usr/bin/env Rscript
# The table of README.md from the output of study.R: Rscript analyze.R <out.rds> [table.csv]
options(width = 200)
args <- commandArgs(trailingOnly = TRUE)
d <- readRDS(args[1])
z <- qnorm(0.975)
cell <- interaction(d$row, d$quantile, d$n, d$noise, drop = TRUE)
d$sampling <- ave(d$f, cell, FUN = var)                 # the sampling variance of the prediction at a row, over the replicates
d$bias <- ave(d$f - d$truth, cell)
inside <- function(v) abs(d$f - d$truth) <= z * sqrt(v)
d$c_posterior <- d$lower <= d$truth & d$truth <= d$upper
d$c_yang <- inside(d$yang); d$c_split <- inside(d$split); d$c_jackknife <- inside(d$jackknife); d$c_jackknife_split <- inside(d$jackknife_split)
d$c_larger <- ifelse(d$yang > d$post, d$c_yang, d$c_posterior)
d$c_sampling <- inside(d$sampling)
by <- c("quantile", "n", "noise")
coverage <- grep("^c_", names(d), value = TRUE)
per_replicate <- aggregate(d[coverage], d[c("replicate", by)], mean)
a <- aggregate(per_replicate[coverage], per_replicate[by], mean)
se <- aggregate(per_replicate[coverage], per_replicate[by], function(v) sd(v) / sqrt(length(v)))
v <- aggregate(d[c("post", "yang", "split", "jackknife", "jackknife_split", "sampling")], d[by], mean)
v[-(1:3)] <- sqrt(v[-(1:3)])
names(v)[-(1:3)] <- paste0("sd_", names(v)[-(1:3)])
b <- aggregate(d$bias, d[by], function(x) sqrt(mean(x^2))); names(b)[4] <- "rms_bias"
print(a, digits = 2); cat("standard errors over the replicates\n"); print(se, digits = 1); cat("root mean variances\n"); print(cbind(v, rms_bias = b$rms_bias), digits = 2)
if (length(args) > 1) write.csv(format(cbind(a, se = se[coverage], v[-(1:3)], rms_bias = b$rms_bias), digits = 3), args[2], row.names = FALSE, quote = FALSE)
