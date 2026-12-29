#!/usr/bin/env Rscript
# The tables of the pilot in README.md: Rscript analyze_pilot.R <pilot.rds>
options(width = 200)
d <- readRDS(commandArgs(trailingOnly = TRUE)[1])
by <- c("resampling", "setting", "n", "quantile")
# root means over the rows, data sets and noises; `shift` is the average of a refit less that of the ordinary fits to the same data
reference <- d[d$resampling == "none" & d$setting == "ordinary", c("data", "n", "noise", "quantile", "row", "mean")]
names(reference)[6] <- "ordinary"
d <- merge(d, reference)
d$shift <- d$mean - d$ordinary
a <- aggregate(d[c("mc", "boot", "shift", "seconds")], d[by], mean)
a$rms_shift <- aggregate(d$shift^2, d[by], mean)$x^0.5
a$noise_share <- a$mc / (a$mc + a$boot)   # of the variance of the refits
a$sd_boot <- sqrt(a$boot); a$sd_mc <- sqrt(a$mc)
print(a[order(a$quantile, a$n, a$resampling, a$seconds), c(by, "sd_boot", "sd_mc", "noise_share", "shift", "rms_shift", "seconds")], digits = 2, row.names = FALSE)
