#!/usr/bin/env Rscript
# The tables of README.md. Usage: Rscript analyze.R (in this directory)
options(width = 220)
interval <- function(x) { if (length(x) < 2) return(sprintf("%.2f", exp(mean(x)))); m <- mean(x); s <- qt(0.975, length(x) - 1) * sd(x) / sqrt(length(x)); sprintf("%.2f [%.2f, %.2f]", exp(m), exp(m - s), exp(m + s)) }
show <- function(title, x) { cat("\n", title, "\n", sep = ""); print(x, quote = FALSE) }
d <- read.csv("results/mechanism.csv"); full <- subset(d, arm == "full" & burn == 250)
d$log_ratio <- log(d$error_f / full$error_f[match(paste(d$rep, d$sparse), paste(full$rep, full$sparse))])
d$row <- paste(d$order, ifelse(d$sparse, "sparse", "not sparse"), d$arm)
show("Mechanism: RMSE of f / that of the full fit, by the burn-in of the last update", with(subset(d, burn %in% c(25, 50, 250, 1000, 4500)), tapply(log_ratio, list(row, burn), interval)))
show("Fewest splits on the drifting predictor in any of the 4 chains", with(subset(d, burn %in% c(50, 4500)), round(tapply(min_splits_by, list(row, burn), mean), 1)))
for (file in c("remedies.csv", "remedies_fresh.csv", "adopted.csv")) {
  d <- read.csv(file.path("results", file)); d$arm <- factor(d$arm, unique(d$arm)); d$row <- paste(d$case, d$chunks, d$order); key <- paste(d$row, d$rep); full <- d$arm == "full"
  d$log_ratio <- log(d$error / d$error[full][match(key, key[full])]); d$time <- d$seconds / d$seconds[full][match(key, key[full])]; u <- droplevels(subset(d, !(arm %in% c("full", "first"))))
  show(paste0(file, ": error / that of the full fit"), with(u, tapply(log_ratio, list(row, arm), interval)))
  show("time of the last update / the full fit, median", with(u, round(tapply(time, list(row, arm), median), 2)))
  show("share of the replicates with a chain that hardly ever splits on the drifting predictor (less than 1 split per draw)", with(droplevels(subset(d, order == "drift" & arm != "full")), round(tapply(min_splits_by < 1, list(row, arm), mean), 2)))
  if ("prob_if_unused" %in% names(d)) show("prior probability of a predictor without splits at the end of the first model, median", with(subset(d, arm == "first"), signif(tapply(prob_if_unused, row, median), 2)))
  if ("hold_25" %in% levels(u$arm)) for (a in setdiff(levels(u$arm), "as_is")) { x <- subset(u, arm == a); b <- subset(u, arm == "as_is"); e <- x$log_ratio - b$log_ratio[match(paste(x$row, x$rep), paste(b$row, b$rep))]
    for (o in c("drift", "random")) cat(a, "/ as_is,", o, "order, mean of the cases:", interval(tapply(e[x$order == o], x$row[x$order == o], mean)), "\n") }
}
