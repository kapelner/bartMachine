#!/usr/bin/env Rscript
# Compares the two versions run by run.sh, replicate by replicate on the same data.
# Usage: Rscript calibration/versions/compare.R <out directory of run.sh>
dir <- commandArgs(TRUE)[1]
components <- sub("^new-(.*)\\.csv$", "\\1", list.files(dir, "^new-.*\\.csv$"))
components <- components[file.exists(file.path(dir, paste0("old-", components, ".csv")))]
d <- do.call(rbind, lapply(components, function(c) {
  one <- function(v) read.csv(file.path(dir, paste0(v, "-", c, ".csv")), stringsAsFactors = FALSE)
  old <- one("old"); new <- one("new")
  key <- c("component", "setting", "n", "rep", "metric")
  # the ranks of sbc have the same key several times
  number <- function(x) { x$i <- ave(seq_len(nrow(x)), do.call(paste, x[key]), FUN = seq_along); x }
  merge(number(old), number(new), by = c(key, "i"), suffixes = c("_old", "_new"), all = TRUE)
}))
failed <- d[d$metric == "error" | is.na(d$value_old) != is.na(d$value_new), ]
cat("rows in one version only, or errors:", nrow(failed), "\n"); if (nrow(failed)) print(head(failed, 20))
d <- d[!is.na(d$value_old) & !is.na(d$value_new), ]
same <- grepl("_ranger$|_const$", d$metric) & !grepl("^rel_", d$metric)  # no bartMachine in them
cat("the other methods' metrics agree:", isTRUE(all.equal(d$value_old[same], d$value_new[same])), "\n")
d <- d[!same, ]
d$log <- grepl("^rel_|^rmse|^width|^brier|^log_loss|^secs|^mae|^ece", d$metric) & d$value_old > 0 & d$value_new > 0
d$diff <- ifelse(d$log, log(d$value_new / d$value_old), d$value_new - d$value_old)

cells <- do.call(rbind, lapply(split(d, paste(d$component, d$setting, d$n, d$metric)), function(x)
  data.frame(x[1, c("component", "setting", "n", "metric")], reps = nrow(x), old = mean(x$value_old), new = mean(x$value_new),
    diff = mean(x$diff), z = if (nrow(x) > 2 && sd(x$diff) > 0) mean(x$diff) / (sd(x$diff) / sqrt(nrow(x))) else NA)))
cells$ranks <- cells$metric == "rank_f"
tested <- cells[!cells$ranks & !grepl("^secs", cells$metric) & !is.na(cells$z), ]
# |z| > 3.5 is rare by chance for a t statistic of 10 to 20 replicates
p <- 2 * pt(-abs(tested$z), tested$reps - 1)
cat(sprintf("\n%d cells (component, setting, n, metric): %.1f%% with p < 0.05, %.1f%% with p < 0.01 (the metrics of a cell's fits are correlated)\n",
  nrow(tested), 100 * mean(p < 0.05), 100 * mean(p < 0.01)))
cat("the smallest p-values (Bonferroni limit", signif(0.05 / nrow(tested), 2), ")\n")
print(cbind(tested[c("component", "setting", "n", "metric", "reps", "old", "new")], p = signif(p, 2))[order(p)[1:15], ], digits = 3, row.names = FALSE)

cat("\nby metric, the mean over the cells (change: new / old - 1 for errors, widths and times, new - old for coverage and R-hat)\n")
by <- do.call(rbind, lapply(split(cells, cells$metric), function(x) { m <- d[d$metric == x$metric[1], ]
  data.frame(metric = x$metric[1], cells = nrow(x), old = mean(x$old), new = mean(x$new),
    change = if (mean(m$log) > 0.5) sprintf("%+.2f%%", 100 * (exp(mean(x$diff)) - 1)) else sprintf("%+.4f", mean(x$diff)),
    z = if (nrow(x) > 2) mean(x$diff) / (sd(x$diff) / sqrt(nrow(x))) else NA) }))
print(by, digits = 3, row.names = FALSE)
if (any(cells$ranks)) {
  r <- d[d$metric == "rank_f", ]
  share <- function(v) mean(v < 10 | v >= 90)
  cat(sprintf("\nsbc: share of extreme ranks (0.200 expected) %.3f old, %.3f new\n", share(r$value_old), share(r$value_new)))
}
