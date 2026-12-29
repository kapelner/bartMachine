#!/usr/bin/env Rscript
# The tables on the cost of an update: Rscript cost_analyze.R <directory with time.csv, memory.csv, size.csv and stream.csv of cost.R, also in subdirectories>
# Times are compared only within a job, that is within a setting: the jobs may run on different processors
options(width = 220); dir <- commandArgs(TRUE)[1]
read <- function(table) { f <- list.files(dir, paste0("^", table, "\\.csv$"), recursive = TRUE, full.names = TRUE); if (length(f)) do.call(rbind, lapply(f, read.csv)) }
show <- function(title, x) { cat("\n## ", title, "\n", sep = ""); print(x, row.names = FALSE, digits = 3, na.print = "") }
spread <- function(v) sprintf("%.2f [%.2f, %.2f]", median(v), min(v), max(v))
name <- function(d) paste0(format(d$n, big.mark = ",", scientific = FALSE, trim = TRUE), " x ", d$p, ifelse(d$classes, " classes", ""))
d <- read("time")
if (!is.null(d)) {
  d$setting <- name(d); d <- d[order(d$classes, d$p, d$n), ]; out <- NULL
  for (s in unique(d$setting)) { x <- d[d$setting == s, ]; med <- function(arm, share = NA, v = "elapsed") median(x[[v]][x$arm == arm & (is.na(share) | x$share %in% share)])
    burn <- (med("update_300", v = "engine") - med("update", 0.05, "engine")) / 250 * 50  # of 50 iterations
    out <- rbind(out, data.frame(setting = s, full = spread(x$elapsed[x$arm == "full"]), short = spread(x$elapsed[x$arm == "short"]), t(setNames(vapply(c(.01, .05, .2), function(h) spread(x$elapsed[x$arm == "update" & x$share == h]), ""), paste0("update_", c(1, 5, 20)))),
      update_by_full = med("update", 0.05) / med("full"), update_by_short = med("update", 0.05) / med("short"), short_by_full = med("short") / med("full"),
      cpu_update_by_full = med("update", 0.05, "cpu") / med("full", v = "cpu"), cpu_update_by_short = med("update", 0.05, "cpu") / med("short", v = "cpu"),
      in_R = med("update", 0.05) - med("update", 0.05, "engine"), engine_burn_in = burn, engine_kept = med("update", 0.05, "engine") - burn, repeats = max(x$rep))) }
  show("seconds of one fit, median [least, most]; update_<percent of new rows>", out[c("setting", "full", "short", "update_1", "update_5", "update_20", "repeats")])
  show("ratios of the medians (5% new rows), and the seconds of an update by part: in R, in the engine's burn-in (estimated from an update with 300 iterations) and its kept draws", out[c(1, 7:14)])
}
d <- read("memory")
if (!is.null(d)) {
  d$setting <- name(d); d <- d[order(d$classes, d$p, d$n), ]; d$arm <- ifelse(is.na(d$share), d$arm, paste0(d$arm, "_", 100 * d$share)); d$rise <- d$peak - d$before; d$key <- factor(d$setting, unique(d$setting))
  for (v in c("before", "peak", "rise")) { t <- tapply(d[[v]], list(d$key, d$arm), max); show(paste("resident memory in MB,", c(before = "before the fit", peak = "peak", rise = "peak less before")[[v]]), data.frame(setting = rownames(t), round(t), check.names = FALSE)) }
}
d <- read("size"); if (!is.null(d)) show("size of the model in MB, after updates of 25 rows and from scratch to the same rows", d[order(d$p, d$updates, d$what), ])
d <- read("stream")
if (!is.null(d)) {
  end <- d[d$arm == "full" & d$batch == 500, ]
  t <- do.call(rbind, by(d, list(d$batch, d$p), function(x) { m <- function(arm, v = "elapsed") x[[v]][x$arm == arm]
    data.frame(p = x$p[1], batch = x$batch[1], updates = 1500 / x$batch[1], updated = spread(m("update")), refitted = spread(m("full")), refitted_short = spread(m("short")), one_refit_at_the_end = spread(end$last[end$p == x$p[1]]),
      updated_by_refitted = median(m("update")) / median(m("full")), updated_by_short = median(m("update")) / median(m("short")), cpu_updated_by_refitted = median(m("update", "cpu")) / median(m("full", "cpu"))) }))
  show("seconds of the whole stream of 500 to 2,000 rows, with the first fit", t)
}
