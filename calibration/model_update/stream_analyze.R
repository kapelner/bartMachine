#!/usr/bin/env Rscript
# The tables of the section on the stationary stream in README.md: Rscript stream_analyze.R <results.csv of stream.R>
options(width = 200)
d <- read.csv(commandArgs(TRUE)[1]); d$process <- factor(d$process, unique(d$process)); d$batch <- factor(d$batch, c(500, 100, 25))
interval <- function(v) { m <- mean(v); h <- if (length(v) > 1) qt(0.975, length(v) - 1) * sd(v) / sqrt(length(v)) else NA; c(m, m - h, m + h) }
ratio <- function(v) sprintf("%.3f [%.3f, %.3f]", exp(interval(v))[1], exp(interval(v))[2], exp(interval(v))[3])
change <- function(v) { v <- v[is.finite(v)]; if (!length(v)) "" else sprintf("%+.3f [%+.3f, %+.3f]", interval(v)[1], interval(v)[2], interval(v)[3]) }
show <- function(title, x) { cat("\n## ", title, "\n", sep = ""); print(x, quote = FALSE, na.print = "") }
refit <- d[d$arm == "refit", ]; id <- function(x, n = x$n) match(paste(x$process, x$rep, n), paste(refit$process, refit$rep, refit$n))
cat("replicates:", paste(names(table(refit$process)), table(refit$process) / 3), "\n")
o <- d[d$arm == "online", ]
for (e in c("f", "y")) o[[e]] <- log(o[[paste0("error_", e)]] / refit[[paste0("error_", e)]][id(o)])
# over the processes: the mean of their logarithms in every replicate first, so that the interval is that of these five processes
pooled <- function(x, column) aggregate(x[[column]], x[c("rep", "batch", "n")], mean)
for (e in c("f", "y")) {
  t <- tapply(o[[e]], list(o$process, paste0("n=", o$n), o$batch), ratio); p <- pooled(o, e)
  for (b in levels(o$batch)) show(sprintf("error of %s (for classes: %s), online / refit, batches of %s", e, if (e == "f") "of P(yes)" else "log loss", b),
    rbind(t[, , b], `all, geometric mean` = tapply(p$x[p$batch == b], paste0("n=", p$n[p$batch == b]), ratio)))
}
at <- function(n, b) { x <- o[o$n == n & o$batch == b, ]; x[order(x$process, x$rep), ] }
grows <- function(x, y) { v <- x$f - y$f; c(tapply(v, x$process, ratio), all = ratio(tapply(v, x$rep, mean))) }
show("does the gap in f grow? The ratio at n = 2,000 / that at 1,000, by batch, and the ratio with batches of 25 / with 500, at n = 2,000 (60 against 3 updates)",
  cbind(sapply(levels(o$batch), function(b) grows(at(2000, b), at(1000, b))), `25 / 500` = grows(at(2000, "25"), at(2000, "500"))))
e <- d[d$arm == "equal", ]; e <- e[order(e$process, e$rep), ]; end <- o[o$n == 2000, ]
m <- match(paste(end$process, end$rep, end$batch), paste(e$process, e$rep, e$batch)); end$f_equal <- log(end$error_f / e$error_f[m]); e$f <- log(e$error_f / refit$error_f[id(e)])
by <- function(x, column) rbind(tapply(x[[column]], list(x$process, x$batch), ratio), all = tapply(aggregate(x[[column]], x[c("rep", "batch")], mean)$x, aggregate(x[[column]], x[c("rep", "batch")], mean)$batch, ratio))
show("error of f at n = 2,000: online / a fit with chains of equal length", by(end, "f_equal"))
show("error of f at n = 2,000: a fit with chains of equal length / refit", by(e, "f"))
first <- d[d$arm == "first", ]
show("error of f: the first model, never updated / refit", sapply(c(1000, 1500, 2000), function(n) tapply(log(first$error_f / refit$error_f[id(first, n)]), first$process, ratio)))
for (v in c("coverage_y", "coverage_f")) {
  o$change <- o[[v]] - refit[[v]][id(o)]
  for (b in levels(o$batch)) { x <- o[o$batch == b, ]; show(sprintf("%s, online - refit, batches of %s", v, b), tapply(x$change, list(x$process, paste0("n=", x$n)), change)) }
}
all_end <- d[d$n == 2000, ]; all_end$fit <- paste(all_end$arm, ifelse(is.na(all_end$batch), "", as.character(all_end$batch)))
for (v in c("error_f", "error_y", "coverage_y", "coverage_f", "width_y", "width_f", "sigma", "leaves", "rhat")) show(paste("mean at n = 2,000:", v), round(tapply(all_end[[v]], list(all_end$process, all_end$fit), mean), 3))
# time. The stream of refits is an estimate: the time of a refit at every n in between is interpolated from those at 500, 1,000, 1,500 and 2,000
end <- o[o$n == 2000, ]; end$last <- end$seconds / refit$seconds[id(end)]
end$refits <- mapply(function(p, r, b) { b <- as.numeric(as.character(b)); x <- d[d$process == p & d$rep == r & d$arm %in% c("first", "refit"), ]; sum(approx(x$n, x$seconds, seq(500, 2000, b))$y) }, end$process, end$rep, end$batch)
show("time of the last update / a refit, median", round(tapply(end$last, list(end$process, end$batch), median), 2))
show("seconds of the whole stream, updated (median)", round(tapply(end$seconds_all, list(end$process, end$batch), median), 1))
show("seconds of the whole stream, refitted after every batch (estimate, median)", round(tapply(end$refits, list(end$process, end$batch), median), 1))
show("the whole stream, updated / refitted after every batch (estimate)", round(tapply(end$seconds_all / end$refits, list(end$process, end$batch), median), 2))
