#!/usr/bin/env Rscript
# The tables of README.md from results.csv of study.R: Rscript analyze.R <results.csv>. The rule is at the top of study.R
d <- read.csv(commandArgs(TRUE)[1])
key <- c("data", "rep"); full <- d[d$arm == "full", c(key, "error", "error_f", "brier", "coverage", "width", "coverage_f", "rhat")]
names(full)[-(1:2)] <- paste0(names(full)[-(1:2)], "_full")
equal <- d[d$arm == "equal", c(key, "chunks", "burn", "error", "error_f", "coverage")]; names(equal)[5:7] <- c("error_equal", "error_f_equal", "coverage_equal")
d <- merge(d[d$arm != "full", ], full)
d$ln <- log(d$error / d$error_full); d$ln_f <- log(d$error_f / d$error_f_full); d$ln_brier <- log(d$brier / d$brier_full)
interval <- function(v) { v <- v[is.finite(v)]; m <- mean(v); h <- if (length(v) > 1) qt(0.975, length(v) - 1) * sd(v) / sqrt(length(v)) else NA; c(m, m - h, m + h) }
show <- function(v) { i <- exp(interval(v)); if (is.na(i[1])) "" else sprintf("%.3f [%.3f, %.3f]", i[1], i[2], i[3]) }
summarise <- function(s) {
  by_data <- function(column) tapply(s[[column]], s$data, mean, na.rm = TRUE)
  one <- by_data("ln")
  # by replicate first, as the numbers of chunks of a replicate share its data
  each <- sapply(split(s, s$data), function(x) exp(interval(tapply(x$ln, x$rep, mean))))
  worse <- colnames(each)[which(each[2, ] > 1.01)]
  cover <- mean(tapply(s$coverage - s$coverage_full, s$data, mean), na.rm = TRUE)
  data.frame(data_sets = length(one), error = show(one), upper = exp(interval(one))[3], worst = sprintf("%s %.3f", names(which.max(one)), exp(max(one))), clearly_worse = paste(worse, collapse = " "),
    error_f = show(by_data("ln_f")), brier = show(by_data("ln_brier")), coverage = mean(by_data("coverage"), na.rm = TRUE), coverage_change = cover,
    width = exp(mean(log(by_data("width") / by_data("width_full")), na.rm = TRUE)), rhat = mean(by_data("rhat")), rhat_full = mean(by_data("rhat_full")),
    passes = exp(interval(one))[3] < 1.01 && length(worse) == 0 && abs(cover) <= 0.01)
}
table_of <- function(s, by) {
  groups <- split(s, s[by], drop = TRUE)
  out <- do.call(rbind, lapply(groups, function(g) cbind(g[1, by, drop = FALSE], summarise(g)))); rownames(out) <- NULL
  out[do.call(order, out[by]), ]
}
options(width = 260); show_table <- function(title, t) { cat("\n##", title, "\n"); print(t, digits = 3, row.names = FALSE) }
cat("replicates per data set:", paste(names(table(unique(d[key])$data)), table(unique(d[key])$data), collapse = ", "), "\n")
show_table("chunks, by burn-in, the numbers of chunks together", table_of(d[d$arm == "chunks", ], c("order", "burn")))
show_table("chunks, by number of chunks", table_of(d[d$arm == "chunks", ], c("order", "chunks", "burn")))
show_table("from scratch with a short burn-in", table_of(d[d$arm == "short", ], c("arm", "burn")))
if (any(d$arm == "long")) show_table("from scratch with a burn-in as long as 20 chunks take", table_of(d[d$arm == "long", ], c("arm", "chunks")))
show_table("the first chunk only", table_of(d[d$arm == "first", ], c("arm", "order", "chunks")))
s <- d[d$arm == "chunks", ]
s$cell <- paste(s$order, s$burn)
each <- aggregate(cbind(error = ln, rhat, rhat_full) ~ data + order + burn, s, mean); each$error <- exp(each$error)
w <- reshape(each[c("data", "order", "burn", "error")], idvar = c("data", "order"), timevar = "burn", direction = "wide")
show_table("each data set: error of the chunks / full fit", w[order(w$order, w$data), ])
if (any(is.finite(s$ln_f))) {
  each <- aggregate(ln_f ~ data + chunks + order + burn, s, mean); each$ln_f <- exp(each$ln_f)
  w <- reshape(each, idvar = c("data", "order", "chunks"), timevar = "burn", direction = "wide")
  show_table("simulated data: error of f, chunks / full fit", w[order(w$order, w$data, w$chunks), ])
}
median_ratio <- function(s, column) exp(median(tapply(s[[column]], s$data, mean)))
if (nrow(equal)) {
  # against a full fit whose chains are as long as all those of the chunks together
  e <- merge(d[d$arm == "chunks", ], equal); e$ln_equal <- log(e$error / e$error_equal); e$ln_f_equal <- log(e$error_f / e$error_f_equal)
  against <- function(s) { m <- function(column) tapply(s[[column]], s$data, mean, na.rm = TRUE); one <- m("ln_equal")
    each <- sapply(split(s, s$data), function(x) exp(interval(tapply(x$ln_equal, x$rep, mean))))
    data.frame(data_sets = length(one), full = show(m("ln")), full_median = median_ratio(s, "ln"), equal = show(one), equal_median = median_ratio(s, "ln_equal"), worst = sprintf("%s %.3f", names(which.max(one)), exp(max(one))),
      clearly_worse = paste(colnames(each)[which(each[2, ] > 1.01)], collapse = " "), equal_f = show(m("ln_f_equal")), coverage_change = mean(tapply(s$coverage - s$coverage_equal, s$data, mean), na.rm = TRUE)) }
  tables <- function(by) { g <- split(e, e[by], drop = TRUE); do.call(rbind, lapply(g, function(x) cbind(x[1, by, drop = FALSE], against(x)))) }
  show_table("chunks against the full fit and against a full fit with chains of equal length (equal), by burn-in", tables(c("order", "burn")))
  show_table("the same by number of chunks", tables(c("order", "chunks", "burn")))
  show_table("full fits with the longer chains / the full fit", table_of(d[d$arm == "equal", ], c("arm", "chunks", "burn")))
  for (b in sort(unique(e$burn))) for (o in unique(e$order)) { s <- e[e$burn == b & e$order == o, ]
    per <- function(column) sapply(split(s, s$data), function(x) show(tapply(x[[column]], x$rep, mean)))
    show_table(sprintf("each data set, burn-in %s, %s order: mean over the replicates [95%% interval]", b, o), data.frame(data = names(per("ln")), full = per("ln"), equal = per("ln_equal"))) }
}
