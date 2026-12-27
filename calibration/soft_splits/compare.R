#!/usr/bin/env Rscript
# Ratios of the error of every method to that of one of them in the runs that explain the differences: Rscript compare.R <baseline> <file or directory>[=suffix] ...
# A suffix is added to the names of the methods of that directory, so that the same method with other settings (long=_long) can be compared.
args <- commandArgs(trailingOnly = TRUE)
base <- args[1]
read_all <- function(a) {
  part <- strsplit(a, "=")[[1]]
  d <- do.call(rbind, lapply(if (dir.exists(part[1])) list.files(part[1], "\\.csv$", full.names = TRUE) else part[1], read.csv))
  if (length(part) > 1) d$method <- paste0(d$method, part[2])
  d
}
d <- do.call(rbind, lapply(args[-1], read_all))
d <- d[!duplicated(d[, c("setting", "n", "rep", "method", "metric")]), ]
real <- any(d$metric == "rmse_y")
d$cell <- if (real) d$setting else paste(d$setting, d$n)
error <- if (real) "rmse_y" else "rmse_f"
wide <- function(metric) tapply(d$value[d$metric == metric], list(paste(d$cell, d$rep, sep = "/")[d$metric == metric], d$method[d$metric == metric]), mean)
e <- wide(error); e <- e[rowSums(is.na(e)) == 0, , drop = FALSE] # the replicates that all methods have
cell <- sub("/.*", "", rownames(e))
cat("Replicates in common:", paste(names(table(cell)), table(cell), collapse = "; "), "\n\n", error, " / that of ", base, ": exp(mean log ratio) (standard error of the mean log ratio)\n\n", sep = " ")
cells <- unique(cell); cover <- wide(if (real) "cov_pi" else "cov_ci")[rownames(e), , drop = FALSE]; time <- wide("time_fit")[rownames(e), , drop = FALSE]
cat("| |", paste(cells, collapse = " | "), "| all cells | coverage | time |\n|---|", strrep("---|", length(cells) + 3), "\n", sep = " ")
for (m in colnames(e)) {
  l <- split(log(e[, m] / e[, base]), factor(cell, cells))
  s <- function(m, se) sprintf("%.3f (%.3f)", exp(m), se)
  cat("|", m, "|", paste(vapply(l, function(v) s(mean(v), sd(v) / sqrt(length(v))), ""), collapse = " | "), "|", s(mean(vapply(l, mean, 0)), sqrt(sum(vapply(l, function(v) var(v) / length(v), 0))) / length(l)),
    "|", sprintf("%.3f", mean(tapply(cover[, m], cell, mean))), "|", sprintf("%.2f", exp(mean(log(time[, m] / time[, base])))), "|\n")
}
