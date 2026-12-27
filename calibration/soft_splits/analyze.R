#!/usr/bin/env Rscript
# Tables of study.R's results: Rscript analyze.R <directory of results or a file made of one (collect.R)>[,<another>...] [baseline = hard]. Ratios are per replicate, against the baseline on the same data:
# exp(mean log ratio), and the standard error of the mean log ratio in parentheses. Differences of coverage and width are paired too.
args <- commandArgs(trailingOnly = TRUE)
base <- if (length(args) > 1) args[2] else "hard"
files <- unlist(lapply(strsplit(args[1], ",")[[1]], function(f) if (dir.exists(f)) list.files(f, "\\.csv$", full.names = TRUE) else f))
d <- do.call(rbind, lapply(files, read.csv))
d <- d[!duplicated(d[, c("setting", "n", "rep", "method", "metric")]), ] # a method that ran in two of the directories, on the same data and seed
d$cell <- if (any(d$metric == "rmse_y")) d$setting else paste(d$setting, d$n)
order <- c("hard", "soft", "bartisan_sparse", "hard_uniform", "soft_uniform", "bartisan")
methods <- c(intersect(order, d$method), setdiff(unique(d$method), order))
cells <- unique(d$cell)
values <- function(m, cell, metric) { r <- d[d$method == m & d$cell == cell & d$metric == metric, ]; setNames(r$value, r$rep) }
se <- function(x) sd(x) / sqrt(length(x))
table_of <- function(title, entry, digits = NULL) {
  cat("\n###", title, "\n\n| |", paste(methods, collapse = " | "), "|\n|---|", strrep("---|", length(methods)), "\n", sep = " ")
  for (cell in cells) cat("|", cell, "|", paste(vapply(methods, function(m) entry(m, cell), ""), collapse = " | "), "|\n")
}
level <- function(metric, digits = 3) function(m, cell) { v <- values(m, cell, metric); if (!length(v) || all(is.na(v))) "" else sprintf("%.*f (%.*f)", digits, mean(v), digits, se(v)) }
ratio <- function(metric, against = base) function(m, cell) {
  a <- values(m, cell, metric); b <- values(against, cell, metric); both <- intersect(names(a), names(b))
  if (!length(both) || m == against) return(if (m == against) "1" else "")
  l <- log(a[both] / b[both]); sprintf("%.3f (%.3f)%s", exp(mean(l)), se(l), if (metric != "time_fit") sprintf(" %d/%d", sum(l < 0), length(l)) else "")
}
difference <- function(metric, digits = 3) function(m, cell) {
  a <- values(m, cell, metric); b <- values(base, cell, metric); both <- intersect(names(a), names(b))
  if (!length(both) || m == base) return("")
  sprintf("%+.*f (%.*f)", digits, mean(a[both] - b[both]), digits, se(a[both] - b[both]))
}
counts <- table(unique(d[, c("cell", "rep")])$cell)
cat("Replicates:", paste(names(counts), counts, collapse = "; "), "\n")
error <- if (any(d$metric == "rmse_f")) "rmse_f" else "rmse_y"
table_of(paste(error, "(standard error)"), level(error))
table_of(paste(error, "/ that of", base, "(SE of the log), replicates in which it is lower"), ratio(error))
if ("bartisan" %in% methods && "soft_uniform" %in% methods) table_of(paste(error, "/ that of bartisan"), ratio(error, "bartisan"))
if (error == "rmse_f") {
  table_of("Coverage of f by the 95% credible intervals", level("cov_ci")); table_of(paste("... less that of", base), difference("cov_ci"))
  table_of("Mean width of these intervals", level("width_ci")); table_of(paste("... less that of", base), difference("width_ci"))
} else { table_of("Coverage of y by the 95% prediction intervals", level("cov_pi")); table_of("Mean width of these", level("width_pi")) }
table_of("Mean posterior sigma", level("sigma"))
table_of("Mean bandwidth", level("bandwidth"))
table_of("Leaves per tree", level("leaves", 2))
table_of("Seconds per fit", level("time_fit", 2)); table_of(paste("... / that of", base), ratio("time_fit")); table_of("Seconds to predict the test rows", level("time_predict", 2))
# over the cells, each with the same weight
cat("\n### Geometric mean over the cells of the ratio to", base, "\n\n| method |", error, "| time |\n|---|---|---|\n")
for (m in setdiff(methods, base)) cat("|", m, "|", paste(vapply(c(error, "time_fit"), function(metric) {
  each <- lapply(cells, function(cell) { a <- values(m, cell, metric); b <- values(base, cell, metric); both <- intersect(names(a), names(b)); log(a[both] / b[both]) })
  each <- each[lengths(each) > 1]
  sprintf("%.3f (%.3f)", exp(mean(vapply(each, mean, 0))), sqrt(sum(vapply(each, function(l) var(l) / length(l), 0))) / length(each))
}, ""), collapse = " | "), "|\n")
