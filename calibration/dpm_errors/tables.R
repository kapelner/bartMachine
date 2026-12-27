#!/usr/bin/env Rscript
# The tables of README.md from the results of study.R: Rscript tables.R <directory with results.csv>
d <- read.csv(file.path(commandArgs(TRUE)[1], "results.csv"))
d$n[d$setting == "r_forestfires"] <- 465
short <- c(default = "default", heteroskedastic = "heteroskedastic", nonparametric = "nonparametric", "nonparametric, nu 3 q 0.9" = "nu 3, q 0.9")
settings <- unique(d$setting)
for (metric in c("rmse", "coverage_50", "coverage_90", "coverage_95", "below_95", "above_95", "width_95", "interval_score_95", "ci_coverage_95", "seconds", "interval_seconds", "clusters")) {
  e <- d[d$metric == metric, ]
  models <- short[names(short) %in% e$model]
  cat("\n**", metric, "**\n\n| setting | n |", paste0(" ", models, " |"), "\n|", strrep("---|", 2 + length(models)), "\n", sep = "")
  for (n in unique(e$n)) for (s in settings) {
    v <- e[e$n == n & e$setting == s, ]
    if (nrow(v)) cat("| ", s, " | ", n, " |", vapply(names(models), function(m) { x <- v$value[v$model == m]
      sprintf(" %.3g (%.2g) |", mean(x), sd(x) / sqrt(length(x))) }, ""), "\n", sep = "")
  }
}
