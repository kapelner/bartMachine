#!/usr/bin/env Rscript
# Paired comparisons of the multiclass methods from the rows of the study (calibration/run_study.R, components sim-multiclass, bench-multiclass and
# bench-multiclass-letters; calibration/study_multiclass.R): for every setting and metric the mean of each method, and the mean difference from the reference
# method over the replicates or folds where both ran, with its standard error. The standard error treats the replicates as independent, which holds
# for the simulations; the folds of a data set share training rows, so there it is too small.
# Usage: Rscript compare_multiclass.R <results.csv ...> [--reference=mnpi] [--metrics=log_loss,brier,error,mae_p,cov_ci_p,secs]
args <- commandArgs(trailingOnly = TRUE)
option <- function(name, default) { v <- sub(paste0("^--", name, "="), "", grep(paste0("^--", name, "="), args, value = TRUE)); if (length(v)) v else default }
reference <- option("reference", "mnpi")
metrics <- strsplit(option("metrics", "log_loss,brier,error,mae_p,cov_ci_p,secs"), ",")[[1]]
d <- do.call(rbind, lapply(grep("^--", args, value = TRUE, invert = TRUE), read.csv))
METHODS <- c(mnpi = "probit_independent", seq = "sequential", mnp = "probit", logit = "logit", seq_matched = "sequential (as mbart)", mbart = "BART::mbart",
  mbart2 = "BART::mbart2", ranger = "ranger")
d <- unique(d)  # a file given twice must not count twice
accuracy <- startsWith(d$metric, "accuracy_")
errors <- d[accuracy, ]; errors$value <- 1 - errors$value; errors$metric <- sub("^accuracy_", "error_rate_", errors$metric)
d <- rbind(d, errors)
f <- function(x) ifelse(is.finite(x), formatC(x, digits = 4, format = "f"), "")
for (metric in metrics) {
  prefix <- if (metric == "error") "error_rate_" else paste0(metric, "_")
  cat("\n## ", if (metric == "error") "error rate" else metric, ", differences from ", METHODS[[reference]], "\n\n", sep = "")
  cat("| setting | method | pairs | mean | difference (se) |\n|---|---|---|---|---|\n")
  for (setting in unique(d$setting)) {
    values <- lapply(names(METHODS), function(m) { r <- d[d$setting == setting & d$metric == paste0(prefix, m), ]; setNames(r$value, paste(r$component, r$rep)) })
    names(values) <- names(METHODS)
    for (m in names(METHODS)) {
      v <- values[[m]]
      if (!length(v)) next
      both <- intersect(names(v), names(values[[reference]]))
      diff <- v[both] - values[[reference]][both]
      cat(sprintf("| %s | %s | %d | %s | %s |\n", setting, METHODS[[m]], length(v), f(mean(v)),
        if (m == reference || !length(both)) "" else sprintf("%+.4f (%s)", mean(diff), if (length(both) > 1) f(sd(diff) / sqrt(length(both))) else "-")))
    }
  }
}
