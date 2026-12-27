#!/usr/bin/env Rscript
# Run time and peak memory of the candidates with the default chain length, one fresh R process per fit, all threads of the slot, nothing else in it.
# The arms alternate within a repetition, so that load from outside hits them alike. Usage: costs.R <out.csv> [repetitions]     (costs.R one <arm> <setting> <n>)
args <- commandArgs(trailingOnly = TRUE)
self <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
peak <- function() as.numeric(gsub("[^0-9]", "", grep("^VmHWM", readLines("/proc/self/status"), value = TRUE))) / 1024
if (args[1] == "one") {
  source(file.path(dirname(self), "common.R"))
  n <- as.integer(args[4]); set.seed(1); X <- as.data.frame(matrix(runif(10 * n), n)); f <- 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
  y <- if (args[3] == "regression") f + rnorm(n) else factor(rbinom(n, 1, plogis(2 * (f - mean(f)) / sd(f))), levels = 0:1)
  invisible(fit_arm(X[1:50, ], if (is.factor(y)) factor(rep(0:1, 25)) else y[1:50], "base", 10L, 1L, num_samples = 40L))
  before <- peak(); t0 <- proc.time()[["elapsed"]]
  m <- fit_arm(X, y, args[2], 250L, 1L)
  t1 <- proc.time()[["elapsed"]]; invisible(predict(m, X)); t2 <- proc.time()[["elapsed"]]
  cat("COST", t1 - t0, t2 - t1, peak() - before, as.numeric(object.size(m)) / 2^20, "\n")
} else {
  jobs <- expand.grid(arm = c("base", "k3", "cuts100", "m200_a30"), n = c(1000L, 10000L), setting = c("regression", "classification"), rep = seq_len(as.integer(args[2])), stringsAsFactors = FALSE)
  jobs <- jobs[!(jobs$setting == "regression" & jobs$arm == "cuts100") & !(jobs$setting == "classification" & jobs$arm == "k3"), ]
  for (i in seq_len(nrow(jobs))) {
    v <- system2("Rscript", c(self, "one", jobs$arm[i], jobs$setting[i], jobs$n[i]), stdout = TRUE)
    jobs[i, c("fit_seconds", "predict_seconds", "extra_peak_mb", "object_mb")] <- as.numeric(strsplit(grep("^COST", v, value = TRUE), " ")[[1]][2:5])
  }
  write.csv(jobs, args[1], row.names = FALSE)
  print(aggregate(cbind(fit_seconds, predict_seconds, extra_peak_mb, object_mb) ~ arm + n + setting, jobs, median), row.names = FALSE)
}
