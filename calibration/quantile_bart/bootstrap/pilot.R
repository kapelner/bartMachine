#!/usr/bin/env Rscript
# How short may a refit be, and does resampling with copies distort it? See README.md here.
#   R_LIBS=<private install> scripts/dev/run_copy.sh <parent> calibration/quantile_bart/bootstrap/pilot.R <out.rds> [data sets = 3] [resamples = 25]
# Per data set and setting of a refit: `resamples` resamples, each refitted with 3 seeds, which separates the Monte Carlo variance (between seeds) from that of the resampling.
source(file.path(Sys.getenv("RUN_DIR"), "code", "simulation.R"))
args <- commandArgs(trailingOnly = TRUE)
num_data <- if (length(args) > 1) as.integer(args[2]) else 3L
B <- if (length(args) > 2) as.integer(args[3]) else 25L
S <- 3L
settings <- list("50+50" = c(50, 50, 1), "100+100" = c(100, 100, 1), "250+250" = c(250, 250, 1), "250+500" = c(250, 500, 1), ordinary = ORDINARY)
plan <- rbind(expand.grid(resampling = c("bootstrap", "half", "none"), setting = names(settings), stringsAsFactors = FALSE), data.frame(resampling = "distinct", setting = "250+250"))
plan <- plan[!(plan$resampling == "half" & plan$setting == "ordinary"), ]
out <- list()
for (i in seq_len(num_data)) for (n in c(500L, 2000L)) for (noise in names(errors)) for (p in c(0.05, 0.5, 0.95)) {
  if (noise == "normal" && p < 0.5) next  # symmetric
  d <- simulate(noise, n, 7100000L + 1000L * i + n)  # seeds of the pilot only
  truth <- true_quantile(noise, p)
  for (j in seq_len(nrow(plan))) {
    how <- plan$resampling[j]; setting <- settings[[plan$setting[j]]]
    tasks <- if (how == "none") data.frame(b = 1L, s = seq_len(24L)) else expand.grid(s = seq_len(S), b = seq_len(B))
    started <- proc.time()[3]
    f <- over(tasks, function(t) {
      set.seed(100000L * i + t$b)
      rows <- if (how == "none") seq_len(n) else RESAMPLING[[how]]$rows(n)
      estimate(d, rows, p, setting, 1000L * t$b + t$s)
    })
    seconds <- proc.time()[3] - started
    if (how == "none") {
      mc <- row_vars(f); resampling <- NA
    } else {
      by_b <- lapply(seq_len(B), function(b) f[, tasks$b == b])
      mc <- Reduce(`+`, lapply(by_b, row_vars)) / B
      resampling <- (row_vars(vapply(by_b, rowMeans, numeric(nrow(test)))) - mc / S) * RESAMPLING[[how]]$factor
    }
    out[[length(out) + 1]] <- data.frame(data = i, n, noise, quantile = p, resampling = how, setting = plan$setting[j], row = seq_len(nrow(test)), truth, mean = rowMeans(f), mc,
      boot = resampling, seconds = seconds * workers / nrow(tasks), row.names = NULL)
  }
  saveRDS(do.call(rbind, out), args[1])
  message("data set ", i, ", n = ", n, ", ", noise, ", ", p, " done after ", round(proc.time()[3]), " s")
}
