#!/usr/bin/env Rscript
# Part (a): today's default and 200 trees with alpha = 0.3 on the new real data (sources.csv, fetch_new.R), at burn-in 250 or a long one.
# One unit = one arm at one burn-in on one fold; every arm sees the same folds and seeds. Ten folds per source are fixed by its seed, of which the first
# FOLDS are run. Metrics as in the first study (../common.R). Usage, through ../run_chunks.sh:
#   confirm_real.R <out dir> <repository root> <data dir> <regression|classification> <arm:burn-in,...> <folds, e.g. 1-5>
args <- commandArgs(trailingOnly = TRUE)
source(file.path(args[2], "calibration", "stationary_prior", "common.R"))
class <- args[4] == "classification"
runs <- strsplit(strsplit(args[5], ",")[[1]], ":"); f <- as.integer(strsplit(args[6], "-")[[1]]); folds <- f[1]:f[length(f)]
files <- sort(list.files(args[3], if (class) "^new_c_.*[.]rds$" else "^new_r_.*[.]rds$", full.names = TRUE))
data <- lapply(files, readRDS); names(data) <- vapply(data, `[[`, "", "name")
units <- list()
for (k in folds) for (r in runs) for (nm in names(data))
  units[[length(units) + 1]] <- list(name = nm, fold = k, arm = r[1], burn_in = as.integer(r[2]), n = length(data[[nm]]$y), id = paste(nm, k, r[1], r[2], sep = "__"))
units <- units[order(vapply(units, `[[`, 1L, "fold"), -vapply(units, `[[`, 1L, "n"))]
run_units(units, function(u) {
  d <- data[[u$name]]
  base_seed <- 1200000L + 100L * match(u$name, names(data)) + 50000L * class
  set.seed(base_seed); fold <- sample(rep_len(1:10, length(d$y))); tr <- fold != u$fold
  g <- if (class) classification_metrics else regression_metrics
  v <- g(d$X[tr, , drop = FALSE], d$y[tr], d$X[!tr, , drop = FALSE], d$y[!tr], NULL, u$arm, u$burn_in, base_seed + u$fold)
  data.frame(name = u$name, n = length(d$y), p = ncol(d$X), fold = u$fold, arm = u$arm, burn_in = u$burn_in, metric = names(v), value = unname(v))
}, args[1])
