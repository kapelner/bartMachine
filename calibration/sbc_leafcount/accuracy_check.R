# Accuracy sanity check of the leaf-count fix: 10-fold cross-validation RMSE and 95% prediction-interval coverage of
# bartMachine on a few of the calibration study's datasets (loaders as in ../run_study.R: read_regression), with the
# study's settings (200 trees, 4 chains, 250 burn-in, 1000 draws, dispersed starts, same fold split and seeds).
# Usage: Rscript accuracy_check.R <lib> <label> <out.csv> [datasets, comma-separated]
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; label <- args[2]; out <- args[3]
names_ <- if (length(args) >= 4) strsplit(args[4], ",")[[1]] else c("r_boston", "r_concretedata", "r_ozone")
options(java.parameters = c("-Xmx1500m", "--add-modules=jdk.incubator.vector", "-XX:ActiveProcessorCount=1"))
suppressPackageStartupMessages(library(bartMachine, lib.loc = lib))
set_bart_machine_num_cores(1, verbose = FALSE)
datasets_dir <- "/home/kapelner/workspace/bartMachine/datasets"
source(file.path(datasets_dir, "download_data.R"))
read_regression <- function(name) {   # as in ../run_study.R
  ensure_datasets(name, datasets_dir)
  d <- read.csv(file.path(datasets_dir, paste0(name, ".csv")), check.names = TRUE)
  d <- d[complete.cases(d), ]
  d[] <- lapply(d, function(col) if (is.character(col)) factor(col) else col)
  list(X = d[, -ncol(d), drop = FALSE], y = d[[ncol(d)]])
}
res <- list()
for (name in names_) {
  dd <- read_regression(name); X <- dd$X; y <- dd$y
  set.seed(700000L)
  fold <- sample(rep_len(seq_len(10), length(y)))
  for (k in 1:10) {
    tr <- fold != k
    t0 <- proc.time()[["elapsed"]]
    m <- bartMachine(X[tr, , drop = FALSE], y[tr], num_trees = 200, num_burn_in = 250, num_iterations_after_burn_in = 1000,
      dispersed_starts = TRUE, num_chains = 4L, seed = 700000L + k, verbose = FALSE)
    pred <- predict(m, X[!tr, , drop = FALSE]); pi <- calc_prediction_intervals(m, X[!tr, , drop = FALSE])
    res[[length(res) + 1]] <- data.frame(label = label, dataset = name, fold = k, n_test = sum(!tr),
      rmse = sqrt(mean((pred - y[!tr])^2)), cov_pi = mean(y[!tr] >= pi[, 1] & y[!tr] <= pi[, 2]),
      sigsq_mean = mean(get_sigsqs(m)), secs = proc.time()[["elapsed"]] - t0)
    write.csv(do.call(rbind, res), out, row.names = FALSE)
    rm(m); gc(verbose = FALSE)
  }
}
