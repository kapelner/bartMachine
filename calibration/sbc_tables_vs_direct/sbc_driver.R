# Standalone reproduction of calibration/run_study.R run_sbc(), plus sigma^2 and interval summaries.
# Usage: Rscript sbc_driver.R <lib> <rep_from> <rep_to> <cores> <num_rand_samps_in_library> <out.csv>
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; r_from <- as.integer(args[2]); r_to <- as.integer(args[3]); cores <- as.integer(args[4])
nlib <- as.numeric(args[5]); out <- args[6]
options(java.parameters = c("-Xmx3g", "--add-modules=jdk.incubator.vector"))
suppressPackageStartupMessages(library(bartMachine, lib.loc = lib))
cat("loaded from", find.package("bartMachine"), "\n")
set_bart_machine_num_cores(cores, verbose = FALSE)
NUM_TREES <- 200; BURN_IN <- 250; ITER <- 1000
uniform_X <- function(n, p) data.frame(matrix(runif(n * p), n))
draw_prior_tree <- function(X, alpha = 0.95, beta = 2, sigma_mu) {
  out <- numeric(nrow(X))
  grow <- function(idx, depth) {
    splittable <- which(vapply(X[idx, , drop = FALSE], function(col) length(unique(col)) > 1, logical(1)))
    if (length(splittable) > 0 && runif(1) < alpha * (1 + depth)^(-beta)) {
      j <- splittable[sample.int(length(splittable), 1)]
      vals <- sort(unique(X[idx, j]))
      split <- vals[sample.int(length(vals) - 1, 1)]
      grow(idx[X[idx, j] <= split], depth + 1)
      grow(idx[X[idx, j] > split], depth + 1)
    } else {
      out[idx] <<- rnorm(1, 0, sigma_mu)
    }
  }
  grow(seq_len(nrow(X)), 0)
  out
}
L <- 99; p <- 10L
res <- list()
for (r in r_from:r_to) {
  t0 <- proc.time()[["elapsed"]]
  set.seed(500000L + r)
  n <- 250L; n_test <- 50L
  X_all <- uniform_X(n + n_test, p)
  sigma_mu <- 0.5 / (2 * sqrt(NUM_TREES))
  f_all <- Reduce(`+`, lapply(seq_len(NUM_TREES), function(t) draw_prior_tree(X_all, sigma_mu = sigma_mu)))
  sigma <- sd(f_all) * runif(1, 0.2, 1)
  X <- X_all[seq_len(n), ]; X_test <- X_all[n + seq_len(n_test), ]
  y <- f_all[seq_len(n)] + rnorm(n, sd = sigma)
  m <- bartMachine(X, y, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_iterations_after_burn_in = ITER,
    seed = 500000L + r, verbose = FALSE, num_rand_samps_in_library = nlib)
  full <- bart_machine_get_posterior(m, X_test)$y_hat_posterior_samples
  draws <- full[, round(seq(1, ncol(full), length.out = L)), drop = FALSE]
  f_test <- f_all[n + seq_len(n_test)]
  ranks <- rowSums(draws < f_test)
  lo <- apply(full, 1, quantile, 0.025); hi <- apply(full, 1, quantile, 0.975)
  s2 <- get_sigsqs(m)
  res[[length(res) + 1]] <- data.frame(rep = r, pt = seq_len(n_test), rank_f = ranks,
    cov95 = as.integer(f_test >= lo & f_test <= hi), width95 = hi - lo,
    sigma_true = sigma, sigsq_mean = mean(s2), sigsq_rank = mean(s2 < sigma^2),
    secs = proc.time()[["elapsed"]] - t0)
  write.csv(do.call(rbind, res), out, row.names = FALSE)
  rm(m); gc(verbose = FALSE)
}
