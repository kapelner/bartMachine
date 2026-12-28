#!/usr/bin/env Rscript
# Do the bootstrap and half-sampling give usable 95% intervals for the quantiles of quantile BART (quantile = p)? See README.md here.
#   R_LIBS=<private install> scripts/dev/run_copy.sh <parent> calibration/quantile_bart/bootstrap/study.R <out.rds> [replicates = 40] [first replicate = 1]
# Per replicate and cell: an ordinary fit with its credible intervals, and 100 resamples of either kind with two refits each that differ in the seed only.
source(file.path(Sys.getenv("RUN_DIR"), "code", "simulation.R"))
args <- commandArgs(trailingOnly = TRUE)
replicates <- if (length(args) > 1) as.integer(args[2]) else 40L
first <- if (length(args) > 2) as.integer(args[3]) else 1L
REFIT <- c(250, 250, 1)      # chosen in the pilot
B <- 100L                    # resamples, with two refits each
METHODS <- c("bootstrap", "half")
SIZES <- c(25L, 50L, 100L)   # the resamples used, for the question of how many are needed

summary_of <- function(f1, f2, b) {
  f1 <- f1[, seq_len(b)]; f2 <- f2[, seq_len(b)]
  all <- cbind(f1, f2)
  q <- apply(all, 1, quantile, c(0.025, 0.975), names = FALSE)
  data.frame(mean = rowMeans(all), raw = row_vars(all), mc = rowMeans((f1 - f2)^2) / 2,          # the noise of one refit
    between = rowSums((f1 - rowMeans(f1)) * (f2 - rowMeans(f2))) / (b - 1), low = q[1, ], high = q[2, ])  # the covariance of the pairs, which has no noise in it on average
}

one <- function(noise, n, r, p) {
  d <- simulate(noise, n, 9300000L + 10000L * r + n)  # seeds that the pilot did not use
  started <- proc.time()[3]
  m <- fit(d, seq_len(n), p, ORDINARY, r)
  at <- bart_machine_get_posterior(m, test)$y_hat_posterior_samples
  ci <- apply(at, 1, quantile, c(0.025, 0.975), names = FALSE)
  out <- data.frame(noise, n, replicate = r, quantile = p, row = seq_len(nrow(test)), truth = true_quantile(noise, p), f = rowMeans(at), lower = ci[1, ], upper = ci[2, ], post = apply(at, 1, var))
  out$seconds_ordinary <- proc.time()[3] - started
  # the noise of the estimate that is reported: that of one of its two chains, halved
  out$mc_f <- row_vars(over(data.frame(s = 1:12), function(t) estimate(d, seq_len(n), p, c(250, 500, 1), 500000L + 100L * r + t$s))) / 2
  for (how in METHODS) {
    tasks <- expand.grid(b = seq_len(B), s = 1:2)
    started <- proc.time()[3]
    f <- over(tasks, function(t) {
      set.seed(1000L * r + t$b)
      estimate(d, RESAMPLING[[how]]$rows(n), p, REFIT, 1000L * t$b + 7L * r + 500L * t$s)
    })
    out[[paste0(how, "_seconds")]] <- (proc.time()[3] - started) * workers / nrow(tasks)
    for (b in SIZES) {
      s <- summary_of(f[, tasks$s == 1], f[, tasks$s == 2], b)
      names(s) <- paste(how, b, names(s), sep = "_")
      out <- cbind(out, s)
    }
  }
  out
}

out <- list()
for (r in first - 1L + seq_len(replicates)) {
  for (n in c(500L, 2000L)) for (noise in names(errors)) for (p in c(0.05, 0.5, 0.95)) {
    if (noise == "normal" && p < 0.5) next  # symmetric
    out[[length(out) + 1]] <- one(noise, n, r, p)
  }
  saveRDS(do.call(rbind, out), args[1])  # whole replicates only
  message("replicate ", r, " done after ", round(proc.time()[3]), " s")
}
