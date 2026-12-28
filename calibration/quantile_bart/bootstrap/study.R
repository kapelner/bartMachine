#!/usr/bin/env Rscript
# Do the bootstrap and half-sampling give usable 95% intervals for the quantiles of quantile BART (quantile = p)? See README.md here.
#   R_LIBS=<private install> scripts/dev/run_copy.sh <parent> calibration/quantile_bart/bootstrap/study.R <out.rds> [default|shortcuts] [replicates = 40] [first replicate = 1]
# default: every refit is an ordinary fit (250 burn-in iterations, 1,000 draws, 2 chains) to n records drawn with replacement. The two chains of a refit give its Monte Carlo noise,
#   so no second refit is needed for that. 100 refits, and 200 for the 0.95 quantile with 500 records.
# shortcuts: refits of one chain with 250 + 250 iterations, to n records drawn with replacement (bootstrap) and to half of the records without (half). 100 resamples of either kind
#   with two refits each, which differ in the seed only.
# Both use the same data in the same replicate.
source(file.path(Sys.getenv("RUN_DIR"), "code", "simulation.R"))
args <- commandArgs(trailingOnly = TRUE)
mode <- match.arg(if (length(args) > 1) args[2] else "default", c("default", "shortcuts"))
replicates <- if (length(args) > 2) as.integer(args[3]) else 40L
first <- if (length(args) > 3) as.integer(args[4]) else 1L
SHORT <- c(250, 250, 1)          # chosen in the pilot
SIZES <- c(25L, 50L, 100L, 200L) # the resamples used, for the question of how many are needed

# f1, f2: rows x resamples, the two estimates per resample: those of the two refits, or of the two chains of one refit
summary_of <- function(f1, f2, chains) {
  refits <- if (chains) (f1 + f2) / 2 else cbind(f1, f2)
  q <- apply(refits, 1, quantile, c(0.025, 0.975), names = FALSE)
  data.frame(mean = rowMeans(refits), raw = row_vars(refits), mc = rowMeans((f1 - f2)^2) / (if (chains) 4 else 2),  # the noise of one refit
    between = rowSums((f1 - rowMeans(f1)) * (f2 - rowMeans(f2))) / (ncol(f1) - 1), low = q[1, ], high = q[2, ])  # the covariance of the pairs, which has no noise in it on average
}

one <- function(noise, n, r, p) {
  d <- simulate(noise, n, 9300000L + 10000L * r + n)  # seeds that the pilot did not use
  started <- proc.time()[3]
  m <- fit(d, seq_len(n), p, ORDINARY, r)
  at <- bart_machine_get_posterior(m, test)$y_hat_posterior_samples
  ci <- apply(at, 1, quantile, c(0.025, 0.975), names = FALSE)
  out <- data.frame(noise, n, replicate = r, quantile = p, row = seq_len(nrow(test)), truth = true_quantile(noise, p), f = rowMeans(at), lower = ci[1, ], upper = ci[2, ], post = apply(at, 1, var))
  out$seconds_ordinary <- proc.time()[3] - started
  # the noise of the estimate that is reported: from its own two chains, and accurately from 12 more chains
  one_chain <- seq_len(ncol(at) / 2)
  out$mc_own <- (rowMeans(at[, one_chain]) - rowMeans(at[, -one_chain]))^2 / 4
  out$mc_f <- row_vars(over(data.frame(s = 1:12), function(t) estimate(d, seq_len(n), p, c(250, 500, 1), 500000L + 100L * r + t$s))) / 2
  for (how in if (mode == "default") "default" else c("bootstrap", "half")) {
    B <- if (mode == "default" && n == 500 && p == 0.95) 200L else 100L
    started <- proc.time()[3]
    if (mode == "default") {
      f <- over(data.frame(b = seq_len(B)), function(t) {
        set.seed(1000L * r + t$b)
        by_chain(d, RESAMPLING$bootstrap$rows(n), p, ORDINARY, 1000L * t$b + 7L * r)
      }, 2 * nrow(test))
      f1 <- f[seq_len(nrow(test)), ]; f2 <- f[-seq_len(nrow(test)), ]
    } else {
      tasks <- expand.grid(b = seq_len(B), s = 1:2)
      f <- over(tasks, function(t) {
        set.seed(1000L * r + t$b)
        estimate(d, RESAMPLING[[how]]$rows(n), p, SHORT, 1000L * t$b + 7L * r + 500L * t$s)
      })
      f1 <- f[, tasks$s == 1]; f2 <- f[, tasks$s == 2]
    }
    out[[paste0(how, "_seconds")]] <- (proc.time()[3] - started) * workers / (if (mode == "default") B else nrow(tasks))
    for (b in SIZES) {
      s <- summary_of(f1[, seq_len(min(b, B))], f2[, seq_len(min(b, B))], mode == "default")
      if (b > B) s[] <- NA
      names(s) <- paste(how, b, names(s), sep = "_")
      out <- cbind(out, s)
    }
  }
  out
}

cells <- data.frame(noise = c("skewed", "normal", "skewed", "skewed", "normal"), p = c(0.95, 0.95, 0.5, 0.05, 0.5))  # the most important first
out <- list()
for (r in first - 1L + seq_len(replicates)) {
  for (n in c(500L, 2000L)) for (i in seq_len(nrow(cells))) out[[length(out) + 1]] <- one(cells$noise[i], n, r, cells$p[i])
  saveRDS(do.call(rbind, out), args[1])  # whole replicates only
  message("replicate ", r, " done after ", round(proc.time()[3]), " s")
}
