#!/usr/bin/env Rscript
# What the time of one refit goes into. See README.md here.
#   R_LIBS=<private install> scripts/dev/compute_slot.sh --threads 1 Rscript calibration/quantile_bart/bootstrap/profile.R
# Medians of 15 runs in ms, one thread, 0.95 quantile, skewed noise, 500 test rows. setup: a fit of 2 chains with one iteration each, which is nearly all checks, the
# model matrix and the regression behind the prior. nothing_kept: the iterations of the ordinary fit, but only one draw per chain is kept.
here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
source(file.path(here, "simulation.R"))
ms <- function(f) { gc(FALSE); 1000 * median(replicate(15, system.time(f())[["elapsed"]])) }
out <- NULL
for (n in c(500L, 2000L)) {
  d <- simulate("skewed", n, 42L)
  build <- function(..., run_in_sample = FALSE) bartMachine(d$X, d$y, num_burn_in = 250, seed = 1, verbose = FALSE, quantile = 0.95, run_in_sample = run_in_sample, ...)
  m <- build(num_samples = 1000, num_chains = 2)
  i <- 0
  other <- function() { i <<- i + 1; test[1, 1] <- i / 100; test }  # new rows every time: predictions are cached
  setup <- ms(function() bartMachine(d$X, d$y, num_burn_in = 0, num_samples = 2, num_chains = 2, seed = 1, verbose = FALSE, quantile = 0.95, run_in_sample = FALSE))
  out <- rbind(out, data.frame(n, setup, ordinary = ms(function() build(num_samples = 1000, num_chains = 2)),
    with_statistics = ms(function() build(num_samples = 1000, num_chains = 2, run_in_sample = TRUE)), short = ms(function() build(num_samples = 250, num_chains = 1)),
    nothing_kept = ms(function() bartMachine(d$X, d$y, num_burn_in = 749, num_samples = 2, num_chains = 2, seed = 1, verbose = FALSE, quantile = 0.95, run_in_sample = FALSE)),
    predict = ms(function() predict(m, other(), verbose = FALSE)), model_MB = as.numeric(object.size(m)) / 1e6))
}
print(out, digits = 3, row.names = FALSE)
