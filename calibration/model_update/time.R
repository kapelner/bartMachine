#!/usr/bin/env Rscript
# How much time an update saves against fitting all the data again: the same threads for both, in random order, nothing else in this slot.
# Usage: as study.R, with the arguments <burn-in of the update> <reps>. Writes RUN_DIR/time.csv
args <- commandArgs(TRUE); burn <- as.integer(args[1]); reps <- as.integer(args[2])
suppressMessages(library(bartMachine)); options(bartMachine.verbose = FALSE)
threads <- min(4L, as.integer(Sys.getenv("BARTMACHINE_THREADS", "2"))); set_bart_machine_num_cores(threads, verbose = FALSE)
rows <- list()
for (chains in c(4L, 1L)) for (n in c(1000, 5000, 20000)) for (classes in c(FALSE, TRUE)) {
  set.seed(n); X <- as.data.frame(matrix(runif(n * 10), n))
  f <- 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
  y <- if (classes) factor(runif(n) < pnorm((f - 14) / 5)) else f + rnorm(n)
  old <- seq_len(0.8 * n)
  first <- bartMachine(X[old, ], y[old], num_chains = chains, seed = 1)
  for (rep in seq_len(reps)) for (arm in sample(c("full", "update"))) {
    gc(FALSE)
    t <- system.time(if (arm == "full") bartMachine(X, y, num_chains = chains, seed = rep) else bart_machine_update(first, X[-old, ], y[-old], num_burn_in = burn, seed = rep))[["elapsed"]]
    rows[[length(rows) + 1]] <- data.frame(chains, threads = min(chains, threads), n, classes, rep, arm, burn, seconds = t)
  }
}
rows <- do.call(rbind, rows)
write.csv(rows, file.path(Sys.getenv("RUN_DIR", "."), "time.csv"), row.names = FALSE)
s <- aggregate(seconds ~ arm + classes + n + chains, rows, median); w <- reshape(s, idvar = c("classes", "n", "chains"), timevar = "arm", direction = "wide")
w$ratio <- w$seconds.update / w$seconds.full; print(w, digits = 3)
