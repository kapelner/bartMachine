#!/usr/bin/env Rscript
# Which part of the start of an update under drift costs the accuracy? The last of 5 chunks is taken in from the same model of the first 4 (burn-in 50 each) in several ways, and
# every iteration is kept, so that one run gives the result of every burn-in. Needs the library with experiment.patch. Usage: mechanism.R <reps> <iterations per chain>
args <- commandArgs(TRUE); source(file.path(Sys.getenv("RUN_DIR"), "code", "common.R")); N <- as.integer(args[2])
burns <- c(25, 50, 100, 250, 500, 1000, 2000, 3000, 4500, 9500)
starts <- list(as_is = c(), hold_100 = c(DRIFT_HOLD = 100), stumps = c(DRIFT_STUMPS = 1), stumps_hold_100 = c(DRIFT_STUMPS = 1, DRIFT_HOLD = 100),
  warm_5 = c(DRIFT_WARM = 5), warm_5_hold_25 = c(DRIFT_WARM = 5, DRIFT_HOLD = 25))
with_env <- function(vars, expr) { if (length(vars)) { do.call(Sys.setenv, as.list(vars)); on.exit(Sys.unsetenv(names(vars))) }; expr }
run_tasks(expand.grid(order = c("V1", "V10", "random", "one_update"), rep = seq_len(as.integer(args[1])), stringsAsFactors = FALSE), function(t) {
  d <- simulate(20000 + t$rep); by <- if (t$order == "random") NULL else if (t$order == "one_update") "V1" else t$order
  chunk <- chunks_of(d, 5, by); if (t$order == "one_update") chunk <- list(unlist(chunk[1:4]), chunk[[5]])
  r <- list(); add <- function(arm, sparse, m) r[[length(r) + 1]] <<- cbind(arm, sparse, m)
  for (sparse in c(TRUE, FALSE)) {
    old <- before_last(d, chunk, seed = t$rep, sparse = sparse)
    for (arm in if (!sparse) c("as_is", "warm_5") else if (t$order %in% c("V1", "one_update")) names(starts) else "as_is")
      add(arm, sparse, measure(with_env(starts[[arm]], follow(old, d, chunk[[length(chunk)]], N, t$rep + 9)), d, burns))
    if (t$order == "V1") { m <- measure(bartMachine(d$X, d$y, num_chains = 4, num_burn_in = 250, num_samples = 4 * (N - 249), seed = t$rep, sparse = sparse), d, c(0, burns[burns > 250] - 250)); m$burn <- m$burn + 250; add("full", sparse, m) }
  }
  do.call(rbind, r)
})
