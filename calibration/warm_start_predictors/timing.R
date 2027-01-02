#!/usr/bin/env Rscript
# Time of one chain, alone on its machine, one thread; the arms in a new random order in each of 3 rounds, the smallest time of each. Usage: timing.R <data> <out> <stage> <shard> <shards> [arms]
# warm: 5 (or 2) warm iterations and 1 draw less the same without a warm start. whole: a chain with 250 iterations of burn-in and 250 draws (375 for a binary response), what each of 4 chains does by default. whole1: 1,000 (1,500) draws, the only chain on 1 core.
a <- commandArgs(trailingOnly = TRUE); DATA <- a[1]; source("calibration/warm_start_predictors/setup.R"); dir.create(a[2], showWarnings = FALSE); set_bart_machine_num_cores(1, verbose = FALSE)
arms <- if (length(a) > 5) strsplit(a[6], ",")[[1]] else names(ARMS); u <- units_of(a[3], 1L)$data; u <- u[seq_along(u) %% as.integer(a[5]) == as.integer(a[4]) - 1]; set.seed(as.integer(a[4]))
for (name in u) { d <- get_data(name, 90L); S <- if (d$type == "bin") 1500L else 1000L; invisible(fit(d, 0L, 1L, 1L, 5L, 1L)); r <- NULL
  for (round in 1:3) for (arm in sample(arms)) { w <- use_arm(arm); time <- function(burn, draws) { gc(FALSE); system.time(fit(d, w, 90L + round, 1L, burn, draws))[["elapsed"]] }
    r <- rbind(r, data.frame(data = name, type = d$type, n = nrow(d$X), p = ncol(d$X), round = round, arm = arm, start = time(5L, 1L), whole = time(250L, S %/% 4L), whole1 = if (round == 1) time(250L, S) else NA)) }
  write.csv(r, file.path(a[2], paste0("timing__", name, ".csv")), row.names = FALSE); cat(name, "\n") }
