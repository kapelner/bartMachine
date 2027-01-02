#!/usr/bin/env Rscript
# Accuracy: a csv per data set and replicate, every arm on the same split. Usage: study.R <data> <out> <stage> <replicates> <shard> <shards> [arms, comma-separated], from the root of the repository.
a <- commandArgs(trailingOnly = TRUE); DATA <- a[1]; source("calibration/warm_start_predictors/setup.R"); dir.create(a[2], showWarnings = FALSE)
arms <- if (length(a) > 6) strsplit(a[7], ",")[[1]] else names(ARMS); u <- units_of(a[3], as.integer(a[4])); u <- u[seq_len(nrow(u)) %% as.integer(a[6]) == as.integer(a[5]) - 1, ]
one <- function(i) { set_bart_machine_num_cores(1, verbose = FALSE); d <- get_data(u$data[i], u$rep[i]); S <- if (d$type == "bin") 1500L else 1000L
  do.call(rbind, lapply(arms, function(arm) { t0 <- proc.time()
    v <- tryCatch({ m <- fit(d, use_arm(arm), 1000L * u$rep[i] + match(arm, names(ARMS)), 4L, 250L, S %/% 4L); t <- proc.time() - t0; c(metrics(m, d), failed = 0, cpu = t[[1]] + t[[2]]) },
      error = function(e) { message(u$data[i], " ", arm, ": ", conditionMessage(e)); c(failed = 1) })
    data.frame(data = u$data[i], type = d$type, rep = u$rep[i], n = nrow(d$X), p = ncol(d$X), arm = arm, metric = names(v), value = unname(v)) })) }
ok <- mclapply(seq_len(nrow(u)), function(i) tryCatch({ write.csv(one(i), file.path(a[2], sprintf("%s__%d.csv", u$data[i], u$rep[i])), row.names = FALSE); TRUE }, error = function(e) { message(u$data[i], ": ", conditionMessage(e)); FALSE }), mc.cores = detectCores(), mc.preschedule = FALSE)
cat(sum(vapply(ok, isTRUE, NA)), "of", nrow(u), "units written\n"); if (!all(vapply(ok, isTRUE, NA))) quit(status = 1)
