#!/usr/bin/env Rscript
# LOOKED AT AFTERWARDS, outside of the study and its rule: OpenML data 44055 (analcatdata_supreme, 70% equal responses), on which the study of variance_prior_sd = 1
# (calibration/variance_prior_sd_confirm) saw the heteroskedastic model break down. That finding was known before this script was written, so it is a case for tracing, not evidence for the rule.
# The settings of study.R on 20 random splits, and the variance trees taken apart as in compensation.R at the held-out row with the largest s.
# Usage, from the root: supreme.R <library with floor_prototype.patch> <directory for the results> <shard> <shards> [processes] [splits]
args <- commandArgs(trailingOnly = TRUE); lib <- args[1]; out_dir <- args[2]; shard <- as.integer(args[3]); shards <- as.integer(args[4])
processes <- if (length(args) > 4) as.integer(args[5]) else 4L; splits <- if (length(args) > 5) as.integer(args[6]) else 20L
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths()))); engine <- asNamespace("bartMachine"); set_bart_machine_num_cores(1, verbose = FALSE); dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
take <- function(file, names) for (e in as.list(parse(file))) if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% names) eval(e, globalenv())
take("calibration/run_study.R", c("EXTERNAL_MAX_N", "with_retries", "download_to_temp", "read_arff", "clean_external", "openml"))
take("calibration/hetero_noise_floor/study.R", c("setting", "settings", "crps_sample", "evaluate")); take("calibration/hetero_noise_floor/compensation.R", "leaves")
about <- openml("data", 44055)$data_set_description; raw <- read_arff(download_to_temp(about$url, ".arff")); target <- "Log_exposure"
raw <- raw[setdiff(names(raw), c(about$ignore_attribute, about$row_id_attribute))]; stopifnot(length(target) == 1, target %in% names(raw)); cat(about$name, "response", target, "\n")
d <- clean_external(raw[setdiff(names(raw), target)], as.numeric(as.character(raw[[target]])), 944055L); all <- list(x = unname(engine$pre_process_training_data(d$X)$data), y = d$y)
trace <- function(d, floor, seed) {  # the draw whose largest s is the median among the draws, and the one with the largest
  X <- as.data.frame(d$x); tr <- d$train; y <- d$y; if (floor > 0) Sys.setenv(BART_NOISE_FLOOR = floor) else Sys.unsetenv("BART_NOISE_FLOOR")
  m <- bartMachine(X[tr, ], y[tr], heteroskedastic = TRUE, num_chains = 4, seed = seed, run_in_sample = FALSE, verbose = FALSE); F <- m$fit$second_forest
  v <- engine$additions_posterior(m, engine$prepare_prediction_data(m, X))$noise_variance; tie <- as.numeric(names(which.max(table(y[tr])))); is_tie <- seq_along(y) %in% tr & y == tie; test <- setdiff(seq_along(y), tr)
  top <- apply(v[test, ], 2, max); do.call(rbind, lapply(c(which.min(abs(top - median(top))), which.max(top)), function(i) { b <- test[which.max(v[test, i])]; L <- lapply(0:49, function(t) leaves(F, (i - 1) * 50 + t, d$x)); V <- sapply(L, `[[`, "value")
    data.frame(floor = floor, s = sqrt(v[b, i]) / sd(y[tr]), s_train = sqrt(max(v[tr, i])) / sd(y[tr]), median_tie = sqrt(median(v[is_tie, i])) / sd(y[tr]), plus = sum(pmax(V[b, ], 0)), minus = sum(pmin(V[b, ], 0)), other_plus = mean(rowSums(pmax(V[tr[!is_tie[tr]], ], 0))), other_minus = mean(rowSums(pmin(V[tr[!is_tie[tr]], ], 0))),
      with_ties = sum(sapply(L, function(l) any(is_tie & l$slot == l$slot[b]))), same_x = sum(colSums(t(d$x[tr, ]) == d$x[b, ]) == ncol(d$x))) }))
}
failed <- 0
for (rep in seq(shard, splits, by = shards)) { set.seed(944055L + rep); keep <- sample(length(all$y), min(length(all$y), 2000)); s <- list(x = all$x[keep, , drop = FALSE], y = all$y[keep], train = sort(sample(length(keep), round(0.75 * length(keep)))))
  X <- as.data.frame(s$x); sigma0_sq <- bartMachine(X[s$train, ], s$y[s$train], num_trees = 1, num_burn_in = 1, num_samples = 1, num_chains = 1, seed = 1, run_in_sample = FALSE, verbose = FALSE)$sig_sq_est; seed <- 100L * rep + 11L
  tasks <- c(lapply(seq_len(nrow(settings)), function(i) function() evaluate(s, settings[i, ], seed, sigma0_sq)), list(function() trace(s, 0, seed), function() trace(s, 0.01, seed)))
  res <- parallel::mclapply(tasks, function(f) tryCatch(f(), error = function(e) conditionMessage(e)), mc.cores = processes, mc.preschedule = FALSE); ok <- vapply(res, is.data.frame, NA); failed <- failed + sum(!ok); if (!all(ok)) print(res[!ok]); k <- seq_len(nrow(settings))
  saveRDS(list(rep = rep, top_share = max(table(s$y[s$train])) / length(s$train), scores = do.call(rbind, res[k][ok[k]]), trace = do.call(rbind, res[-k][ok[-k]])), file.path(out_dir, sprintf("supreme-%d.rds", rep))); cat("split", rep, "done\n") }
cat("RESULT supreme shard", shard, if (failed) "fail" else "ok", failed, "failed\n"); quit(status = as.integer(failed > 0))
