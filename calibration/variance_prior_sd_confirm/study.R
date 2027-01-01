#!/usr/bin/env Rscript
# variance_prior_sd = 1 against the default 1.5 of heteroskedastic = TRUE, on data that no study of the question has used. analyze.R holds the rule, fixed before any result.
# Real data: those of sources.csv (fetch.R), random splits, at most 2000 rows each, 75% training; 100 splits of a data set with fewer than 1000 rows, 40 of the others.
# Simulations: 24 problems below, 60 replicates, 300 and 1200 training rows, 1000 test rows; 8 correlated predictors with uniform margins and 2 binary ones.
# Fits (4 chains, 250 burn-in, 1000 draws, k = 2, 50 variance trees, one thread), with the same seed and rows within a replicate, with 50 and with 200 mean trees:
#   a constant variance (a reference), 1, 1.5, and 1.5 with another seed ("again": what chance alone does to every measure)
# Usage, from the root of the repository: study.R <library> <data directory of fetch.R> <out directory> <shard> <shards> [processes] [share of the replicates, 1]
# Shard i of n (from 1) does every n-th replicate from the i-th on. One .rds per problem and replicate. ONLY: a regular expression of the problems.
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; data_dir <- args[2]; out_dir <- args[3]; shard <- as.integer(args[4]); shards <- as.integer(args[5])
processes <- if (length(args) > 5) as.integer(args[6]) else 4L; share <- if (length(args) > 6) as.numeric(args[7]) else 1
stopifnot(shard >= 1, shard <= shards)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths())))
engine <- asNamespace("bartMachine")
set_bart_machine_num_cores(1, verbose = FALSE)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

draw_x <- function(n) { z <- matrix(rnorm(8 * n), n) * sqrt(0.6) + rnorm(n) * sqrt(0.4); cbind(pnorm(z), rbinom(n, 1, 0.5), rbinom(n, 1, 0.3)) }  # columns 9 and 10 are binary
waves <- function(x) 6 * x[, 1] + 3 * cos(2 * pi * x[, 2]) + 3 * x[, 9] * x[, 3]
order_f <- function(x) 6 * (x[, 1] > x[, 2]) * x[, 3] + 5 * x[, 4]^2 - 3 * x[, 9]
sigmoid <- function(x) 9 * plogis(8 * (x[, 1] + x[, 2] - 1)) + 3 * x[, 5]
flat <- function(sd) function(x) rep(sd, nrow(x))
sims <- list(
  constant_a = list("constant", waves, flat(1)),
  constant_b = list("constant", order_f, flat(2.5)),
  groups = list("varying", waves, function(x) ifelse(x[, 9] == 1, 1.8, 0.6)),                    # two groups, 3 to 1
  product = list("varying", order_f, function(x) 0.4 * exp(2 * x[, 4] * x[, 6])),                # 0.4 to 3, an interaction
  ridge = list("varying", sigmoid, function(x) 0.5 + 2 * abs(x[, 1] + x[, 7] - 1)),              # 0.5 to 2.5, not along an axis
  root_mean = list("varying", waves, function(x) 0.4 + 0.6 * sqrt(waves(x) + 3)),                # 0.4 to 2.5, with the mean
  apart = list("varying", sigmoid, function(x) 1 + 0.8 * sin(2 * pi * x[, 8])),                  # 0.2 to 1.8, a predictor that the mean does not use
  jump_1 = list("jump", function(x) order_f(x) + 20 * (x[, 8] > 0.99), flat(1)),                 # 1% of the rows
  jump_2 = list("jump", function(x) sigmoid(x) + 12 * (x[, 6] < 0.02), flat(1)),
  jump_5 = list("jump", function(x) waves(x) - 12 * (x[, 9] == 1 & x[, 7] > 0.9), flat(1)),
  both_5 = list("both", function(x) sigmoid(x) - 12 * (x[, 9] == 1 & x[, 7] > 0.9), function(x) 0.5 + 1.5 * x[, 3]),
  both_3 = list("both", function(x) waves(x) + 15 * (x[, 7] > 0.97), function(x) ifelse(x[, 7] > 0.97, 3, 1)))  # the rows of the jump are the noisy ones
SIM_N <- c(300, 1200); SIM_REPS <- 60

files <- list.files(data_dir, "[.]rds$"); data <- setNames(lapply(file.path(data_dir, files), readRDS), sub("[.]rds$", "", files))
jobs <- rbind(
  expand.grid(rep = seq_len(ceiling(share * SIM_REPS)), n = SIM_N, problem = names(sims), kind = "sim", stringsAsFactors = FALSE),
  do.call(rbind, lapply(names(data), function(p) data.frame(rep = seq_len(ceiling(share * if (length(data[[p]]$y) < 1000) 100 else 40)), n = NA, problem = p, kind = "real"))))
jobs$id <- ifelse(jobs$kind == "sim", paste0("sim-", jobs$problem, "-", jobs$n), paste0("real-", jobs$problem))
stopifnot(!anyDuplicated(jobs[c("id", "rep")]))
jobs <- jobs[grepl(Sys.getenv("ONLY", "."), jobs$id), ]
jobs <- jobs[seq(shard, nrow(jobs), by = shards), ]

make_data <- function(job) {
  set.seed(strtoi(substr(tools::md5sum(bytes = charToRaw(paste("confirm", job$id, job$rep))), 1, 7), 16L))
  if (job$kind == "sim") {
    s <- sims[[job$problem]]; x <- draw_x(job$n + 1000); f <- s[[2]](x); sd <- s[[3]](x)
    return(list(group = s[[1]], domain = "sim", x = x, y = f + sd * rnorm(nrow(x)), truth = f, noise_sd = sd, train = seq_len(job$n), rows = NA))
  }
  d <- data[[job$problem]]; keep <- sample(length(d$y), min(length(d$y), 2000))
  list(group = if (d$tied) "tied" else "real", domain = d$kind, x = d$x[keep, , drop = FALSE], y = d$y[keep], train = sort(sample(length(keep), round(0.75 * length(keep)))), rows = length(d$y))
}

settings <- merge(data.frame(value = c("constant", "1", "1.5", "again"), sd = c(NA, 1, 1.5, 1.5)), data.frame(num_trees = c(50, 200)))
# the CRPS of a sample of the predictive distribution (rows of z) at y
crps_sample <- function(z, y) vapply(seq_along(y), function(i) { v <- sort(z[i, ]); n <- length(v); mean(abs(v - y[i])) - sum((2 * seq_len(n) - n - 1) * v) / n^2 }, 0)
fit <- function(d, s, seed) {
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X))); y <- d$y[-d$train]; hetero <- !is.na(s$sd)
  given <- list(X[d$train, , drop = FALSE], d$y[d$train], num_trees = s$num_trees, num_chains = 4, seed = seed + if (s$value == "again") 50L else 0L, verbose = FALSE, run_in_sample = FALSE)
  secs <- system.time(m <- do.call(bartMachine, c(given, if (hetero) list(heteroskedastic = TRUE, variance_prior_sd = s$sd))))[["elapsed"]]
  at <- engine$prepare_prediction_data(m, X[-d$train, , drop = FALSE])
  if (hetero) { p <- engine$additions_posterior(m, at); f <- p$draws; v <- p$noise_variance } else {
    f <- engine$posterior_draws(m, at); v <- matrix(m$fit$kept_sigsqs, nrow(f), ncol(f), byrow = TRUE)
  }
  sd <- sqrt(v); l <- dnorm(y, f, sd, log = TRUE); top <- do.call(pmax, as.data.frame(l))
  ends <- engine$bart_mixture_intervals_cpp(f, v, 0.95, 1L)
  set.seed(seed); z <- f + sd * rnorm(length(f))  # the same normal draws for every fit of the replicate
  rows <- list(y_hat = rowMeans(f), s = rowMeans(sd), ln = 100 * (top + log(rowMeans(exp(l - top)))), crps = crps_sample(z, y), inside = 100 * (ends[, 1] <= y & y <= ends[, 2]), width = ends[, 2] - ends[, 1])
  if (!is.null(d[["truth"]])) { ci <- do.call(cbind, engine$bart_summarize_rows_cpp(f, 0.95, 1L)[c("lower", "upper")]); truth <- d[["truth"]][-d$train]; rows$inside_f <- 100 * (ci[, 1] <= truth & truth <= ci[, 2]) }
  list(rows = rows, secs = secs, nonfinite = sum(!is.finite(f)) + sum(!is.finite(v)) + sum(!is.finite(unlist(rows))))
}
# one line per fit; the log density of a row against that of 1.5 with as many trees, without the 5% of the rows at either end
summarize <- function(d, fits) {
  y <- d$y[-d$train]; truth <- d[["truth"]][-d$train]; noise <- d[["noise_sd"]][-d$train]
  do.call(rbind, lapply(seq_along(fits), function(i) {
    r <- fits[[i]]$rows; same <- which(settings$num_trees == settings$num_trees[i]); of <- function(value) fits[[same[settings$value[same] == value]]]$rows
    out <- data.frame(settings[i, ], secs = fits[[i]]$secs, nonfinite = fits[[i]]$nonfinite, rmse = sqrt(mean((r$y_hat - y)^2)), crps = mean(r$crps), ln = mean(r$ln), ln_trimmed = mean(r$ln - of("1.5")$ln, trim = 0.05),
      cover = mean(r$inside), width = mean(r$width), low = NA_real_, mid = NA_real_, high = NA_real_, rmse_f = NA_real_, cover_f = NA_real_, rmse_ln_s = NA_real_)
    # thirds of the noise: the true one, or else that of the geometric mean of s(x) at 1 and at 1.5, which favors neither
    by <- if (is.null(noise)) of("1")$s * of("1.5")$s else if (length(unique(noise)) > 1) noise
    if (!is.null(by)) out[c("low", "mid", "high")] <- tapply(r$inside, cut(rank(by, ties.method = "first"), 3, labels = FALSE), mean)
    if (!is.null(truth)) { out$rmse_f <- sqrt(mean((r$y_hat - truth)^2)); out$cover_f <- mean(r$inside_f); out$rmse_ln_s <- sqrt(mean((log(r$s) - log(noise))^2)) }
    out
  }))
}

failed <- 0; order <- order(-settings$num_trees, settings$value == "constant")
for (j in seq_len(nrow(jobs))) {
  job <- jobs[j, ]; file <- file.path(out_dir, sprintf("%s-rep%d.rds", job$id, job$rep)); if (file.exists(file)) next
  start <- proc.time()[["elapsed"]]; d <- make_data(job)
  fits <- vector("list", nrow(settings))
  fits[order] <- parallel::mclapply(order, function(i) tryCatch(fit(d, settings[i, ], 100L * job$rep + 7L), error = function(e) conditionMessage(e)), mc.cores = processes, mc.preschedule = FALSE)
  ok <- vapply(fits, is.list, NA)
  if (!all(ok)) {
    failed <- failed + sum(!ok); cat("FAILED", job$id, "rep", job$rep, ":", paste(unique(vapply(fits[!ok], function(e) paste(as.character(e), collapse = " "), "")), collapse = "; "), "\n"); next
  }
  saveRDS(cbind(id = job$id, group = d$group, domain = d$domain, rep = job$rep, n = length(d$train), p = ncol(d$x), rows = d$rows, sha = Sys.getenv("GITHUB_SHA"), summarize(d, fits), row.names = NULL), file)
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", job$id, job$rep, j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
cat("RESULT variance-prior-sd-confirm shard", shard, "of", shards, if (failed) "fail" else "ok", nrow(jobs), "replicates,", failed, "failed fits\n")
quit(status = as.integer(failed > 0))
