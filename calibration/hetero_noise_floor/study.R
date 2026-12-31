#!/usr/bin/env Rscript
# A floor of 0.01 sigma_0 on the noise of heteroskedastic BART against no floor, on problems that calibration/hetero_noise_collapse did not use. The rule is in the header of analyze.R.
# The floor is that of calibration/hetero_noise_collapse/floor_prototype.patch: the variance is s^2(x) + (0.01 sigma_0)^2, sigma_0 the prior estimate of sigma.
# Simulations: 10 uniform predictors, 250 and 1000 training rows, 1000 test rows. Real data: fetch.R, random splits, 75% training, at most 2000 rows.
# Settings (4 chains, 250 burn-in, 1000 draws, 50 + 50 trees, one seed per replicate): constant variance; no floor; the floor; no floor with another seed (what chance does);
# both with a sigma_0 that is 10 times too large (hi) or too small (lo), by sig_sq_est; both with a burn-in of 2500 (long).
# Usage, from the root: study.R <library with the patch> <data directory of fetch.R> <out> <shard> <shards> [processes] [replicates]
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; data_dir <- args[2]; out_dir <- args[3]; shard <- as.integer(args[4]); shards <- as.integer(args[5])
processes <- if (length(args) > 5) as.integer(args[6]) else 4L; reps <- if (length(args) > 6) as.integer(args[7]) else 20L
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths())))
engine <- asNamespace("bartMachine"); set_bart_machine_num_cores(1, verbose = FALSE); dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

friedman <- function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5]
linear <- function(x) 4 * (x[, 1] + 2 * x[, 2] - x[, 3] + 0.5 * x[, 4])                      # -4 to 14
steps <- function(x) 5 * (x[, 1] > 0.5) + 5 * (x[, 2] > 0.3) * (x[, 3] > 0.6)
wave <- function(x) 6 * sin(2 * pi * x[, 1]) * x[, 2] + 4 * abs(x[, 3] - 0.4) + 3 * x[, 4] * x[, 5]
e <- function(x, sd = 1) sd * rnorm(nrow(x)); u <- function(x) runif(nrow(x))
sims <- list(
  ties = list(
    zeros_corner = function(x) ifelse(x[, 6] < 0.7 & x[, 7] < 0.7, 0, 10 + linear(x) + e(x)),             # half of the rows, a rectangle of two predictors
    zeros_diagonal = function(x) ifelse(x[, 6] + x[, 7] < 0.9, 0, 10 + linear(x) + e(x)),                 # 40%, an edge that no tree can follow exactly
    zeros_likely = function(x) ifelse(u(x) < plogis(12 * (x[, 6] - 0.4)), 0, 8 + wave(x) + e(x)),        # almost surely 0 on one side, almost never on the other
    seven = function(x) ifelse(x[, 6] < 0.45, 14, friedman(x) + e(x)),                                    # a value in the middle of the others
    plateaus = function(x) ifelse(x[, 6] < 0.25, 0, ifelse(x[, 6] < 0.5, 10, ifelse(x[, 6] < 0.75, 20, friedman(x) + e(x)))),
    top_coded = function(x) pmin(friedman(x) + e(x), 14),                                                 # half of the rows at the upper limit
    clipped = function(x) pmin(pmax(wave(x) + e(x), 1), 5),                                               # limits on both sides
    zip = function(x) rpois(nrow(x), ifelse(x[, 6] < 0.5, 0, exp(0.5 + x[, 1] + x[, 2]))),                # counts with structural zeros
    negbin = function(x) rnbinom(nrow(x), size = 0.7, mu = exp(-3 + 3 * x[, 1] + 1.5 * x[, 2])),          # overdispersed low counts
    claims = function(x) ifelse(u(x) < 0.9, 0, exp(1 + 2 * x[, 1] + 0.7 * rnorm(nrow(x))))),              # 90% zeros, the others skewed
  none = list(
    n_constant = function(x) friedman(x) + e(x),
    n_mean = function(x) linear(x) + e(x, 0.3 + 0.2 * (linear(x) + 4)),
    n_t3 = function(x) wave(x) + rt(nrow(x), 3),
    n_outliers = function(x) linear(x) + e(x) * ifelse(u(x) < 0.01, 300, 1),                              # sigma_0 is that of the outliers: 0.01 of it is a third of the noise
    n_sine = function(x) 20 * sin(4 * pi * x[, 1]) + e(x, 0.2),                                           # no line fits it: sigma_0 is 14, 0.01 of it close to the noise
    n_scales = function(x) exp(1 + 4 * x[, 1] + 2 * x[, 2] + 0.1 * rnorm(nrow(x))),                       # errors in per cent, responses over two orders of magnitude
    t_flat = function(x) ifelse(x[, 6] < 0.4, 5 + e(x, 0.002), 5 + linear(x) + e(x)),                     # truly tiny noise, a tenth of the floor, where f is flat
    t_step = function(x) ifelse(x[, 6] < 0.4, steps(x) + e(x, 0.002), steps(x) + e(x)),                   # and where trees can fit f exactly
    t_curve = function(x) ifelse(x[, 6] < 0.4, linear(x) + e(x, 0.002), linear(x) + e(x)),                # and where they cannot
    t_small = function(x) ifelse(x[, 6] < 0.4, 5 + e(x, 0.02), 5 + linear(x) + e(x))))                    # noise as large as the floor
tiny <- c("t_flat", "t_step", "t_curve", "t_small")
real <- sub("[.]rds$", "", list.files(data_dir, "[.]rds$")); stopifnot(length(real) == 47)
all_sims <- do.call(c, unname(sims)); ties_of <- rep(names(sims), lengths(sims)); names(ties_of) <- names(all_sims)
jobs <- rbind(expand.grid(rep = seq_len(reps), n = c(250, 1000), problem = names(all_sims), kind = "sim", stringsAsFactors = FALSE), expand.grid(rep = seq_len(reps), n = NA, problem = real, kind = "real", stringsAsFactors = FALSE))
jobs$id <- ifelse(jobs$kind == "sim", paste0("sim-", jobs$problem, "-", jobs$n), paste0("real-", jobs$problem)); stopifnot(!anyDuplicated(jobs[c("id", "rep")]))
jobs <- jobs[seq(shard, nrow(jobs), by = shards), ]
make_data <- function(job) {
  set.seed(300000L + 1000L * job$rep + sum(utf8ToInt(job$id)))
  if (job$kind == "sim") { x <- matrix(runif((job$n + 1000) * 10), ncol = 10); return(list(x = x, y = all_sims[[job$problem]](x), train = seq_len(job$n), group = ties_of[[job$problem]], inside = if (job$problem %in% tiny) x[, 6] < 0.4)) }
  d <- readRDS(file.path(data_dir, paste0(job$problem, ".rds"))); keep <- sample(length(d$y), min(length(d$y), 2000))
  list(x = d$x[keep, , drop = FALSE], y = d$y[keep], train = sort(sample(length(keep), round(0.75 * length(keep)))), group = if (d$ties) "ties" else "none")
}
setting <- function(name, hetero = TRUE, floor = 0, burn = 250, seed = 0, sigma = 1) data.frame(name, hetero, floor, burn, seed, sigma)
settings <- rbind(setting("constant", FALSE), setting("none"), setting("floor", floor = 0.01), setting("again", seed = 1), setting("hi_none", sigma = 10), setting("hi_floor", floor = 0.01, sigma = 10),
  setting("lo_none", sigma = 0.1), setting("lo_floor", floor = 0.01, sigma = 0.1), setting("long_none", burn = 2500), setting("long_floor", floor = 0.01, burn = 2500))
crps_sample <- function(z, y) vapply(seq_along(y), function(i) { v <- sort(z[i, ]); n <- length(v); mean(abs(v - y[i])) - sum((2 * seq_len(n) - n - 1) * v) / n^2 }, 0)
evaluate <- function(d, s, seed, sigma0_sq) {
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X))); y_tr <- d$y[d$train]; y <- d$y[-d$train]; sd_y <- sd(y_tr); h <- 0.05 * sd_y
  if (s$floor > 0) Sys.setenv(BART_NOISE_FLOOR = s$floor) else Sys.unsetenv("BART_NOISE_FLOOR")
  secs <- system.time(m <- do.call(bartMachine, c(list(X[d$train, , drop = FALSE], y_tr, num_burn_in = s$burn, num_chains = 4, seed = seed + 5000L * s$seed, run_in_sample = FALSE, verbose = FALSE),
    if (s$hetero) list(heteroskedastic = TRUE), if (s$sigma != 1) list(sig_sq_est = s$sigma^2 * sigma0_sq))))[["elapsed"]]
  Sys.unsetenv("BART_NOISE_FLOOR"); at <- engine$prepare_prediction_data(m, X[-d$train, , drop = FALSE])
  if (s$hetero) { p <- engine$additions_posterior(m, at); f <- p$draws; v <- p$noise_variance + s$floor^2 * m$fit$augmented$variance_base * diff(range(y_tr))^2 } else { f <- engine$posterior_draws(m, at); v <- matrix(m$fit$kept_sigsqs, nrow(f), ncol(f), byrow = TRUE) }
  sd <- sqrt(v); ends <- engine$bart_mixture_intervals_cpp(f, v, 0.95, 1L); set.seed(seed); z <- f + sd * rnorm(length(f)); crps <- crps_sample(z, y); inside <- ends[, 1] - 1e-9 * sd_y <= y & y <= ends[, 2] + 1e-9 * sd_y
  cell <- log(pmax(rowMeans(pnorm((y + h - f) / sd) - pnorm((y - h - f) / sd)), 1e-3)); low <- rowMeans(sd < 1e-3 * sd_y) > 0.5; r <- if (is.null(d$inside)) NULL else d$inside[-d$train]; w <- ends[, 2] - ends[, 1]
  data.frame(name = s$name, secs = secs, rmse = sqrt(mean((rowMeans(f) - y)^2)), crps = mean(crps), cell = 100 * mean(cell), cover = 100 * mean(inside), width = mean(w) / sd_y, width_median = median(w) / sd_y,
    max_s = max(sd) / sd_y, low_rows = 100 * mean(low), sigma0 = sqrt(sigma0_sq) * s$sigma / sd_y, crps_tiny = if (is.null(r)) NA else mean(crps[r]), rmse_tiny = if (is.null(r)) NA else sqrt(mean((rowMeans(f) - y)[r]^2)),
    cover_tiny = if (is.null(r)) NA else 100 * mean(inside[r]), width_tiny = if (is.null(r)) NA else mean(w[r]) / sd_y, crps_rest = if (is.null(r)) NA else mean(crps[!r]), nonfinite = sum(!is.finite(f)) + sum(!is.finite(v)) + sum(!is.finite(crps)))
}
failed <- 0
for (j in seq_len(nrow(jobs))) {
  job <- jobs[j, ]; start <- proc.time()[["elapsed"]]; d <- make_data(job); y_tr <- d$y[d$train]; X <- as.data.frame(d$x[d$train, , drop = FALSE])
  sigma0_sq <- bartMachine(X, y_tr, num_trees = 1, num_burn_in = 1, num_samples = 1, num_chains = 1, seed = 1, run_in_sample = FALSE, verbose = FALSE)$sig_sq_est
  todo <- settings[order(-settings$burn), ]
  res <- parallel::mclapply(seq_len(nrow(todo)), function(i) tryCatch(evaluate(d, todo[i, ], 100L * job$rep + 11L, sigma0_sq), error = function(e) conditionMessage(e)), mc.cores = processes, mc.preschedule = FALSE)
  ok <- vapply(res, is.data.frame, NA)
  if (!all(ok)) { failed <- failed + sum(!ok); cat("FAILED", job$id, "rep", job$rep, paste(todo$name[!ok], vapply(res[!ok], function(e) paste(as.character(e), collapse = " "), ""), collapse = "; "), "\n") }
  if (any(ok)) saveRDS(cbind(id = job$id, kind = job$kind, group = d$group, tiny = !is.null(d$inside), rep = job$rep, n = length(d$train), p = ncol(d$x), sha = Sys.getenv("GITHUB_SHA"), top_share = max(table(y_tr)) / length(y_tr), do.call(rbind, res[ok]), row.names = NULL),
    file.path(out_dir, sprintf("%s-rep%d.rds", job$id, job$rep)))
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", job$id, job$rep, j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
cat("RESULT hetero-noise-floor shard", shard, "of", shards, if (failed) "fail" else "ok", nrow(jobs), "replicates,", failed, "failed fits\n")
quit(status = as.integer(failed > 0))
