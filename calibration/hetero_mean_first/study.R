#!/usr/bin/env Rscript
# Heteroskedastic models whose mean forest is fitted at a constant variance during the first part of the burn-in (constant_variance_share): does it keep chains from
# explaining a jump of the mean by noise, and does it cost anything elsewhere? analyze.R has the rules, fixed before any result of this script.
#
# Problems, 10 predictors uniform on [0, 1], n = 250 and 1000 training rows, 1000 test rows, known f and noise sd:
#   hetero, hetero_step, hetero_smooth, hetero_weak   the varying noise of ../cv_log_density/study.R
#   constant_friedman, constant_step                  noise of sd 1
#   jump1, jump4, jump10, jump30                      a smooth mean plus 20 in 1, 4, 10, 30% of the rows; noise of sd 1
#   noise4                                            the same smooth mean without a jump; the noise has sd 8 in the 4% and 1 elsewhere: the noise explanation is right
# and the 10 real data sets of ../cv_log_density/, 75% of at most 2000 rows for training.
#
# Usage: Rscript calibration/hetero_mean_first/study.R <library> <out directory> <set: study, long or pilot> <problems, a regular expression> <first replicate> <last replicate>
# One .rds per problem and replicate, a row per fit; finished ones are skipped. As many processes as cores.
args <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(args[1], .libPaths())))
out_dir <- args[2]; set <- args[3]; reps <- as.integer(args[5]):as.integer(args[6])
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
invisible(capture.output(set_bart_machine_num_cores(1)))

friedman <- function(x) 10 * sin(pi * x[, 1] * x[, 2]) + 20 * (x[, 3] - 0.5)^2 + 10 * x[, 4] + 5 * x[, 5]
step_f <- function(x) 5 * (x[, 1] > 0.5) + 5 * (x[, 2] > 0.3) * (x[, 3] > 0.6)
smooth_f <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
inside <- function(x, share) x[, 6] > 1 - sqrt(share) & x[, 7] > 1 - sqrt(share)
one <- function(x) rep(1, nrow(x))
jump <- function(share) list(f = function(x) smooth_f(x) + 20 * inside(x, share), sd = one)
sims <- list(
  hetero = list(f = friedman, sd = function(x) 0.2 + 2 * x[, 1]), hetero_step = list(f = friedman, sd = function(x) ifelse(x[, 6] > 0.7, 3, 0.6)),
  hetero_smooth = list(f = step_f, sd = function(x) exp(1.5 * (x[, 2] + x[, 7] - 1))), hetero_weak = list(f = friedman, sd = function(x) 0.8 + 0.4 * x[, 1]),
  constant_friedman = list(f = friedman, sd = one), constant_step = list(f = step_f, sd = one),
  jump1 = jump(0.01), jump4 = jump(0.04), jump10 = jump(0.1), jump30 = jump(0.3),
  noise4 = list(f = smooth_f, sd = function(x) ifelse(inside(x, 0.04), 8, 1)))
real <- c("r_cpu", "r_boston", "r_parkinsonstotal", "r_concretedata", "r_ozone", "r_wine_red", "r_baseballsalary", "r_triazine", "r_ankara", "r_forestfires")
problems <- c(paste("sim", rep(names(sims), each = 2), c(250, 1000), sep = "-"), paste0("real-", real))

make_problem <- function(name, rep) {
  part <- strsplit(name, "-")[[1]]
  set.seed(100000 + 1000 * rep + sum(utf8ToInt(name)))
  if (part[1] == "real") {
    d <- read.csv(file.path("datasets", paste0(part[2], ".csv")), header = TRUE, stringsAsFactors = TRUE)
    response <- if ("y" %in% names(d)) "y" else names(d)[ncol(d)]
    d <- d[!is.na(d[[response]]), ]
    x <- as.data.frame(bartMachine:::pre_process_training_data(d[setdiff(names(d), response)])$data)
    names(x) <- paste0("x", seq_len(ncol(x)))
    keep <- sample(nrow(x), min(nrow(x), 2000))
    return(list(x = x[keep, , drop = FALSE], y = as.numeric(d[[response]])[keep], train = sort(sample(length(keep), round(0.75 * length(keep))))))
  }
  n <- as.integer(part[3]); s <- sims[[part[2]]]
  x <- matrix(runif((n + 1000) * 10), ncol = 10, dimnames = list(NULL, paste0("x", 1:10)))
  f <- s$f(x); sd <- s$sd(x)
  list(x = as.data.frame(x), y = f + sd * rnorm(n + 1000), train = seq_len(n), f = f, sd = sd, rare = inside(x, 0.04))
}

het <- function(share = 0, burn = 250, ...) list(heteroskedastic = TRUE, constant_variance_share = share, num_burn_in = burn, ...)
configs <- switch(set,
  # none: today's sampler. all500: the 250 iterations of the default burn-in at constant variance, then as many more; none500 has the same number without it
  study = list(constant = list(num_burn_in = 250), none = het(), quarter = het(0.25), half = het(0.5), all500 = het(0.5, 500), none500 = het(0, 500)),
  # does the option leave the posterior alone? None twice, with two seeds, is the yardstick for none against half
  long = list(none = het(0, 5000, thin = 20, num_samples = 4000), none_again = het(0, 5000, thin = 20, num_samples = 4000, seed_shift = 1), half = het(0.5, 5000, thin = 20, num_samples = 4000)),
  # before the study, on replicates of their own: should the variance forest be updated in the first part (follows) or start after it (waits; variance_waits.patch)?
  pilot = list(none = het(), quarter_follows = het(0.25), quarter_waits = het(0.25, waits = 1), half_follows = het(0.5), half_waits = het(0.5, waits = 1)))
trees <- if (set == "long") 50 else c(50, 200)

rhats <- function(draws, chains) {  # split R-hat of every row
  half <- ncol(draws) %/% (2 * chains)
  apply(draws, 1, function(d) { h <- matrix(d[seq_len(half * 2 * chains)], nrow = half); w <- mean(apply(h, 2, var)); sqrt(((half - 1) / half * w + var(colMeans(h))) / w) })
}
fit <- function(d, config, num_trees, seed, keep_draws) {
  test <- setdiff(seq_along(d$y), d$train); Xt <- d$x[test, , drop = FALSE]; y <- d$y[test]
  Sys.setenv(BART_VARIANCE_WAITS = if (is.null(config$waits)) "0" else "1")
  shift <- if (is.null(config$seed_shift)) 0L else 7919L
  settings <- config[setdiff(names(config), c("waits", "seed_shift"))]
  if (is.null(settings$num_samples)) settings$num_samples <- 1000
  secs <- system.time(m <- do.call(bartMachine, c(list(d$x[d$train, , drop = FALSE], d$y[d$train], num_trees = num_trees, num_chains = 4, seed = seed + shift,
    verbose = FALSE, run_in_sample = FALSE), settings)))[["elapsed"]]
  f <- bart_machine_get_posterior(m, Xt)$y_hat_posterior_samples
  s <- if (isTRUE(config$heteroskedastic)) bart_machine_get_sd_posterior(m, Xt)$sd_posterior_samples else matrix(sqrt(m$fit$kept_sigsqs), nrow(f), ncol(f), byrow = TRUE)
  ci <- calc_credible_intervals(m, Xt); pi <- calc_prediction_intervals(m, Xt)
  inside_y <- pi[, 1] <= y & y <= pi[, 2]; pred <- rowMeans(f); truth <- if (is.null(d$f)) rep(NA, length(y)) else d$f[test]
  third <- if (is.null(d$sd) || length(unique(d$sd)) == 1) rep(NA, length(y)) else ceiling(3 * rank(d$sd[test], ties.method = "first") / length(y))
  rare <- if (is.null(d$rare)) rep(NA, length(y)) else d$rare[test]
  rf <- rhats(f, 4); rs <- rhats(log(s), 4)
  out <- data.frame(secs = secs, rmse = sqrt(mean((pred - y)^2)), density = 100 * log_predictive_density(m, new_data = Xt, new_y = y)$mean, rmse_f = sqrt(mean((pred - truth)^2)),
    rmse_f_rare = sqrt(mean((pred - truth)[rare]^2)), cover_f = 100 * mean(ci[, 1] <= truth & truth <= ci[, 2]), cover_y = 100 * mean(inside_y),
    cover_low = 100 * mean(inside_y[third == 1]), cover_mid = 100 * mean(inside_y[third == 2]), cover_high = 100 * mean(inside_y[third == 3]), width_y = mean(pi[, 2] - pi[, 1]),
    rhat_f = median(rf), rhat_f90 = quantile(rf, 0.9, names = FALSE), rhat_s = median(rs), rhat_s90 = quantile(rs, 0.9, names = FALSE))
  if (keep_draws) out$summary <- list(list(f = pred, sd_f = apply(f, 1, sd), ls = rowMeans(log(s)), sd_ls = apply(log(s), 1, sd)))
  out
}

jobs <- expand.grid(rep = reps, name = grep(args[4], problems, value = TRUE), stringsAsFactors = FALSE)
jobs$file <- file.path(out_dir, paste0(set, "_", jobs$name, "_", jobs$rep, ".rds"))
jobs <- jobs[!file.exists(jobs$file), ]
cat(nrow(jobs), "problems and replicates:", unique(jobs$name), "\n")
done <- parallel::mclapply(seq_len(nrow(jobs)), function(j) {
  d <- make_problem(jobs$name[j], jobs$rep[j]); rows <- list()
  for (m in trees) for (name in names(configs)) {
    r <- fit(d, configs[[name]], m, 100L * jobs$rep[j] + 6L, set == "long")
    rows[[length(rows) + 1]] <- cbind(set = set, problem = jobs$name[j], rep = jobs$rep[j], n = length(d$train), p = ncol(d$x), num_trees = m, config = name, r)
  }
  saveRDS(do.call(rbind, rows), jobs$file[j])
  cat(jobs$name[j], jobs$rep[j], format(Sys.time(), "%H:%M:%S"), "\n")
  TRUE
}, mc.cores = parallel::detectCores(), mc.preschedule = FALSE)
bad <- !vapply(done, isTRUE, NA)
if (any(bad)) { print(done[bad]); quit(status = 1) }
cat("RESULT hetero-mean-first ok", nrow(jobs), "files\n")
