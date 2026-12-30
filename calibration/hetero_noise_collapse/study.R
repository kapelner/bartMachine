#!/usr/bin/env Rscript
# When does s(x) of heteroskedastic BART shrink to almost 0, what does that cost, and what helps? analyze.R holds the rules, committed before any result of this study.
# Simulations: 10 uniform predictors, 250 and 1000 training rows, 1000 test rows; the same latent response continuous, rounded, with a point mass, censored at 0, or counts.
# Real data: the 10 of calibration/variance_prior_sd and OpenML-CTR23, random splits, 75% training, at most 2000 rows.
# Settings (4 chains, 250 burn-in, 1000 draws, 50 + 50 trees, one seed per replicate): a constant variance; heteroskedastic with the prior sd 1.5 (the default), 1 and 0.75; 5 variance
# trees; a floor of 0.01, 0.03, 0.1 times sigma_0 on s(x) (floor_prototype.patch: a second error of this sd); the default with a burn-in of 2500. Beside them, where the
# response allows it: the count model (negative binomial), the hurdle model (at least 10% zeros), the ordinal model (3 to 10 different values).
# Needs an engine with variance_prior_sd and the patch. Usage, from the root: study.R <library> <data directory of variance_prior_sd/fetch.R> <out> <shard> <shards> [processes] [replicates]
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; data_dir <- args[2]; out_dir <- args[3]; shard <- as.integer(args[4]); shards <- as.integer(args[5])
processes <- if (length(args) > 5) as.integer(args[6]) else 4L; reps <- if (length(args) > 6) as.integer(args[7]) else 20L
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths())))
engine <- asNamespace("bartMachine")
set_bart_machine_num_cores(1, verbose = FALSE)
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

f0 <- function(x) 5 * sin(pi * x[, 1] * x[, 2]) + 5 * x[, 3] + 3 * x[, 4]
noisy <- function(x, sd = 1) f0(x) + sd * rnorm(nrow(x))
sims <- list(
  cont_constant = function(x) noisy(x),
  cont_varying = function(x) noisy(x, 0.2 + 2 * x[, 1]),
  cont_tiny = function(x) noisy(x, ifelse(x[, 5] < 0.3, 0.003, 1)),          # the noise really is tiny somewhere, without ties
  round_half = function(x) round(noisy(x) / 0.5) * 0.5,
  round_one = function(x) round(noisy(x)),
  round_two = function(x) round(noisy(x) / 2) * 2,
  round_four = function(x) round(noisy(x) / 4) * 4,
  levels_weak = function(x) round(2 * x[, 1] + x[, 2] + 0.6 * rnorm(nrow(x))),  # as wine: few values, a weak mean
  zero50 = function(x) ifelse(runif(nrow(x)) < 0.5, 0, 5 + noisy(x)),        # zeros wherever x is
  zero80 = function(x) ifelse(runif(nrow(x)) < 0.8, 0, 5 + noisy(x)),
  zero95 = function(x) ifelse(runif(nrow(x)) < 0.95, 0, 5 + noisy(x)),
  region10 = function(x) ifelse(x[, 5] < 0.1, 0, 5 + noisy(x)),              # always 0 in one region, never elsewhere
  region30 = function(x) ifelse(x[, 5] < 0.3, 0, 5 + noisy(x)),
  region60 = function(x) ifelse(x[, 5] < 0.6, 0, 5 + noisy(x)),
  tobit30 = function(x) pmax(0, noisy(x) - 5),
  tobit60 = function(x) pmax(0, noisy(x) - 8),
  tobit90 = function(x) pmax(0, noisy(x) - 10.5),
  count_low = function(x) rpois(nrow(x), exp(-3.5 + 2 * x[, 1] + 1.5 * x[, 2])),
  count_five = function(x) rpois(nrow(x), exp(0.7 + x[, 1] + 0.8 * x[, 2])))
ten <- c("r_boston", "r_concretedata", "r_ozone", "r_wine_red", "r_cpu", "r_baseballsalary", "r_triazine", "r_ankara", "r_forestfires", "r_parkinsonstotal")
ctr23 <- sub("[.]rds$", "", list.files(data_dir, "^ctr23_.*[.]rds$"))
same <- c("ctr23_concrete_compressive_strength", "ctr23_forest_fires", "ctr23_red_wine")
stopifnot(length(ctr23) == 35, same %in% ctr23)
jobs <- rbind(expand.grid(rep = seq_len(reps), n = c(250, 1000), problem = names(sims), kind = "sim", stringsAsFactors = FALSE),
  expand.grid(rep = seq_len(reps), n = NA, problem = c(ten, setdiff(ctr23, same)), kind = "real", stringsAsFactors = FALSE))
jobs$id <- ifelse(jobs$kind == "sim", paste0("sim-", jobs$problem, "-", jobs$n), paste0("real-", jobs$problem))
# r_baseballsalary's server gives GitHub's machines a page instead of the data (2026-12-30): run here, the others there. ONLY, WITHOUT: regular expressions of the problems
jobs <- jobs[grepl(Sys.getenv("ONLY", "."), jobs$id) & !grepl(Sys.getenv("WITHOUT", "^$"), jobs$id), ]
jobs <- jobs[seq(shard, nrow(jobs), by = shards), ]

make_data <- function(job) {  # the real splits are those of variance_prior_sd/study.R
  set.seed(100000L + 1000L * job$rep + sum(utf8ToInt(job$id)))
  if (job$kind == "sim") {
    x <- matrix(runif((job$n + 1000) * 10), ncol = 10)
    return(list(x = x, y = sims[[job$problem]](x), train = seq_len(job$n)))
  }
  if (job$problem %in% ten) {
    d <- read.csv(file.path("datasets", paste0(job$problem, ".csv")), header = TRUE, stringsAsFactors = TRUE)
    response <- if ("y" %in% names(d)) "y" else names(d)[ncol(d)]
    d <- d[!is.na(d[[response]]), ]
    d <- list(x = unname(engine$pre_process_training_data(d[setdiff(names(d), response)])$data), y = as.numeric(d[[response]]))
  } else d <- readRDS(file.path(data_dir, paste0(job$problem, ".rds")))
  keep <- sample(length(d$y), min(length(d$y), 2000))
  list(x = d$x[keep, , drop = FALSE], y = d$y[keep], train = sort(sample(length(keep), round(0.75 * length(keep)))))
}

setting <- function(name, hetero = TRUE, sd = 1.5, m = 50, floor = 0, burn = 250) data.frame(name, hetero, sd, m, floor, burn)
settings <- rbind(setting("constant", FALSE), setting("default"), setting("sd1", sd = 1), setting("sd0.75", sd = 0.75), setting("trees5", m = 5), setting("floor0.01", floor = 0.01),
  setting("floor0.03", floor = 0.03), setting("floor0.1", floor = 0.1), setting("long", burn = 2500), setting("count"), setting("hurdle"), setting("ordinal"))
suits <- function(name, y) switch(name, count = all(y >= 0 & y == round(y)) && max(y) > 0 && max(y) <= 1000, hurdle = all(y >= 0) && mean(y == 0) >= 0.1 && sum(y > 0) >= 20 && length(unique(y[y > 0])) > 1,
  ordinal = length(unique(y)) %in% 3:10, TRUE)

# the CRPS of a sample of the predictive distribution (rows of z) at y
crps_sample <- function(z, y) vapply(seq_along(y), function(i) { v <- sort(z[i, ]); n <- length(v); mean(abs(v - y[i])) - sum((2 * seq_len(n) - n - 1) * v) / n^2 }, 0)
evaluate <- function(d, s, seed) {
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X)))
  X_tr <- X[d$train, , drop = FALSE]; X_te <- X[-d$train, , drop = FALSE]; y_tr <- d$y[d$train]; y <- d$y[-d$train]
  sd_y <- sd(y_tr); h <- 0.05 * sd_y
  out <- data.frame(name = s$name, secs = NA_real_, rmse = NA_real_, crps = NA_real_, cell = NA_real_, cover = NA_real_, width = NA_real_, ln = NA_real_, ln_median = NA_real_, none = NA_real_,
    low_cells = NA_real_, low_rows = NA_real_, low_first = NA_real_, low_last = NA_real_, low_least = NA_real_, low_most = NA_real_, min_s = NA_real_, at_tie = NA_real_, none_low = NA_real_, nonfinite = 0)
  common <- list(seed = seed, num_chains = 4, verbose = FALSE)
  set.seed(seed)
  if (s$name %in% c("constant", "default", "sd1", "sd0.75", "trees5", "floor0.01", "floor0.03", "floor0.1", "long")) {
    if (s$floor > 0) Sys.setenv(BART_NOISE_FLOOR = s$floor) else Sys.unsetenv("BART_NOISE_FLOOR")
    out$secs <- system.time(m <- do.call(bartMachine, c(list(X_tr, y_tr, num_burn_in = s$burn, run_in_sample = FALSE), common,
      if (s$hetero) list(heteroskedastic = TRUE, variance_prior_sd = s$sd, num_variance_trees = s$m))))[["elapsed"]]
    Sys.unsetenv("BART_NOISE_FLOOR")
    at <- engine$prepare_prediction_data(m, X_te)
    if (s$hetero) {
      p <- engine$additions_posterior(m, at); f <- p$draws
      v <- p$noise_variance + s$floor^2 * m$fit$augmented$variance_base * diff(range(y_tr))^2
    } else { f <- engine$posterior_draws(m, at); v <- matrix(m$fit$kept_sigsqs, nrow(f), ncol(f), byrow = TRUE) }
    sd <- sqrt(v); l <- dnorm(y, f, sd, log = TRUE); top <- do.call(pmax, as.data.frame(l)); ln <- top + log(rowMeans(exp(l - top)))
    ends <- engine$bart_mixture_intervals_cpp(f, v, 0.95, 1L)
    out$nonfinite <- sum(!is.finite(f)) + sum(!is.finite(v)) + sum(!is.finite(ln))
    y_hat <- rowMeans(f); z <- f + sd * rnorm(length(f)); cell <- rowMeans(pnorm((y + h - f) / sd) - pnorm((y - h - f) / sd))
    none <- ln + log(sd_y) < -20   # practically no density: that of a normal with the sd of y at more than 6 of its sds
    out$ln <- 100 * mean(ln); out$ln_median <- 100 * median(ln); out$none <- 100 * mean(none)
    low <- sd < 1e-3 * sd_y; row <- rowMeans(low) > 0.5; per <- tapply(colMeans(low), rep(1:4, each = ncol(low) / 4), mean); half <- ncol(low) / 8
    third <- (seq_len(ncol(low)) - 1) %% (ncol(low) / 4) < half   # the first half of every chain
    out$low_cells <- 100 * mean(low); out$low_rows <- 100 * mean(row); out$low_first <- 100 * mean(low[, third]); out$low_last <- 100 * mean(low[, !third])
    out$low_least <- 100 * min(per); out$low_most <- 100 * max(per); out$min_s <- min(sd) / sd_y; out$none_low <- if (any(none)) mean(rowMeans(low)[none] > 0) else NA
    if (any(row)) {  # are the fitted values of the collapsed rows a response that occurs at least twice in the training data?
      tied <- as.numeric(names(which(table(y_tr) > 1))); fit <- apply(f[row, , drop = FALSE], 1, median)
      out$at_tie <- mean(vapply(fit, function(a) length(tied) > 0 && min(abs(a - tied)) < 1e-2 * sd_y, NA))
    }
  } else if (s$name == "ordinal") {
    levels <- sort(unique(y_tr))
    out$secs <- system.time(m <- do.call(bartMachine, c(list(X_tr, factor(y_tr, levels, ordered = TRUE), run_in_sample = FALSE), common)))[["elapsed"]]
    q <- engine$additions_posterior(m, engine$prepare_prediction_data(m, X_te))$class_probs
    stopifnot(dim(q) == c(length(y), length(levels)))
    z <- t(apply(q, 1, function(w) sample(levels, 4000, TRUE, pmax(w, 0)))); y_hat <- drop(q %*% levels)
  } else {
    f_of <- if (s$name == "count") bart_machine_count else bart_machine_hurdle
    given <- if (s$name == "count") list(family = "negative_binomial") else list()
    out$secs <- system.time(m <- do.call(f_of, c(list(X_tr, y_tr), given, common[c("seed", "num_chains")])))[["elapsed"]]
    p <- predict(m, X_te, keep_draws = TRUE); y_hat <- p$summary$y_hat
    z <- if (s$name == "count") matrix(rnbinom(length(p$mean_draws), size = rep(as.numeric(m$dispersion), each = nrow(p$mean_draws)), mu = p$mean_draws), nrow(p$mean_draws)) else p$predictive_draws
    out$nonfinite <- sum(!is.finite(z))
  }
  if (!s$name %in% settings$name[1:9]) {
    cell <- rowMeans(abs(z - y) <= h); ends <- t(apply(z, 1, quantile, c(0.025, 0.975), type = 1))
  }
  out$rmse <- sqrt(mean((y_hat - y)^2)); out$crps <- mean(crps_sample(z, y)); out$cell <- 100 * mean(log(pmax(cell, 1e-3)))  # a bounded log score: of being within 0.05 sd of y
  out$cover <- 100 * mean(ends[, 1] - 1e-9 * sd_y <= y & y <= ends[, 2] + 1e-9 * sd_y); out$width <- mean(ends[, 2] - ends[, 1]) / sd_y
  out
}

failed <- 0
for (j in seq_len(nrow(jobs))) {
  job <- jobs[j, ]; file <- file.path(out_dir, sprintf("%s-rep%d.rds", job$id, job$rep)); start <- proc.time()[["elapsed"]]
  d <- make_data(job); y_tr <- d$y[d$train]
  fits <- settings[vapply(settings$name, suits, NA, y = y_tr), ]; fits <- fits[order(-fits$burn), ]
  res <- parallel::mclapply(seq_len(nrow(fits)), function(i) tryCatch(evaluate(d, fits[i, ], 100L * job$rep + 7L), error = function(e) conditionMessage(e)), mc.cores = processes, mc.preschedule = FALSE)
  ok <- vapply(res, is.data.frame, NA)
  if (!all(ok)) { failed <- failed + sum(!ok); cat("FAILED", job$id, "rep", job$rep, paste(fits$name[!ok], vapply(res[!ok], function(e) paste(as.character(e), collapse = " "), ""), collapse = "; "), "\n") }
  counts <- table(y_tr)
  saveRDS(cbind(id = job$id, kind = job$kind, rep = job$rep, n = length(d$train), p = ncol(d$x), sha = Sys.getenv("GITHUB_SHA"), top_share = max(counts) / length(y_tr), distinct = length(counts),
    tied = mean(counts[as.character(y_tr)] > 1), planned = nrow(fits), do.call(rbind, res[ok]), row.names = NULL), file)
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", job$id, job$rep, j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
cat("RESULT hetero-noise-collapse shard", shard, "of", shards, if (failed) "fail" else "ok", nrow(jobs), "replicates,", failed, "failed fits\n")
quit(status = as.integer(failed > 0))
