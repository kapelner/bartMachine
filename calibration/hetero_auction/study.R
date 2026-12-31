#!/usr/bin/env Rscript
# Why is the held-out RMSE of heteroskedastic BART on auction_verification (OpenML-CTR23, task 361236) 3.1 times that of the constant-variance model? A diagnosis, without a rule:
# each group of settings isolates one candidate cause. The same splits as calibration/hetero_noise_collapse/study.R. 50 mean and 50 variance trees, 4 chains, 1000 kept draws.
#   length     burn-in 250, 2500, 25000, 100000 (hetero), 250, 2500, 25000 (constant)
#   start      the first half of the burn-in at a constant variance (branch hetero-mean-first, not in the package), then the usual model: the same posterior from a good start
#   weights    the variances held at given values, only the mean forest sampled (diagnostics.patch): those of the hetero fit itself, those of the fit with the good start,
#              the hetero fit's with their range cut to a factor of 100 (in variance)
#   prior      variance_prior_sd 0.3 and 0.75, 5 variance trees, k = 1 and 0.5, 200 mean trees, a floor of 0.01 sigma_0
#   scale      log(y): rmse is that of the median exp(E f), rmse_mean that of the mean E exp(f + s^2 / 2), which predict() gives with response_transform = "log"
#   sigma_0    sig_sq_est from a constant-variance fit (burn-in 2500) instead of the regression's: what a user can do today (third run)
#   other      stochtree, constant and with a variance forest, from a root and from its grow-from-root start
# Data sets: auction_verification with all of them; others with the main ones.
# Usage, from the root: study.R <library with floor_prototype.patch and diagnostics.patch> <library of hetero-mean-first> <data directory of variance_prior_sd/fetch.R> <out> <shard> <shards> [processes] [replicates]
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; lib_first <- args[2]; data_dir <- args[3]; out_dir <- args[4]; shard <- as.integer(args[5]); shards <- as.integer(args[6])
processes <- if (length(args) > 6) as.integer(args[7]) else 4L; reps <- if (length(args) > 7) as.integer(args[8]) else 10L
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE); script_dir <- tempfile("held"); dir.create(script_dir)
sets <- c("auction_verification", "video_transcoding", "fps_benchmark", "naval_propulsion_plant", "socmob", "kings_county", "superconductivity", "energy_efficiency", "diamonds", "abalone")
S <- function(name, what = "hetero", burn = 250, all = FALSE, ...) list(name = name, what = what, burn = burn, all = all, more = list(...))
settings <- list(
  S("constant", "constant", all = TRUE), S("constant, 2500", "constant", 2500, TRUE), S("constant, 25000", "constant", 25000, TRUE), S("constant, 200 trees", "constant", 2500, num_trees = 200),
  S("hetero", all = TRUE), S("hetero, another seed", all = TRUE, seed = 5000), S("hetero, 2500", burn = 2500, all = TRUE), S("hetero, 25000", burn = 25000, all = TRUE), S("hetero, 100000", burn = 100000),
  S("good start, 250", "first", 250, TRUE), S("good start, 2500", "first", 2500, TRUE), S("good start, 25000", "first", 25000, TRUE), S("good start, 100000", "first", 100000),
  S("held at its own", "held_own", 2500, TRUE), S("held at the good start's", "held_good", 2500, TRUE), S("held at its own, 25000", "held_own", 25000), S("held at its own, range 100", "held_cut", 2500, TRUE),
  S("sd 0.75", variance_prior_sd = 0.75), S("sd 0.3", variance_prior_sd = 0.3, all = TRUE), S("5 variance trees", num_variance_trees = 5), S("k 1", k = 1), S("k 1, 2500", burn = 2500, k = 1), S("k 0.5, 2500", burn = 2500, k = 0.5),
  S("200 trees, 2500", burn = 2500, num_trees = 200), S("floor 0.01", "floor"), S("floor 0.01, 2500", "floor", 2500), S("floor 0.1, 2500", "floor0.1", 2500),
  S("change_any_node, 2500", burn = 2500, change_any_node = TRUE), S("not sparse", sparse = FALSE), S("not sparse, 2500", burn = 2500, sparse = FALSE),
  S("log(y), constant", "log_constant", all = TRUE), S("log(y), hetero", "log_hetero", all = TRUE), S("log(y), constant, 2500", "log_constant", 2500, TRUE), S("log(y), hetero, 2500", "log_hetero", 2500, TRUE),
  S("log(y), hetero, floor 0.01", "log_floor", all = TRUE), S("log(y), hetero, floor 0.01, 2500", "log_floor", 2500, TRUE), S("log(y), hetero, 25000", "log_hetero", 25000),
  S("sigma_0 of a constant fit", "sigma", all = TRUE), S("sigma_0 of a constant fit, 2500", "sigma", 2500, TRUE), S("sigma_0 of a constant fit, 25000", "sigma", 25000),
  S("stochtree constant", "st_constant", 2500), S("stochtree hetero", "st_hetero", 2500), S("stochtree hetero, warm", "st_hetero_warm", 250), S("stochtree constant, warm", "st_constant_warm", 250))
jobs <- do.call(rbind, lapply(sets, function(s) expand.grid(rep = seq_len(reps), i = which(s == sets[1] | vapply(settings, function(x) x$all, NA)), set = s, stringsAsFactors = FALSE)))
cost <- vapply(settings, function(s) s$burn, 0); jobs <- jobs[order(-cost[jobs$i], jobs$i, jobs$set, jobs$rep), ]
names_of <- vapply(settings, `[[`, "", "name")
jobs <- jobs[!(jobs$set == "socmob" & startsWith(names_of[jobs$i], "log")) & grepl(Sys.getenv("ONLY", "."), names_of[jobs$i]), ]  # socmob has responses of 0. ONLY: a regular expression of the settings (the second run)
jobs <- jobs[seq(shard, nrow(jobs), by = shards), ]

make_data <- function(set, rep) {  # the split of hetero_noise_collapse/study.R
  id <- paste0("real-ctr23_", set); set.seed(100000L + 1000L * rep + sum(utf8ToInt(id))); d <- readRDS(file.path(data_dir, paste0("ctr23_", set, ".rds")))
  keep <- sample(length(d$y), min(length(d$y), 2000)); list(x = d$x[keep, , drop = FALSE], y = d$y[keep], train = sort(sample(length(keep), round(0.75 * length(keep)))))
}
crps_sample <- function(z, y) vapply(seq_along(y), function(i) { v <- sort(z[i, ]); n <- length(v); mean(abs(v - y[i])) - sum((2 * seq_len(n) - n - 1) * v) / n^2 }, 0)
rhat <- function(f, chains = 4) { n <- ncol(f) / chains; id <- rep(seq_len(chains), each = n); M <- sapply(seq_len(chains), function(c) rowMeans(f[, id == c])); W <- rowMeans(sapply(seq_len(chains), function(c) apply(f[, id == c], 1, var))); sqrt((n - 1) / n + apply(M, 1, var) / W) }

run <- function(d, s, seed) {  # in a process of its own: which library is loaded depends on the setting
  first <- s$what %in% c("first", "held_good"); suppressPackageStartupMessages(library(bartMachine, lib.loc = c(if (first) lib_first else lib, .libPaths())))
  engine <- asNamespace("bartMachine"); set_bart_machine_num_cores(1, verbose = FALSE)
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X))); tr <- d$train; te <- setdiff(seq_along(d$y), tr); y <- d$y; logged <- startsWith(s$what, "log"); if (logged) y <- log(y)
  if (!is.null(s$more$seed)) { seed <- seed + s$more$seed; s$more$seed <- NULL }
  fit <- function(..., hetero, burn = s$burn) do.call(bartMachine, c(list(X[tr, , drop = FALSE], y[tr], num_burn_in = burn, num_chains = 4, seed = seed, run_in_sample = FALSE, verbose = FALSE), if (hetero) list(heteroskedastic = TRUE), s$more, list(...)))
  draws <- function(m, rows, hetero) { at <- engine$prepare_prediction_data(m, X[rows, , drop = FALSE]); if (hetero) { p <- engine$additions_posterior(m, at); list(f = p$draws, s = sqrt(p$noise_variance)) } else { f <- engine$posterior_draws(m, at); list(f = f, s = matrix(sqrt(m$fit$kept_sigsqs), nrow(f), ncol(f), byrow = TRUE)) } }
  hetero <- !grepl("constant", s$what); acceptance <- nodes <- NA; secs <- proc.time()[["elapsed"]]
  if (startsWith(s$what, "st_")) {
    warm <- grepl("warm", s$what); v <- list(num_chains = 4, random_seed = seed, num_threads = 1, keep_every = 1)
    m <- do.call(stochtree::bart, c(list(X_train = as.matrix(X[tr, , drop = FALSE]), y_train = y[tr], X_test = as.matrix(X[te, , drop = FALSE]), num_gfr = if (warm) 10 else 0, num_burnin = s$burn, num_mcmc = 250, general_params = v,
      mean_forest_params = list(num_trees = 50)), if (hetero) list(variance_forest_params = list(num_trees = 50))))
    test <- list(f = m$y_hat_test, s = if (hetero) sqrt(m$sigma2_x_hat_test) else matrix(sqrt(m$sigma2_global_samples), nrow(m$y_hat_test), ncol(m$y_hat_test), byrow = TRUE)); inside <- list(f = m$y_hat_train, s = if (hetero) sqrt(m$sigma2_x_hat_train) else matrix(sqrt(m$sigma2_global_samples), nrow(m$y_hat_train), ncol(m$y_hat_train), byrow = TRUE))
  } else {
    if (grepl("floor", s$what)) Sys.setenv(BART_NOISE_FLOOR = if (s$what == "floor0.1") 0.1 else 0.01)
    if (startsWith(s$what, "held")) {
      v <- if (s$what == "held_good") rowMeans(draws(fit(hetero = TRUE, constant_variance_share = 0.5), tr, TRUE)$s^2) else rowMeans(draws(fit(hetero = TRUE), tr, TRUE)$s^2)
      if (s$what == "held_cut") v <- pmax(v, max(v) / 100)
      file <- tempfile(tmpdir = script_dir); writeLines(formatC(v, digits = 17, format = "g"), file)
      if (first) { unloadNamespace("bartMachine"); return(held(d, s, seed, file)) }  # the hold is in the other library: in a new process
      Sys.setenv(BART_HOLD_VARIANCE = file)
    }
    if (s$what == "sigma") s$more$sig_sq_est <- mean(fit(hetero = FALSE, burn = 2500)$fit$kept_sigsqs)
    m <- if (s$what == "first") fit(hetero = TRUE, constant_variance_share = 0.5) else fit(hetero = hetero); Sys.unsetenv(c("BART_NOISE_FLOOR", "BART_HOLD_VARIANCE"))
    test <- draws(m, te, hetero); inside <- draws(m, tr, hetero); if (grepl("floor", s$what)) { more <- (if (s$what == "floor0.1") 0.1 else 0.01)^2 * m$fit$augmented$variance_base * diff(range(y[tr]))^2; test$s <- sqrt(test$s^2 + more); inside$s <- sqrt(inside$s^2 + more) }; acceptance <- mean(unlist(lapply(engine$get_mh_acceptance_reject(m)[["a_r_after_burn_in"]], mean))); nodes <- mean(engine$bart_tree_shapes_cpp(m$fit$forest)$num_nodes)
  }
  secs <- proc.time()[["elapsed"]] - secs; f <- test$f; sd <- test$s; truth <- d$y[te]; set.seed(seed); z <- f + sd * rnorm(length(f)); l <- dnorm(y[te], f, sd, log = TRUE); top <- apply(l, 1, max); ln <- top + log(rowMeans(exp(l - top)))
  if (logged) { ln <- ln - y[te]; z <- exp(z); y_hat <- exp(rowMeans(f)); y_mean <- rowMeans(exp(f + sd^2 / 2)) } else y_hat <- y_mean <- rowMeans(f)
  large <- truth > quantile(d$y[tr], 0.75); chain <- rep(1:4, each = ncol(f) / 4); r <- y_hat - truth; held <- startsWith(s$what, "held"); q <- apply(z, 1, quantile, c(0.025, 0.975))
  data.frame(rmse = sqrt(mean(r^2)), rmse_mean = sqrt(mean((y_mean - truth)^2)), max_s = max(sd) / sd(y[tr]), rmse_large = sqrt(mean(r[large]^2)), rmse_other = sqrt(mean(r[!large]^2)), rmse_train = sqrt(mean(((if (logged) exp(rowMeans(inside$f)) else rowMeans(inside$f)) - d$y[tr])^2)),
    rmse_chain = mean(sapply(1:4, function(c) sqrt(mean(((if (logged) exp(rowMeans(f[, chain == c])) else rowMeans(f[, chain == c])) - truth)^2)))),
    crps = if (held) NA else mean(crps_sample(z, truth)), cover = if (held) NA else 100 * mean(q[1, ] <= truth & truth <= q[2, ]), ln = if (held) NA else mean(ln), ln_train = if (held) NA else mean(colMeans(dnorm(y[tr], inside$f, inside$s, log = TRUE))) - if (logged) mean(y[tr]) else 0,
    s_large = median(sd[large, ]), s_other = median(sd[!large, ]), rhat = median(rhat(f)), rhat_large = median(rhat(f[large, ])), acceptance = acceptance, nodes = nodes, sd_y = sd(d$y[tr]), secs = secs, nonfinite = sum(!is.finite(f)) + sum(!is.finite(sd)))
}
own_process <- function(expr) { job <- parallel::mcparallel(expr, mc.set.seed = FALSE); out <- parallel::mccollect(job)[[1]]; if (inherits(out, "try-error") || is.null(out)) stop(if (is.null(out)) "the process ended without a result" else as.character(out)); out }
held <- function(d, s, seed, file) structure(list(file = file), class = "file_of_variances")

one <- function(j) {
  s <- settings[[jobs$i[j]]]; d <- make_data(jobs$set[j], jobs$rep[j]); seed <- 100L * jobs$rep[j] + 7L
  out <- own_process(run(d, s, seed))
  if (inherits(out, "file_of_variances")) { s$what <- "held_file"; out <- own_process({ Sys.setenv(HELD_FILE = out$file); run_held_file(d, s, seed) }) }
  out <- cbind(set = jobs$set[j], rep = jobs$rep[j], setting = s$name, burn = s$burn, sha = Sys.getenv("GITHUB_SHA"), out)
  saveRDS(out, file.path(out_dir, sprintf("%s-%02d-%d.rds", jobs$set[j], jobs$i[j], jobs$rep[j]))); cat(sprintf("%s rep %d %s: RMSE %.4g, %.0f s\n", jobs$set[j], jobs$rep[j], s$name, out$rmse, out$secs)); TRUE
}
run_held_file <- function(d, s, seed) { Sys.setenv(BART_HOLD_VARIANCE = Sys.getenv("HELD_FILE")); s$what <- "hetero"; out <- run(d, s, seed); out[c("crps", "cover", "ln", "ln_train")] <- NA; out }
ok <- parallel::mclapply(seq_len(nrow(jobs)), function(j) tryCatch(one(j), error = function(e) { cat("FAILED", jobs$set[j], jobs$rep[j], settings[[jobs$i[j]]]$name, conditionMessage(e), "\n"); FALSE }), mc.cores = processes, mc.preschedule = FALSE)
failed <- sum(!vapply(ok, isTRUE, NA)); cat("RESULT hetero-auction shard", shard, "of", shards, if (failed) "fail" else "ok", nrow(jobs), "fits,", failed, "failed\n"); quit(status = as.integer(failed > 0))
