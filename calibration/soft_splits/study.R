#!/usr/bin/env Rscript
# Soft trees against ordinary ones and against bartisan: paired replicates, every method on the same data. Regression only.
# Usage (from the repository's root, with the library under test in R_LIBS):
#   scripts/dev/run_copy.sh <parent of the run directory> calibration/soft_splits/study.R <what> [replicates] [methods]
#     what: sim (the simulations), real (cross-validation on data sets of installed packages) or time (sim, one fit at a time, for the clock)
#     methods: a comma list of METHODS below; default all of the main comparison
# OUT (environment): where the results go (default RUN_DIR/results); a unit whose file exists is skipped, so an interrupted run can go on.
# REPS_FROM: the first replicate (default 1). SETTINGS: a comma list of settings. NS: of sample sizes. BURN_IN, DRAWS_PER_CHAIN, TREES: other than the default.
suppressPackageStartupMessages({ library(bartMachine); library(bartisan); library(parallel) })
args <- commandArgs(trailingOnly = TRUE)
WHAT <- args[1]
REPS <- if (length(args) > 1) as.integer(args[2]) else 10L
env <- function(name, default) { v <- Sys.getenv(name); if (nzchar(v)) v else default }
list_of <- function(name, default) strsplit(env(name, default), ",")[[1]]
FROM <- as.integer(env("REPS_FROM", "1"))
OUT <- env("OUT", file.path(env("RUN_DIR", "."), "results"))
WORKERS <- if (WHAT == "time") 1L else as.integer(env("BARTMACHINE_THREADS", "4")) # R processes with one thread each
# the same for every method
TREES <- as.integer(env("TREES", "50")); CHAINS <- 4L; BURN_IN <- as.integer(env("BURN_IN", "250")); DRAWS <- as.integer(env("DRAWS_PER_CHAIN", "250"))
N_TEST <- 500L

bm <- function(...) { extra <- list(...); function(X, y, Xt, seed) {
  t0 <- proc.time()[["elapsed"]]
  m <- do.call(bartMachine, c(list(X, y, num_trees = TREES, num_burn_in = BURN_IN, num_samples = CHAINS * DRAWS, num_chains = CHAINS, seed = seed, run_in_sample = FALSE, verbose = FALSE), extra))
  t1 <- proc.time()[["elapsed"]]
  draws <- bart_machine_get_posterior(m, Xt)$y_hat_posterior_samples
  list(draws = draws, sigsq = m$fit$kept_sigsqs, fit = t1 - t0, predict = proc.time()[["elapsed"]] - t1, bandwidth = if (isTRUE(m$soft_splits)) mean(m$fit$forest$bandwidth) else NA,
    leaves = mean(m$fit$num_leaves[-seq_len(BURN_IN + 1), ]) / TREES)
} }
# a soft model with other settings of its bandwidths than the package's, through the engine's routine: one with bandwidth 1e-6 has the prior of the soft trees but hard splits
soft_with <- function(soft) function(X, y, Xt, seed) {
  t <- bartMachine(X, y, num_trees = TREES, num_burn_in = 1, num_samples = 1, num_chains = 1, seed = seed, soft_splits = TRUE, run_in_sample = FALSE, verbose = FALSE)
  s <- t$engine_settings
  s[c("num_burn_in", "num_samples", "num_chains")] <- list(BURN_IN, CHAINS * DRAWS, CHAINS)
  t0 <- proc.time()[["elapsed"]]
  t$fit <- bartMachine:::bart_soft_build_cpp(unname(t$model_matrix_training_data[, seq_len(t$p), drop = FALSE]), y, s, soft, 1L, FALSE, FALSE)
  t$fit$id <- bartMachine:::bart_fresh_id_cpp()
  t1 <- proc.time()[["elapsed"]]
  draws <- bart_machine_get_posterior(t, Xt)$y_hat_posterior_samples
  list(draws = draws, sigsq = t$fit$kept_sigsqs, fit = t1 - t0, predict = proc.time()[["elapsed"]] - t1, bandwidth = mean(t$fit$forest$bandwidth), leaves = mean(t$fit$num_leaves[-seq_len(BURN_IN + 1), ]) / TREES)
}
bartisan_with <- function(...) { extra <- list(...); function(X, y, Xt, seed) {
  control <- do.call(bartisan_control, c(list(num_trees = TREES, chains = CHAINS, num_burn = BURN_IN, num_draws = DRAWS), extra))
  set.seed(seed)
  t0 <- proc.time()[["elapsed"]]
  m <- bartisan(y ~ ., data = cbind(X, y = y), family = gaussian(), control = control)
  t1 <- proc.time()[["elapsed"]]
  draws <- t(rstantools::posterior_epred(m, newdata = Xt))
  list(draws = draws, sigsq = m$aux[, "sigma"]^2, fit = t1 - t0, predict = proc.time()[["elapsed"]] - t1, bandwidth = mean(m$bandwidth), leaves = NA)
} }
# hard, soft: the package's defaults but for soft_splits; *_uniform: without the sparse prior, which bartisan has off by default
METHODS <- list(
  hard = bm(), soft = bm(soft_splits = TRUE), bartisan_sparse = bartisan_with(sparsity = TRUE),
  hard_uniform = bm(sparse = FALSE), soft_uniform = bm(sparse = FALSE, soft_splits = TRUE), bartisan = bartisan_with(),
  # what explains the differences
  hard_k = bm(sample_k = TRUE), soft_k = bm(sample_k = TRUE, soft_splits = TRUE), hard_k3 = bm(k = 3), soft_k3 = bm(k = 3, soft_splits = TRUE),
  soft_uniform_k = bm(sparse = FALSE, sample_k = TRUE, soft_splits = TRUE),
  soft_hardened = soft_with(list(bandwidth_mean = 1e-6, sample_bandwidth = FALSE)), soft_range = soft_with(list(bandwidth_mean = 0.1, quantile_scale = FALSE)),
  soft_fixed_bandwidth = soft_with(list(bandwidth_mean = 0.1, sample_bandwidth = FALSE)),
  bartisan_logistic = bartisan_with(gate = "logistic"), bartisan_hard = bartisan_with(gate = "hard"), bartisan_range = bartisan_with(x_transform = "range"),
  bartisan_fixed_leaf = bartisan_with(update_sigma_mu = FALSE))
MAIN <- c("hard", "soft", "bartisan_sparse", "hard_uniform", "soft_uniform", "bartisan")
methods <- if (length(args) > 2) strsplit(args[3], ",")[[1]] else MAIN
stopifnot(methods %in% names(METHODS))

# the simulations of the calibration study, read from run_study.R (nothing of it is run), and one more that is not smooth
root <- system("git rev-parse --show-toplevel", intern = TRUE)
for (e in as.list(parse(file.path(root, "calibration", "run_study.R"))))
  if (is.call(e) && identical(e[[1]], as.name("<-")) && is.name(e[[2]]) && as.character(e[[2]]) %in% c("friedman", "uniform_X", "correlated_X", "t3_noise", "dgps")) eval(e)
SIMS <- list(
  friedman = dgps[["sim-friedman"]], step = dgps[["sim-step"]], smooth = dgps[["sim-sparse"]],
  noisy = list(f = friedman, sd = 5),                                                                  # signal to noise about 1
  checker = list(f = function(X) 3 * ((X[, 1] > 0.5) != (X[, 2] > 0.5)) + 2 * (abs(X[, 3] - 0.5) < 0.2), sd = 1), # jumps, an interaction without main effects
  correlated = dgps[["sim-correlated"]])
simulate <- function(name, n, rep) {
  dgp <- SIMS[[name]]
  set.seed(3000000L + 100000L * match(name, names(SIMS)) + 10L * n + rep)
  gen_X <- if (is.null(dgp$gen_X)) uniform_X else dgp$gen_X
  X <- gen_X(n, 10); Xt <- gen_X(N_TEST, 10)
  names(X) <- names(Xt) <- paste0("x", 1:10)
  f <- dgp$f(X)
  list(X = X, y = f + dgp$sd * rnorm(n), Xt = Xt, ft = dgp$f(Xt))
}
metrics <- function(r, d) {
  hat <- rowMeans(r$draws)
  out <- c(time_fit = r$fit, time_predict = r$predict, sigma = sqrt(mean(r$sigsq)), bandwidth = r$bandwidth, leaves = r$leaves)
  if (!is.null(d$ft)) {
    ci <- apply(r$draws, 1, quantile, c(0.025, 0.975))
    out <- c(out, rmse_f = sqrt(mean((hat - d$ft)^2)), bias_f = mean(hat - d$ft), cov_ci = mean(d$ft >= ci[1, ] & d$ft <= ci[2, ]), width_ci = mean(ci[2, ] - ci[1, ]))
  } else {
    pi <- vapply(seq_along(d$yt), function(i) quantile(rnorm(20L * length(r$sigsq), r$draws[i, ], sqrt(r$sigsq)), c(0.025, 0.975)), c(0, 0))
    out <- c(out, rmse_y = sqrt(mean((hat - d$yt)^2)), cov_pi = mean(d$yt >= pi[1, ] & d$yt <= pi[2, ]), width_pi = mean(pi[2, ] - pi[1, ]), sd_y = sd(d$y))
  }
  out
}
run_unit <- function(u, d) do.call(rbind, lapply(methods, function(m) {
  set.seed(u$seed) # of what metrics() draws
  v <- metrics(METHODS[[m]](d$X, d$y, d$Xt, u$seed), d)
  data.frame(setting = u$setting, n = length(d$y), rep = u$rep, method = m, metric = names(v), value = unname(v))
}))

real_data <- function(name) {
  from <- function(package, set) { e <- new.env(); utils::data(list = set, package = package, envir = e); e[[ls(e)[1]]] }
  d <- switch(name,
    boston = from("MASS", "Boston"),
    concrete = { e <- new.env(); utils::data("concrete", package = "AppliedPredictiveModeling", envir = e); e$concrete },
    triazine = { e <- new.env(); utils::data("benchmark_datasets", package = "bartMachine", envir = e); e$triazine },
    wine_red = { e <- new.env(); utils::data("benchmark_datasets", package = "bartMachine", envir = e); e$wine.red },
    cpus = local({ v <- from("MASS", "cpus")[, 2:8]; v }),
    hitters = local({ v <- na.omit(from("ISLR", "Hitters")); v$y <- log(v$Salary); v$Salary <- NULL; v }),
    auto = local({ v <- from("ISLR", "Auto"); cbind(v[, 2:7], origin = factor(v$origin), y = v$mpg) }),
    abalone = local({ v <- from("AppliedPredictiveModeling", "abalone"); set.seed(1); v[sample(nrow(v), 1000), ] }),
    fuel = local({ e <- new.env(); utils::data("FuelEconomy", package = "AppliedPredictiveModeling", envir = e); v <- na.omit(e$cars2010); cbind(v[, names(v) != "FE"], y = v$FE) }),
    diamonds = local({ v <- as.data.frame(from("ggplot2", "diamonds")); set.seed(1); v <- v[sample(nrow(v), 1000), ]; for (j in c("cut", "color", "clarity")) v[[j]] <- as.integer(v[[j]]); cbind(v[, names(v) != "price"], y = log(v$price)) }),
    airquality = local({ v <- na.omit(datasets::airquality); cbind(v[, -1], y = log(v$Ozone)) }),
    servo = local({ v <- from("mlbench", "Servo"); v[] <- lapply(v, function(x) if (is.factor(x)) factor(x, ordered = FALSE) else x); v }))
  names(d) <- c(paste0(names(d)[-ncol(d)], "_"), "y") # diamonds has a predictor called y
  X <- d[, -ncol(d), drop = FALSE]; names(X) <- make.names(names(X))
  rownames(X) <- NULL
  X[] <- lapply(X, function(v) if (is.integer(v)) as.numeric(v) else v)
  list(X = X, y = as.numeric(d$y))
}
REAL <- c("boston", "concrete", "triazine", "wine_red", "cpus", "hitters", "auto", "abalone", "fuel", "diamonds", "airquality", "servo")
units <- if (WHAT == "real") {
  g <- expand.grid(fold = 1:5, setting = list_of("SETTINGS", paste(REAL, collapse = ",")), rep = seq(FROM, length.out = REPS), stringsAsFactors = FALSE)
  lapply(seq_len(nrow(g)), function(i) list(setting = g$setting[i], rep = 10 * g$rep[i] + g$fold[i], id = sprintf("real_%s_%d_%d", g$setting[i], g$rep[i], g$fold[i]), split = g$rep[i], fold = g$fold[i],
    seed = 700L + 10L * g$rep[i] + g$fold[i]))
} else {
  g <- expand.grid(n = as.integer(list_of("NS", "250,1000")), setting = list_of("SETTINGS", paste(names(SIMS), collapse = ",")), rep = seq(FROM, length.out = REPS), stringsAsFactors = FALSE)
  lapply(seq_len(nrow(g)), function(i) list(setting = g$setting[i], n = g$n[i], rep = g$rep[i], id = sprintf("%s_%s_%d_%d", WHAT, g$setting[i], g$n[i], g$rep[i]), seed = 100L + g$rep[i]))
}
data_of <- function(u) {
  if (WHAT != "real") return(simulate(u$setting, u$n, u$rep))
  d <- real_data(u$setting)
  set.seed(9000L + u$split)
  fold <- sample(rep_len(1:5, length(d$y)))
  out <- fold == u$fold
  X <- d$X; Xt <- X[out, , drop = FALSE]; X <- X[!out, , drop = FALSE]
  constant <- vapply(X, function(v) length(unique(v)) < 2, NA) # as a dummy may be in a fold
  list(X = X[, !constant, drop = FALSE], y = d$y[!out], Xt = Xt[, !constant, drop = FALSE], yt = d$y[out])
}

dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
todo <- Filter(function(u) !file.exists(file.path(OUT, paste0(u$id, ".csv"))), units)
cat(sprintf("%s: %d units, %d to do, %d workers, load %s\n%s\n", WHAT, length(units), length(todo), WORKERS, readLines("/proc/loadavg"), paste(methods, collapse = ", ")))
cat(sprintf("bartMachine %s from %s, bartisan %s, %d trees, %d chains of %d + %d\n", packageVersion("bartMachine"), find.package("bartMachine"), packageVersion("bartisan"), TREES, CHAINS, BURN_IN, DRAWS))
t0 <- proc.time()[["elapsed"]]
status <- mclapply(seq_along(todo), function(i) {
  set_bart_machine_num_cores(1, verbose = FALSE)
  u <- todo[[i]]
  said <- tryCatch({
    d <- run_unit(u, data_of(u))
    part <- file.path(OUT, paste0(u$id, ".part")); write.csv(d, part, row.names = FALSE); file.rename(part, file.path(OUT, paste0(u$id, ".csv")))
    "ok"
  }, error = function(e) paste("FAILED", conditionMessage(e)))
  cat(sprintf("%6.0f s %d/%d %s %s (load %s)\n", proc.time()[["elapsed"]] - t0, i, length(todo), u$id, said, strsplit(readLines("/proc/loadavg"), " ")[[1]][1]))
  said
}, mc.cores = WORKERS, mc.preschedule = FALSE)
if (!all(vapply(status, identical, NA, "ok"))) quit(status = 1)
