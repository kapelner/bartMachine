#!/usr/bin/env Rscript
# Does choosing the hyperparameters of a regression by the out-of-fold log predictive density (loss_function = "log_density") give better models than
# choosing by the RMSE, and does the comparison of heteroskedastic models with others (heteroskedastic_cvs) choose well?
# The harness is that of calibration/cv_grid_study: the regression problems, splits and folds are those of its run.R, whose definitions are evaluated here (its
# top level up to its job loop), as sample_k_sparse.R does. Added here, for n 250 and 1000, with known f and noise:
#   hetero_step    Friedman's function; the sd of the noise is 0.6 or, where x6 (not in f) is above 0.7, 3
#   hetero_smooth  the step function; the sd is exp(1.5 (x2 + x7 - 1)), smooth in a predictor of f and in one that is not
#   hetero_weak    Friedman's function; the sd is 0.8 + 0.4 x1, a range of 1.5 to 1, which is hard to see
#   tails          Friedman's function; constant noise of sd 1 with the tails of Student's t with 3 degrees of freedom
# Grid: today's default (k 2, 3, 5 x (nu, q) (3, 0.9), (3, 0.99), (10, 0.75) x 50 and 200 trees), and the same k and trees with heteroskedastic = TRUE, where nu
# and q have no effect. Each point is fitted through the package's public functions. analyze.R replays the choices and holds the rules, fixed beforehand.
#
# Usage: Rscript calibration/cv_log_density/study.R <library> <out directory> [problems: regular expression] [processes] [REPS, 10]
# One .rds per problem and replicate; finished ones are skipped.
args <- own_args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
run_exprs <- as.list(parse(file.path(here, "..", "cv_grid_study", "run.R")))
stop_at <- which(vapply(run_exprs, function(e) startsWith(paste(deparse(e), collapse = ""), "jobs <- "), NA))[1]
stopifnot(!is.na(stop_at))
# run.R reads its arguments with commandArgs(trailingOnly = TRUE); give it ours, but for the choice of problems, which has to see those added here
commandArgs <- function(trailingOnly = FALSE) if (trailingOnly) c(args[1:2], "", args[-(1:3)]) else base::commandArgs(FALSE)
for (e in run_exprs[seq_len(stop_at - 1)]) eval(e, globalenv())
rm(commandArgs)
args <- own_args  # run.R has set args to what the function above gave it
processes <- if (length(args) > 3) as.integer(args[4]) else 6L
reps <- if (length(args) > 4) as.integer(args[5]) else 10L

# the sd of the noise, of the simulations where it is not 1, and the mean functions of the new ones
sd_of <- list(hetero = function(x) 0.2 + 2 * x[, 1], hetero_step = function(x) ifelse(x[, 6] > 0.7, 3, 0.6),
  hetero_smooth = function(x) exp(1.5 * (x[, 2] + x[, 7] - 1)), hetero_weak = function(x) 0.8 + 0.4 * x[, 1])
new_f <- list(hetero_step = f_of$friedman, hetero_smooth = f_of$step, hetero_weak = f_of$friedman, tails = f_of$friedman)
for (sim in names(new_f)) for (n in c(250, 1000)) problems[[paste("sim", sim, n, "regression", sep = "-")]] <- list(sim = sim, n = n, type = "regression")
problems <- problems[vapply(problems, function(p) p$type == "regression", NA)]
problems <- problems[grepl(if (length(args) > 2) args[3] else "", names(problems))]
make_problem <- function(p, rep) {
  if (is.null(p$sim) || is.null(new_f[[p$sim]])) {
    d <- make_data(p, rep)
  } else {
    set.seed(1000 * rep + sum(utf8ToInt(p$sim)))
    x <- matrix(runif((p$n + 1000) * 10), ncol = 10)
    f <- new_f[[p$sim]](x)
    noise <- if (p$sim == "tails") rt(length(f), 3) / sqrt(3) else sd_of[[p$sim]](x) * rnorm(length(f))
    d <- list(x = x, y = f + noise, truth = f, train = seq_len(p$n))
  }
  if (is.null(p$sim)) return(d)
  d$sd <- if (is.null(sd_of[[p$sim]])) rep(1, length(d$y)) else sd_of[[p$sim]](d$x)
  # the log density of every response under the truth, which no model can beat on average
  d$ln_true <- if (p$sim == "tails") dt(sqrt(3) * (d$y - d$truth), 3, log = TRUE) + log(3) / 2 else dnorm(d$y, d$truth, d$sd, log = TRUE)
  d
}

suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib, .libPaths())))
set_bart_machine_num_cores(1, verbose = FALSE)  # one thread per process: the processes run the points in parallel
grid <- rbind(cbind(expand.grid(num_trees = c(50, 200), pair = 1:3, k = c(2, 3, 5)), heteroskedastic = FALSE),
              cbind(expand.grid(num_trees = c(50, 200), pair = 1, k = c(2, 3, 5)), heteroskedastic = TRUE))
grid$nu <- c(3, 3, 10)[grid$pair]; grid$q <- c(0.9, 0.99, 0.75)[grid$pair]

# What bartMachineCV sees of a point (the out-of-fold RMSE and log density of the same models, one chain, on the study's folds), and the final model of all
# training rows (4 chains) on held-out data. ln: the out-of-fold log density of every training row
evaluate <- function(d, point, seed) {
  X <- as.data.frame(d$x); names(X) <- paste0("x", seq_len(ncol(X)))
  train <- d$train; test <- setdiff(seq_along(d$y), train); y <- as.numeric(d$y); y_test <- y[test]
  fold <- sample(rep_len(1:5, length(train)))  # as run.R: the same draw for every point
  settings <- list(num_trees = as.integer(point$num_trees), num_burn_in = 250, num_samples = 1000, k = point$k, nu = point$nu, q = point$q,
    heteroskedastic = point$heteroskedastic, verbose = FALSE)
  cv_secs <- system.time(cv <- do.call(k_fold_cv, c(list(X[train, , drop = FALSE], y[train], k_folds = 5, folds_vec = fold, num_chains = 1, seed = seed,
    loss_function = "log_density"), settings)))[["elapsed"]]
  secs <- system.time(m <- do.call(bartMachine, c(list(X[train, , drop = FALSE], y[train], num_chains = 4, seed = seed + 6L), settings)))[["elapsed"]]
  Xt <- X[test, , drop = FALSE]
  pred <- predict(m, Xt); ci <- calc_credible_intervals(m, Xt); pi <- calc_prediction_intervals(m, Xt)
  inside <- pi[, 1] <= y_test & y_test <= pi[, 2]
  truth <- if (is.null(d$truth)) NULL else d$truth[test]
  varies <- !is.null(d$sd) && length(unique(d$sd)) > 1
  third <- if (varies) rank(d$sd[test], ties.method = "first") * 3 / (length(test) + 1) else NULL
  out <- data.frame(cv_secs = cv_secs, secs = secs, cv_rmse = cv$rmse, cv_density = cv$log_density, rmse = sqrt(mean((pred - y_test)^2)),
    density = log_predictive_density(m, new_data = Xt, new_y = y_test)$mean, rmse_f = if (is.null(truth)) NA else sqrt(mean((pred - truth)^2)),
    cover_f = if (is.null(truth)) NA else mean(ci[, 1] <= truth & truth <= ci[, 2]), width_f = mean(ci[, 2] - ci[, 1]),
    cover_y = mean(inside), width_y = mean(pi[, 2] - pi[, 1]), cover_y_low = if (varies) mean(inside[third < 1]) else NA,
    cover_y_mid = if (varies) mean(inside[third >= 1 & third < 2]) else NA, cover_y_high = if (varies) mean(inside[third >= 2]) else NA,
    density_true = if (is.null(truth)) NA else mean(d$ln_true[test]), p_bp = NA_real_, p_white = NA_real_)
  if (!point$heteroskedastic && point$num_trees == 200 && point$k == 2 && point$nu == 3 && point$q == 0.9) {  # the default model: the tests of its residuals
    tests <- check_assumption_homoskedasticity(m, tests = c("breusch_pagan", "white"), seed = seed, plot = FALSE)
    out$p_bp <- tests$p_value[tests$test == "breusch_pagan"]; out$p_white <- tests$p_value[tests$test == "white"]
  }
  out$ln <- list(cv$pointwise_log_density)
  out
}

jobs <- do.call(rbind, lapply(names(problems), function(name) data.frame(name = name, rep = seq_len(reps))))
jobs$file <- file.path(out_dir, paste0(jobs$name, "-rep", jobs$rep, ".rds"))
jobs <- jobs[!file.exists(jobs$file), ]
for (j in seq_len(nrow(jobs))) {
  p <- problems[[jobs$name[j]]]
  d <- make_problem(p, jobs$rep[j])
  order <- order(-grid$num_trees, -grid$heteroskedastic)
  start <- proc.time()[["elapsed"]]
  # as run.R: every grid point has the same folds and the same seed
  res <- parallel::mclapply(order, function(i) { set.seed(jobs$rep[j]); evaluate(d, grid[i, ], 100L * jobs$rep[j]) }, mc.cores = processes, mc.preschedule = FALSE)
  bad <- vapply(res, inherits, NA, "try-error")
  if (any(bad)) stop(jobs$name[j], ": ", res[[which(bad)[1]]])
  # bartMachineCV shares models between pairs of nu and q: its out-of-fold log densities, and those of models of their own with this seed and another one
  X <- as.data.frame(d$x[d$train, , drop = FALSE]); names(X) <- paste0("x", seq_len(ncol(X)))
  set.seed(jobs$rep[j]); fold <- sample(rep_len(1:5, length(d$train)))
  plain <- grid[!grid$heteroskedastic, ]; plain$alpha <- 0.95
  densities <- function(share, seed) {
    cv <- bartMachine:::cross_validate_grid(X, as.numeric(d$y[d$train]), fold, plain, list(num_burn_in = 250, num_samples = 1000, seed = seed), FALSE,
      share_models = share, density = TRUE)
    colMeans(cv$ln_density)
  }
  set_bart_machine_num_cores(processes, verbose = FALSE)
  secs_shared <- system.time(shared <- densities(TRUE, 100L * jobs$rep[j]))[["elapsed"]]
  secs_own <- system.time(own <- densities(FALSE, 100L * jobs$rep[j]))[["elapsed"]]
  other_seed <- densities(FALSE, 100L * jobs$rep[j] + 50L)
  set_bart_machine_num_cores(1, verbose = FALSE)
  out <- cbind(problem = jobs$name[j], rep = jobs$rep[j], n = length(d$train), p = ncol(d$x), varies = if (is.null(d$sd)) NA else length(unique(d$sd)) > 1,
    grid[order, ], do.call(rbind, res))
  at <- match(order, which(!grid$heteroskedastic))
  out$shared <- shared[at]; out$own <- own[at]; out$other_seed <- other_seed[at]; out$secs_shared <- secs_shared; out$secs_own <- secs_own
  saveRDS(out, jobs$file[j])
  cat(sprintf("%s rep %d (%d of %d): %.0f s\n", jobs$name[j], jobs$rep[j], j, nrow(jobs), proc.time()[["elapsed"]] - start))
}
cat("RESULT cv-log-density ok\n")
