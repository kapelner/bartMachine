#!/usr/bin/env Rscript
# Calibration of bartMachine's inference and interpretation functions that the main study does not reach, one component
# (one CI job of .github/workflows/function-study.yml) each:
#   cov-importance-regression, -classification, -multiclass, -ordinal   cov_importance_test(): size (covariates without
#                     effect, and the omnibus test on a response without signal) and power (covariates with a weak and a strong
#                     effect), at the package's defaults as users run it (50 trees, 100 permutations). Multiclass and ordinal
#                     responses have three levels. Their permuted models are built one after another (on GitHub's runners a
#                     multiclass test takes 82 seconds and an ordinal one 10), so they have one n, 250, and half the data sets; a component
#                     named with -<k>of<m> runs every m-th data set, and the report joins the parts
#   partial-dependence  pd_plot(): the partial dependence of f on x1, x3 and x4 of Friedman's function and its 95% band against
#                     the truth (f averaged over the training rows with x_j set), against dbarts::pdbart and BayesTree::pdbart
#   hazard-ratio      bart_machine_hazard_ratio(): the hazard ratio of a treatment in proportional-hazards data, at each time of
#                     the grid and on average, against the truth (from the true survival curves on the model's grid), against
#                     the same ratio computed from BART::surv.bart's hazards
#   aft-survival      bart_machine_aft_survival(): S(t | x) of an AFT model against the truth, against S computed the same way
#                     from BART::abart's draws, under heavy and light censoring
#   interactions      interaction_investigator(): how highly it ranks the two true interacting pairs among all pairs
#   var-importance    investigate_var_importance(): how highly it ranks the useful predictors, against the same inclusion
#                     proportions from dbarts fits (varcount)
#   varsel-cv         var_selection_by_permute_cv(): false selections and power of the rule it picks, against the same
#                     procedure run with dbarts' fits
#   kfold-cv          k_fold_cv(): its out-of-sample RMSE against the RMSE of the same model on 5000 new rows
# Comparisons with other packages are of the same model: the other package is set to bartMachine's priors where an argument
# allows (competitors.R), and compared with "matched", bartMachine with that package's model (sparse = FALSE, sample_k = FALSE);
# bartMachine at its defaults ("default") is compared only with the truth and with matched. Every compared method records its
# wall seconds and CPU seconds, and on the first replicate its peak memory in a fresh R process (competitors.R's mem_probe()).
#
# Usage:
#   Rscript calibration/inference/function_study.R run --component <name> [--reps 50] [--reps-competitor 10] [--cores 4] [--out x.csv]
#   Rscript calibration/inference/function_study.R report --in <dir of csv> [--report report.md]
# report exits with status 1 when cov_importance_test()'s size gate fails (a test of covariates without effect rejects
# significantly more often than 5%, one-sided binomial tests, Bonferroni over the null cells at 0.01).
args <- commandArgs(TRUE)
arg <- function(name, default = NULL) {
  i <- match(paste0("--", name), args)
  if (is.na(i)) default else args[i + 1]
}
# as a script: the settings of the main study, which competitors.R's adapters and mem_probe() read, and competitors.R itself
# (mem_probe.R, which sources this file for its fit_predict_fs_* adapters, has already set and sourced both)
# report needs neither, and runs where bartMachine is not installed (competitors.R asks the package for its defaults)
if (sys.nframe() == 0L && !identical(args[1], "report")) {
  script_file <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
  CALIBRATION_DIR <- normalizePath(file.path(dirname(script_file), ".."))
  NUM_TREES <- 200; BURN_IN <- 250; ITER <- 1000; THIN <- 1L; NUM_CHAINS <- 4L; DISPERSED_STARTS <- FALSE; CV_ALPHAS <- NULL
  source(file.path(CALIBRATION_DIR, "competitors.R"))
}

friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
unif_data <- function(n, p) { X <- data.frame(matrix(runif(n * p), n)); names(X) <- paste0("X", seq_len(p)); X }
bm_fit <- function(X, y, seed, ...) bartMachine::bartMachine(X, y, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = ITER,
  num_chains = NUM_CHAINS, seed = seed, verbose = FALSE, ...)
bm_matched <- function(X, y, seed, ...) do.call(bm_fit, c(list(X, y, seed), MATCHED_OPTIONS, list(...)))
metered <- function(expr) { t0 <- proc.time()[["elapsed"]]; c0 <- cpu_now(); v <- expr
  list(value = v, secs = proc.time()[["elapsed"]] - t0, cpu = cpu_now() - c0) }
FUNCTION_STUDY <- "inference/function_study.R"  # mem_probe() sources this file in its fresh process, relative to calibration/
# secs_, cpu_ and (first replicate) mem_ of one method, suffixed with its name
resources <- function(m, method, adapter, inputs, seed, r, ns, cores) {
  out <- setNames(list(m$secs, m$cpu), paste0(c("secs_", "cpu_"), method))
  if (r == 1) out[[paste0("mem_", method)]] <- mem_probe(adapter, inputs, NULL, NULL, seed, "", cores, ns = ns, sources = FUNCTION_STUDY)$mem
  out
}
covers <- function(lo, hi, truth) mean(lo <= truth & truth <= hi)
rows <- list()
note <- function(setting, n, rep, metrics) {
  metrics <- metrics[vapply(metrics, function(v) length(v) == 1 && is.finite(v), logical(1))]
  if (length(metrics)) rows[[length(rows) + 1]] <<- data.frame(component = COMPONENT, setting = setting, n = n, rep = rep,
    metric = names(metrics), value = unlist(metrics, use.names = FALSE))
}
# the same metrics, suffixed
sfx <- function(m, s) setNames(m, paste0(names(m), "_", s))

# ---- cov_importance_test() ------------------------------------------------------------------------------------------
# tests (covariates, null?) on Friedman's function with 10 predictors, X6..X10 without effect; omnibus on y without signal
COV_TESTS <- list(useless = list(cov = "X6", null = TRUE), weak = list(cov = "X5", null = FALSE), strong = list(cov = "X1", null = FALSE),
  omnibus_noise = list(cov = NULL, null = TRUE, noise = TRUE), omnibus = list(cov = NULL, null = FALSE))
# the response of each kind from f: binary and ordinal by a probit model of the standardized f, multiclass as the largest of three
# utilities with normal noise, of which f raises the first and lowers the second; without signal every level has the same probability
COV_RESPONSES <- list(
  regression = function(f, z, n) f + rnorm(n),
  classification = function(f, z, n) factor(rbinom(n, 1, pnorm(z)), levels = 0:1),
  multiclass = function(f, z, n) factor(c("a", "b", "c")[max.col(cbind(z, -z, 0) + rnorm(3 * n), ties.method = "first")], levels = c("a", "b", "c")),
  ordinal = function(f, z, n) { u <- z + rnorm(n); s <- if (all(z == 0)) 1 else sqrt(2)
    cut(u, c(-Inf, s * qnorm(c(1, 2) / 3), Inf), labels = c("low", "middle", "high"), ordered_result = TRUE) }
)
run_cov_importance <- function(kind, part = 1L, parts = 1L) {
  reps_null <- as.integer(arg("reps-null", "200")); reps_alt <- as.integer(arg("reps-alt", "100"))
  slow <- kind %in% c("multiclass", "ordinal")
  if (slow) { reps_null <- ceiling(reps_null / 2); reps_alt <- ceiling(reps_alt / 2) }
  for (n in if (slow) 250L else c(250L, 500L)) for (test in names(COV_TESTS)) {
    t <- COV_TESTS[[test]]
    for (r in seq(part, length.out = max(0, ceiling(((if (t$null) reps_null else reps_alt) - part + 1) / parts)), by = parts)) {
      seed <- 3000000L + 100000L * (match(kind, names(COV_RESPONSES)) - 1L) + 10000L * match(test, names(COV_TESTS)) + 1000L * (n == 500L) + r
      set.seed(seed)
      X <- unif_data(n, 10)
      f <- if (isTRUE(t$noise)) rep(0, n) else friedman(as.matrix(X))
      y <- COV_RESPONSES[[kind]](f, if (isTRUE(t$noise)) rep(0, n) else (f - mean(f)) / sd(f), n)
      m <- metered({
        fit <- bartMachine::bartMachine(X, y, seed = seed, verbose = FALSE)
        bartMachine::cov_importance_test(fit, covariates = t$cov, plot = FALSE, verbose = FALSE)$pval
      })
      note(paste0(kind, "-", test), n, r,
        list(pval = m$value, null = as.numeric(t$null), secs = m$secs, cpu = m$cpu))
    }
  }
}

# ---- pd_plot() ------------------------------------------------------------------------------------------------------
PD_VARS <- c(1L, 3L, 4L)
pd_truth <- function(X, j, levels) vapply(levels, function(v) { Z <- as.matrix(X); Z[, j] <- v; mean(friedman(Z)) }, 0)
run_partial_dependence <- function(cores) {
  reps <- as.integer(arg("reps", "50")); reps_c <- as.integer(arg("reps-competitor", "10"))
  n <- 500L
  for (r in seq_len(reps)) {
    seed <- 3100000L + r; set.seed(seed)
    X <- unif_data(n, 10); y <- friedman(as.matrix(X)) + rnorm(n)
    inputs <- list(X = X, y = y)
    m <- list()
    d <- metered(fit_predict_fs_pd_bm(inputs, NULL, NULL, seed, "", cores, matched = FALSE))
    m <- c(m, pd_metrics(d$value, X, "default"))
    if (r <= reps_c) {
      mt <- metered(fit_predict_fs_pd_bm(inputs, NULL, NULL, seed, "", cores))
      m <- c(m, pd_metrics(mt$value, X, "matched"), resources(mt, "matched", "fs_pd_bm", inputs, seed, r, "bartMachine", cores))
      inputs$levels <- lapply(mt$value, `[[`, "levels")
      for (pkg in c("dbarts", "BayesTree")) if (requireNamespace(pkg, quietly = TRUE)) {
        cp <- tryCatch(metered(get(paste0("fit_predict_fs_pd_", pkg))(inputs, NULL, NULL, seed, "", cores)),
          error = function(e) { message(pkg, " pdbart failed: ", conditionMessage(e)); NULL })
        if (!is.null(cp)) m <- c(m, pd_metrics(cp$value, X, tolower(pkg)),
          resources(cp, tolower(pkg), paste0("fs_pd_", pkg), inputs, seed, r, pkg, cores))
      }
    }
    note("friedman-10", n, r, m)
  }
}
# a list per variable of list(levels, estimate, lower, upper)
fit_predict_fs_pd_bm <- function(X, y, X_test, seed, type, cores, matched = TRUE) {
  fit <- if (matched) bm_matched(X$X, X$y, seed) else bm_fit(X$X, X$y, seed)
  lapply(PD_VARS, function(j) {
    pd <- bartMachine::pd_plot(fit, j, verbose = FALSE)
    list(levels = pd$x_j_quants, estimate = pd$bart_avg_predictions_by_quantile, lower = pd$bart_avg_predictions_lower,
      upper = pd$bart_avg_predictions_upper)
  })
}
# pdbart at bartMachine's levels, with bartMachine's sigma-hat, chains, burn-in and draws
pdbart_summary <- function(fd, levels) lapply(seq_along(levels), function(i) {
  draws <- fd[[i]]  # draws x levels
  list(levels = levels[[i]], estimate = colMeans(draws), lower = apply(draws, 2, quantile, 0.025), upper = apply(draws, 2, quantile, 0.975))
})
fit_predict_fs_pd_dbarts <- function(X, y, X_test, seed, type, cores) {
  pd <- quietly(dbarts::pdbart(as.matrix(X$X), X$y, xind = PD_VARS, levs = X$levels, pl = FALSE, ntree = NUM_TREES, nskip = BURN_IN,
    ndpost = ceiling(ITER / NUM_CHAINS), nchain = NUM_CHAINS, nthread = min(NUM_CHAINS, cores), sigest = sqrt(sigsq_hat(X$X, X$y)),
    seed = seed, verbose = FALSE))
  pdbart_summary(pd$fd, X$levels)
}
fit_predict_fs_pd_BayesTree <- function(X, y, X_test, seed, type, cores) {
  set.seed(seed)
  pd <- quietly(BayesTree::pdbart(as.matrix(X$X), X$y, xind = PD_VARS, levs = X$levels, pl = FALSE, ntree = NUM_TREES, nskip = BURN_IN,
    ndpost = ITER, sigest = sqrt(sigsq_hat(X$X, X$y)), verbose = FALSE))
  pdbart_summary(pd$fd, X$levels)
}
pd_metrics <- function(pds, X, method) {
  out <- list()
  for (i in seq_along(PD_VARS)) {
    p <- pds[[i]]; truth <- pd_truth(X, PD_VARS[i], p$levels)
    out <- c(out, setNames(list(sqrt(mean((p$estimate - truth)^2)), covers(p$lower, p$upper, truth), mean(p$upper - p$lower)),
      paste0(c("rmse_pd_x", "cov_pd_x", "width_pd_x"), PD_VARS[i], "_", method)))
  }
  out
}

# ---- bart_machine_hazard_ratio() ------------------------------------------------------------------------------------
HR_K <- 20L
HR_EFFECT <- 0.7  # log hazard ratio of the treatment
hr_risk <- function(X) 1.5 * sin(pi * X$x1) - 1 + 1.2 * (X$x2 > 0.5) - 0.8 * X$x3 + HR_EFFECT * X$trt
hr_true_S <- function(X, t) exp(-outer(exp(hr_risk(X)), (t / 5)^1.5))
# the discrete hazards on a grid from survival curves (rows x times) and the ratio of their averages over two sets of rows
discrete_hazards <- function(S) 1 - S / cbind(1, S[, -ncol(S), drop = FALSE])
hr_of <- function(h1, h0) c(colMeans(h1) / colMeans(h0), average = sum(colMeans(h1)) / sum(colMeans(h0)))
run_hazard_ratio <- function(cores) {
  reps <- as.integer(arg("reps", "50")); reps_c <- as.integer(arg("reps-competitor", "10"))
  n <- 500L; n_test <- 200L
  gen <- function(m) data.frame(x1 = runif(m), x2 = runif(m), x3 = runif(m), x4 = runif(m), trt = rbinom(m, 1, 0.5))
  for (r in seq_len(reps)) {
    seed <- 3200000L + r; set.seed(seed)
    X <- gen(n); X_test <- gen(n_test)
    t_event <- 5 * (rexp(n) / exp(hr_risk(X)))^(1 / 1.5); t_censor <- runif(n, 0, 15)
    inputs <- list(X = X, time = pmin(t_event, t_censor), status = as.integer(t_event <= t_censor),
      new1 = transform(X_test, trt = 1), new0 = transform(X_test, trt = 0))
    m <- list()
    d <- metered(fit_predict_fs_hr_bm(inputs, NULL, NULL, seed, "", cores, matched = FALSE))
    m <- c(m, hr_metrics(d$value, inputs, "default"))
    if (r <= reps_c) {
      mt <- metered(fit_predict_fs_hr_bm(inputs, NULL, NULL, seed, "", cores))
      m <- c(m, hr_metrics(mt$value, inputs, "matched"), resources(mt, "matched", "fs_hr_bm", inputs, seed, r, "bartMachine", cores))
      inputs$grid <- mt$value$times
      if (requireNamespace("BART", quietly = TRUE)) {
        b <- tryCatch(metered(fit_predict_fs_hr_bart(inputs, NULL, NULL, seed, "", cores)),
          error = function(e) { message("surv.bart failed: ", conditionMessage(e)); NULL })
        if (!is.null(b)) m <- c(m, hr_metrics(b$value, inputs, "bart"), resources(b, "bart", "fs_hr_bart", inputs, seed, r, "BART", cores))
      }
    }
    note("proportional-hazards", n, r, m)
  }
}
# list(times, estimate, lower, upper), a value per grid time and the average last
fit_predict_fs_hr_bm <- function(X, y, X_test, seed, type, cores, matched = TRUE) {
  a <- list(X = X$X, time = X$time, event = X$status, num_time_points = HR_K, num_trees = NUM_TREES, num_burn_in = BURN_IN,
    num_samples = ITER, num_chains = NUM_CHAINS, seed = seed)
  fit <- do.call(bartMachine::bart_machine_survival, c(a, if (matched) MATCHED_OPTIONS))
  h <- bartMachine::bart_machine_hazard_ratio(fit, X$new1, X$new0)
  list(times = fit$times, estimate = h$estimate, lower = h$lower, upper = h$upper)
}
# the same ratio from BART::surv.bart's hazard draws (on bartMachine's grid, no probit offset)
fit_predict_fs_hr_bart <- function(X, y, X_test, seed, type, cores) {
  grid <- X$grid; K <- length(grid); nt <- nrow(X$new1)
  b <- quietly(BART::surv.bart(x.train = as.matrix(X$X), times = onto_grid_fs(X$time, grid), delta = X$status,
    x.test = as.matrix(rbind(X$new1, X$new0)), offset = 0, ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, seed = seed))
  ratios <- t(apply(b$prob.test, 1, function(h) {  # per draw: the hazards (prob.test), subject-major, the first nt rows treated
    H <- matrix(h, ncol = K, byrow = TRUE)
    hr_of(H[seq_len(nt), , drop = FALSE], H[nt + seq_len(nt), , drop = FALSE])
  }))
  list(times = b$times, estimate = colMeans(ratios), lower = apply(ratios, 2, quantile, 0.025), upper = apply(ratios, 2, quantile, 0.975))
}
onto_grid_fs <- function(time, grid) grid[pmin(findInterval(time, grid, left.open = TRUE) + 1L, length(grid))]
hr_metrics <- function(h, inputs, method) {
  truth <- hr_of(discrete_hazards(hr_true_S(inputs$new1, h$times)), discrete_hazards(hr_true_S(inputs$new0, h$times)))
  K <- length(h$times)
  grid <- seq_len(K); avg <- K + 1
  sfx(list(rmse_log_hr = sqrt(mean((log(h$estimate[grid]) - log(truth[grid]))^2)), cov_hr = covers(h$lower[grid], h$upper[grid], truth[grid]),
    width_log_hr = mean(log(h$upper[grid]) - log(h$lower[grid])), bias_log_hr_average = log(h$estimate[avg]) - log(truth[avg]),
    cov_hr_average = covers(h$lower[avg], h$upper[avg], truth[avg])), method)
}

# ---- bart_machine_aft_survival() ------------------------------------------------------------------------------------
AFT_CENSOR <- c("heavy-censoring" = 8, "light-censoring" = 60)
aft_f <- function(X) 1 + sin(pi * X$X1 * X$X2) + X$X3
run_aft_survival <- function(cores) {
  reps <- as.integer(arg("reps", "50")); reps_c <- as.integer(arg("reps-competitor", "10"))
  n <- 500L; n_test <- 200L
  for (setting in names(AFT_CENSOR)) for (r in seq_len(reps)) {
    seed <- 3300000L + 10000L * match(setting, names(AFT_CENSOR)) + r; set.seed(seed)
    X <- unif_data(n + n_test, 5); f <- aft_f(X); log_t <- f + rnorm(n + n_test, 0, 0.5)
    log_c <- log(rexp(n + n_test, 1 / AFT_CENSOR[[setting]]))
    tr <- seq_len(n); te <- n + seq_len(n_test)
    times <- unname(quantile(exp(log_t[tr]), seq(0.05, 0.95, by = 0.05)))
    inputs <- list(X = X[tr, ], y = pmin(log_t, log_c)[tr], censored = (log_t > log_c)[tr], X_test = X[te, ], times = times)
    truth <- 1 - pnorm(outer(-f[te], log(times), `+`) / 0.5)  # rows x times
    m <- list(share_censored = mean(inputs$censored))
    d <- metered(fit_predict_fs_aft_bm(inputs, NULL, NULL, seed, "", cores, matched = FALSE))
    m <- c(m, aft_metrics(d$value, truth, "default"))
    if (r <= reps_c) {
      mt <- metered(fit_predict_fs_aft_bm(inputs, NULL, NULL, seed, "", cores))
      m <- c(m, aft_metrics(mt$value, truth, "matched"), resources(mt, "matched", "fs_aft_bm", inputs, seed, r, "bartMachine", cores))
      if (requireNamespace("BART", quietly = TRUE)) {
        b <- tryCatch(metered(fit_predict_fs_aft_abart(inputs, NULL, NULL, seed, "", cores)),
          error = function(e) { message("abart failed: ", conditionMessage(e)); NULL })
        if (!is.null(b)) m <- c(m, aft_metrics(b$value, truth, "abart"), resources(b, "abart", "fs_aft_abart", inputs, seed, r, "BART", cores))
      }
    }
    note(setting, n, r, m)
  }
}
fit_predict_fs_aft_bm <- function(X, y, X_test, seed, type, cores, matched = TRUE) {
  fit <- if (matched) bm_matched(X$X, X$y, seed, censored = X$censored) else bm_fit(X$X, X$y, seed, censored = X$censored)
  s <- bartMachine::bart_machine_aft_survival(fit, X$X_test, X$times)
  list(estimate = s$survival, lower = s$survival_lower, upper = s$survival_upper)
}
# S(t | x) = 1 - pnorm((log t - f) / sigma) in every draw of abart (centred at the midrange, bartMachine's sigma-hat)
fit_predict_fs_aft_abart <- function(X, y, X_test, seed, type, cores) {
  fit <- NULL
  utils::capture.output(fit <- BART::abart(as.matrix(X$X), exp(X$y), as.integer(!X$censored), x.test = as.matrix(X$X_test),
    offset = midrange(X$y), sigest = sqrt(sigsq_hat(X$X, X$y)), ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, seed = seed))
  f <- fit$yhat.test  # draws x rows
  sig <- fit$sigma[-seq_len(BURN_IN)][seq_len(nrow(f))]
  S <- vapply(log(X$times), function(lt) 1 - pnorm((lt - f) / sig), matrix(0, nrow(f), ncol(f)))  # draws x rows x times
  list(estimate = apply(S, c(2, 3), mean), lower = apply(S, c(2, 3), quantile, 0.025), upper = apply(S, c(2, 3), quantile, 0.975))
}
aft_metrics <- function(s, truth, method) sfx(list(rmse_surv = sqrt(mean((s$estimate - truth)^2)), cov_surv = covers(s$lower, s$upper, truth),
  width_surv = mean(s$upper - s$lower)), method)

# ---- interaction_investigator() -------------------------------------------------------------------------------------
run_interactions <- function(cores) {
  reps <- as.integer(arg("reps", "50"))
  n <- 500L; p <- 10L
  pairs <- t(combn(p, 2)); true_pair <- (pairs[, 1] == 1 & pairs[, 2] == 2) | (pairs[, 1] == 3 & pairs[, 2] == 4)
  for (prior in c("default", "uniform")) for (r in seq_len(reps)) {
    seed <- 3400000L + r; set.seed(seed)
    X <- unif_data(n, p); y <- 5 * X$X1 * X$X2 + 5 * X$X3 * X$X4 + 3 * X$X5 + rnorm(n, 0, 0.5)
    m <- metered({
      fit <- if (prior == "default") bartMachine::bartMachine(X, y, seed = seed, verbose = FALSE) else
        bartMachine::bartMachine(X, y, seed = seed, verbose = FALSE, sparse = FALSE)
      bartMachine::interaction_investigator(fit, plot = FALSE, verbose = FALSE)$interaction_counts_avg
    })
    score <- m$value[pairs]  # the counts are an upper-triangular matrix (NA below the diagonal); pairs are (i < j)
    auc <- mean(outer(score[true_pair], score[!true_pair], ">") + 0.5 * outer(score[true_pair], score[!true_pair], "=="))
    top <- order(score, decreasing = TRUE)[1:2]
    note(paste0("two-interactions-", prior), n, r, list(auc_true_pairs = auc, top2_are_true = as.numeric(all(true_pair[top])),
      worst_true_rank = max(match(which(true_pair), order(score, decreasing = TRUE))), secs = m$secs, cpu = m$cpu))
  }
}

# ---- investigate_var_importance() -----------------------------------------------------------------------------------
VI_P <- 20L
run_var_importance <- function(cores) {
  reps <- as.integer(arg("reps", "50")); reps_c <- as.integer(arg("reps-competitor", "10"))
  n <- 500L
  for (r in seq_len(reps)) {
    seed <- 3500000L + r; set.seed(seed)
    X <- unif_data(n, VI_P); y <- friedman(as.matrix(X)) + rnorm(n)
    inputs <- list(X = X, y = y)
    d <- metered(fit_predict_fs_vi_bm(inputs, NULL, NULL, seed, "", cores, matched = FALSE))
    m <- vi_metrics(d$value, "default")
    if (r <= reps_c) {
      mt <- metered(fit_predict_fs_vi_bm(inputs, NULL, NULL, seed, "", cores))
      m <- c(m, vi_metrics(mt$value, "matched"), resources(mt, "matched", "fs_vi_bm", inputs, seed, r, "bartMachine", cores))
      if (requireNamespace("dbarts", quietly = TRUE)) {
        db <- metered(fit_predict_fs_vi_dbarts(inputs, NULL, NULL, seed, "", cores))
        m <- c(m, vi_metrics(db$value, "dbarts"), resources(db, "dbarts", "fs_vi_dbarts", inputs, seed, r, "dbarts", cores))
      }
    }
    note("friedman-20", n, r, m)
  }
}
# inclusion proportions by predictor name: investigate_var_importance() at its defaults (5 replicates of 20 trees)
fit_predict_fs_vi_bm <- function(X, y, X_test, seed, type, cores, matched = TRUE) {
  fit <- if (matched) bartMachine::bartMachine(X$X, X$y, seed = seed, verbose = FALSE, sparse = FALSE) else
    bartMachine::bartMachine(X$X, X$y, seed = seed, verbose = FALSE)
  bartMachine::investigate_var_importance(fit, plot = FALSE, verbose = FALSE)$avg_var_props
}
# the same: 5 dbarts fits of 20 trees (one chain, bartMachine's burn-in and draws), each predictor's share of the splits
fit_predict_fs_vi_dbarts <- function(X, y, X_test, seed, type, cores) {
  shares <- vapply(seq_len(5), function(k) {
    f <- quietly(dbarts::bart(as.matrix(X$X), X$y, ntree = 20, nskip = 250, ndpost = 1000, sigest = sqrt(sigsq_hat(X$X, X$y)),
      nchain = 1L, nthread = 1L, keeptrees = FALSE, verbose = FALSE, seed = seed + k))
    cnt <- colSums(matrix(f$varcount, ncol = ncol(X$X))); cnt / sum(cnt)
  }, numeric(ncol(X$X)))
  setNames(rowMeans(shares), names(X$X))
}
vi_metrics <- function(props, method) {
  useful <- names(props) %in% paste0("X", 1:5)
  sc <- props
  auc <- mean(outer(sc[useful], sc[!useful], ">") + 0.5 * outer(sc[useful], sc[!useful], "=="))
  sfx(list(auc_useful = auc, top5_useful = mean(useful[order(sc, decreasing = TRUE)[1:5]])), method)
}

# ---- var_selection_by_permute_cv() ----------------------------------------------------------------------------------
RULE_NAMES <- c(important_vars_local_names = "local", important_vars_global_max_names = "global_max",
  important_vars_global_se_names = "global_se")
run_varsel_cv <- function(cores) {
  reps <- as.integer(arg("reps", "30")); reps_c <- as.integer(arg("reps-competitor", "3"))
  n <- 250L; p <- 20L
  useful <- paste0("X", 1:5)
  for (r in seq_len(reps)) {
    seed <- 3600000L + r; set.seed(seed)
    X <- unif_data(n, p); y <- friedman(as.matrix(X)) + rnorm(n)
    inputs <- list(X = X, y = y)
    sel_metrics <- function(chosen, method) sfx(list(false_per_useless = sum(!chosen %in% useful) / (p - 5),
      any_false = as.numeric(any(!chosen %in% useful)), power = mean(useful %in% chosen),
      exact = as.numeric(setequal(chosen, useful))), method)
    d <- metered(fit_predict_fs_vscv_bm(inputs, NULL, NULL, seed, "", cores))
    m <- c(sel_metrics(d$value$chosen, "bartmachine"), setNames(as.list(as.numeric(RULE_NAMES == RULE_NAMES[[d$value$rule]])),
      paste0("picked_", RULE_NAMES, "_bartmachine")))
    if (r <= reps_c && requireNamespace("dbarts", quietly = TRUE)) {
      m <- c(m, resources(d, "bartmachine", "fs_vscv_bm", inputs, seed, r, "bartMachine", cores))
      db <- metered(fit_predict_fs_vscv_dbarts(inputs, NULL, NULL, seed, "", cores))
      m <- c(m, sel_metrics(db$value$chosen, "dbarts"), resources(db, "dbarts", "fs_vscv_dbarts", inputs, seed, r, "dbarts", cores))
    }
    note("friedman-20", n, r, m)
  }
}
fit_predict_fs_vscv_bm <- function(X, y, X_test, seed, type, cores) {
  fit <- bartMachine::bartMachine(X$X, X$y, seed = seed, verbose = FALSE)
  v <- bartMachine::var_selection_by_permute_cv(fit, verbose = FALSE)
  list(chosen = as.character(v$important_vars_cv), rule = v$best_method)
}
# the same procedure with dbarts' fits (defaults of var_selection_by_permute_cv: 5 folds, 5 replicates, 100 permutations, 20 trees,
# alpha 0.05, 50 trees for the model of the selected predictors): in each fold the three rules select on the training rows, a
# model of the selected predictors predicts the held-out rows, the rule with the smallest total squared error is picked and applied
# to all the data. Selection models: one chain, 250 burn-in, 1000 kept draws, uniform splits, fixed k (bartMachine's); cutoffs by
# bartMachine's own code
dbarts_shares_fs <- function(X, y, seed, ntree = 20) {
  f <- quietly(dbarts::bart(as.matrix(X), y, ntree = ntree, nskip = 250, ndpost = 1000, nchain = 1L, nthread = 1L, keeptrees = FALSE, verbose = FALSE, seed = seed))
  cnt <- colSums(matrix(f$varcount, ncol = ncol(X))); cnt / sum(cnt)
}
dbarts_select_fs <- function(X, y, seed, num_replicates) {
  on_data <- vapply(seq_len(num_replicates), function(k) dbarts_shares_fs(X, y, seed + k), numeric(ncol(X)))
  set.seed(seed)
  permuted <- t(vapply(seq_len(100), function(b) dbarts_shares_fs(X, y[sample.int(length(y))], seed + 1000L + b), numeric(ncol(X))))
  sel <- get("bart_select_variables_cpp", envir = asNamespace("bartMachine"))(rbind(rowMeans(on_data), permuted), 0.05)
  lapply(c(local = "local", global_max = "global_max", global_se = "global_se"), function(rule) names(X)[sel[[rule]] + 1])
}
fit_predict_fs_vscv_dbarts <- function(X, y, X_test, seed, type, cores) {
  set.seed(seed)
  folds <- sample(rep_len(1:5, length(X$y)))
  err <- c(local = 0, global_max = 0, global_se = 0)
  for (k in 1:5) {
    tr <- folds != k
    sel <- dbarts_select_fs(X$X[tr, , drop = FALSE], X$y[tr], seed + 100000L * k, 5)
    for (rule in names(err)) {
      vars <- sel[[rule]]
      pred <- if (!length(vars)) rep(mean(X$y[tr]), sum(!tr)) else {
        f <- quietly(dbarts::bart(as.matrix(X$X[tr, vars, drop = FALSE]), X$y[tr], as.matrix(X$X[!tr, vars, drop = FALSE]), ntree = 50,
          nskip = 250, ndpost = 1000, nchain = 1L, nthread = 1L, verbose = FALSE, seed = seed + k))
        colMeans(f$yhat.test)
      }
      err[[rule]] <- err[[rule]] + sum((X$y[!tr] - pred)^2)
    }
  }
  rule <- names(which.min(err))
  list(chosen = dbarts_select_fs(X$X, X$y, seed, 5)[[rule]], rule = rule)
}

# ---- k_fold_cv() ----------------------------------------------------------------------------------------------------
run_kfold_cv <- function(cores) {
  reps <- as.integer(arg("reps", "50"))
  for (n in c(250L, 1000L)) for (r in seq_len(reps)) {
    seed <- 3700000L + 1000L * (n == 1000L) + r; set.seed(seed)
    X <- unif_data(n + 5000L, 10); y <- friedman(as.matrix(X)) + rnorm(n + 5000L)
    tr <- seq_len(n); te <- n + seq_len(5000L)
    m <- metered(bartMachine::k_fold_cv(X[tr, ], y[tr], k_folds = 5, seed = seed, verbose = FALSE)$rmse)
    full <- bartMachine::bartMachine(X[tr, ], y[tr], seed = seed, verbose = FALSE)
    test_rmse <- sqrt(mean((predict(full, X[te, ]) - y[te])^2))
    note("friedman-10", n, r, list(cv_rmse = m$value, test_rmse = test_rmse, rel_bias = m$value / test_rmse - 1, secs = m$secs, cpu = m$cpu))
  }
}

COMPONENTS <- c(paste0("cov-importance-", names(COV_RESPONSES)), "partial-dependence", "hazard-ratio", "aft-survival",
  "interactions", "var-importance", "varsel-cv", "kfold-cv")

run <- function() {
  suppressMessages(library(bartMachine))
  name <- arg("component")
  # "<component>-<k>of<m>": part k of m
  split <- regmatches(name, regexec("^(cov-importance-.+)-([0-9]+)of([0-9]+)$", name))[[1]]
  COMPONENT <<- if (length(split)) split[2] else name
  part <- if (length(split)) as.integer(split[3:4]) else c(1L, 1L)
  if (!COMPONENT %in% COMPONENTS) stop("unknown component ", COMPONENT, "; one of ", paste(COMPONENTS, collapse = ", "))
  cores <- as.integer(arg("cores", "4"))
  set_bart_machine_num_cores(cores, verbose = FALSE)
  t0 <- proc.time()[["elapsed"]]
  if (startsWith(COMPONENT, "cov-importance-")) run_cov_importance(sub("^cov-importance-", "", COMPONENT), part[1], part[2]) else switch(COMPONENT,
    "partial-dependence" = run_partial_dependence(cores), "hazard-ratio" = run_hazard_ratio(cores), "aft-survival" = run_aft_survival(cores),
    "interactions" = run_interactions(cores), "var-importance" = run_var_importance(cores), "varsel-cv" = run_varsel_cv(cores),
    "kfold-cv" = run_kfold_cv(cores))
  d <- do.call(rbind, rows)
  out <- arg("out", paste0("function-", name, ".csv"))
  write.csv(d, out, row.names = FALSE)
  cat(sprintf("%s: %d rows in %.1f min -> %s\n", name, nrow(d), (proc.time()[["elapsed"]] - t0) / 60, out))
}

report <- function() {
  files <- list.files(arg("in"), "\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(files)) stop("no csv files in ", arg("in"))
  d <- do.call(rbind, lapply(files, read.csv))
  d <- d[!duplicated(d[, c("component", "setting", "n", "rep", "metric")]), ]
  lines <- character()
  emit <- function(...) lines <<- c(lines, paste0(...))
  fmt <- function(x, k = 3) ifelse(is.finite(x), formatC(x, format = "f", digits = k), "")
  emit("# Calibration of bartMachine's inference and interpretation functions")
  emit("")
  emit("See calibration/inference/function_study.R for the simulations. Cells are means ± standard errors over replicates. Methods are",
    " suffixes: `default` bartMachine at its defaults (compared only with the truth and with `matched`), `matched` bartMachine with",
    " the model of the package it is compared with (`sparse = FALSE, sample_k = FALSE`), and the packages by name, each set to",
    " bartMachine's priors where an argument allows and run on the same replicates as `matched`. `secs` and `cpu` are wall and CPU",
    " seconds (all threads); `mem` is the peak MB of the method in a fresh R process, first replicate only. Near matches: BART",
    " (surv.bart, abart) never splits a node into a child with fewer than 5 records; BayesTree's tree prior almost never splits",
    " nodes of fewer than 5 records.")
  ok <- TRUE
  for (comp in COMPONENTS) {
    sub <- d[d$component == comp, ]
    if (!nrow(sub)) next
    emit("")
    emit("## ", comp)
    emit("")
    if (startsWith(comp, "cov-importance")) {
      p <- sub[sub$metric == "pval", ]; nul <- sub[sub$metric == "null", ]
      cells <- unique(p[, c("setting", "n")]); cells <- cells[order(cells$setting, cells$n), ]
      emit("| test | n | tests | reject at 0.05 | reject at 0.10 | median p | median secs |")
      emit("|---|---|---|---|---|---|---|")
      g <- list()
      for (i in seq_len(nrow(cells))) {
        v <- p$value[p$setting == cells$setting[i] & p$n == cells$n[i]]
        secs <- sub$value[sub$metric == "secs" & sub$setting == cells$setting[i] & sub$n == cells$n[i]]
        rt <- function(a) { k <- mean(v <= a); paste(fmt(k), "±", fmt(sqrt(k * (1 - k) / length(v)))) }
        emit("| ", cells$setting[i], " | ", cells$n[i], " | ", length(v), " | ", rt(0.05), " | ", rt(0.10), " | ", fmt(median(v)), " | ",
          fmt(median(secs), 1), " |")
        is_null <- any(nul$value[nul$setting == cells$setting[i]] == 1)
        if (is_null) g[[length(g) + 1]] <- data.frame(cell = paste(cells$setting[i], "n", cells$n[i]), k = sum(v <= 0.05), of = length(v),
          p = binom.test(sum(v <= 0.05), length(v), 0.05, alternative = "greater")$p.value)
      }
      if (length(g)) {
        g <- do.call(rbind, g); bonf <- 0.01 / nrow(g)
        emit("")
        emit("Size gate (tests of covariates without effect, at 0.05): ",
          paste0(g$cell, " ", g$k, "/", g$of, ifelse(g$p < bonf, " **too many**", " ok"), collapse = "; "), ".")
        ok <- ok && all(g$p >= bonf)
      }
      next
    }
    keys <- unique(sub[, c("setting", "n", "metric")]); keys <- keys[order(keys$setting, keys$n, keys$metric), ]
    emit("| setting | n | metric | mean | se | reps |")
    emit("|---|---|---|---|---|---|")
    for (i in seq_len(nrow(keys))) {
      v <- sub$value[sub$setting == keys$setting[i] & sub$n == keys$n[i] & sub$metric == keys$metric[i]]
      emit("| ", keys$setting[i], " | ", keys$n[i], " | ", keys$metric[i], " | ", fmt(mean(v)), " | ",
        fmt(if (length(v) > 1) sd(v) / sqrt(length(v)) else NA), " | ", length(v), " |")
    }
  }
  emit("")
  emit(if (ok) "Gate passed." else "**Gate failed.**")
  out <- arg("report", "function-report.md")
  writeLines(lines, out)
  cat(lines, sep = "\n")
  if (!ok) quit(status = 1)
}

# run as a script (not when mem_probe.R sources this file for its adapters)
if (sys.nframe() == 0L) switch(args[1], run = run(), report = report(), stop("mode is run or report"))
