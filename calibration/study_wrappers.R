# Components of the calibration study for the models built on the existing fits (version 2.3.0): causal effects,
# discrete-time survival, competing risks, recurrent events and the two-part (hurdle) model. Sourced by run_study.R, whose
# globals it uses (record(), reps, competitor_reps, competitor_arg, cores, NUM_TREES, BURN_IN, ITER, NUM_CHAINS, THIN, FOLDS,
# datasets_dir, elapsed(), guarded(), download_to_temp(), read_arff()).
#
# Simulations, with the truth known:
#   sim-causal           n = 500, three settings: "hill" (nonlinear surface, moderate confounding, heterogeneous effect),
#                        "targeted" (targeted selection, Hahn, Murray & Carvalho 2020) and "binary" (probit response, effects
#                        on the probability scale). bartMachine: bart_machine_causal() with the propensity score.
#                        Metrics for est in ate, att, atc: bias_<est>, cov_<est> (95% interval covers the conditional
#                        average effect of the sample), width_<est>; rmse_cate (PEHE), cov_cate, width_cate; num_flagged;
#                        secs. Competitors (first --competitor-reps replicates): bartCause (bartc(), its defaults: 200 trees,
#                        propensity score by BART as a covariate) and grf (causal_forest(), doubly robust ATE / ATT / ATC
#                        with their standard errors, CATE intervals from its variance estimates), suffixes _bartcause, _grf.
#   sim-survival         n = 300, Weibull proportional hazards with a nonlinear risk score, uniform censoring (about 25%);
#                        grid of 20 quantiles. Truth at the model's grid times; the RMST truth (horizon 6) is the area under
#                        the true S as a step function on the model's grid, which is what a discrete-time model estimates.
#                        Metrics: rmse_surv, cov_surv, width_surv (S(t_j | x) at 100 test rows and every grid time),
#                        rmse_rmst, cov_rmst, width_rmst, secs. Competitor: BART::surv.bart (same trees, burn-in and
#                        draws, one chain, keepevery = THIN), suffix _bart.
#   sim-competing-risks  n = 300, two causes with exponential latent times whose rates depend on x, uniform censoring; the
#                        cumulative incidences are known exactly at the grid times. Metrics: rmse_cif1, cov_cif1, width_cif1,
#                        the same for cause 2, rmse_surv, cov_surv, secs. Competitor: BART::crisk.bart, suffix _bart.
#   sim-recurrent        150 subjects followed for 20 to 60 days, at most one event a day with probability p(x); 50 test
#                        subjects with their own histories. Metrics: rmse_intensity, cov_intensity (p(x) at every test
#                        record), rmse_events, cov_events (expected number of events over each test subject's follow-up),
#                        secs. Competitor: BART::pbart on the same person-time records (what recur.bart fits; its
#                        recur.pre.bart builds the same covariates t, v, N), suffix _bart.
#   sim-hurdle           n = 500, P(y > 0 | x) probit, log-normal positive part. Metrics: rmse_mean (E(y | x) at 500 test
#                        rows), cov_ci_mean, width_ci_mean, cov_pi_y, width_pi_y (a new y), mae_pzero. No other package fits
#                        a BART hurdle model; the reference is bartMachine on y itself, suffix _plain.
# Real data:
#   bench-hurdle         ctr23_forest_fires (OpenML data 44962, the burnt area, 48% zeros; datasets/r_forestfires.csv, without
#                        month and day, if the download fails), FOLDS-fold cross-validation: rmse, mae, cov_pi_y, width_pi_y,
#                        for the hurdle model, bartMachine on y (_plain) and bartMachine on log(1 + y), back-transformed (_log1p).

WRAPPER_N <- c("sim-causal" = 500L, "sim-survival" = 300L, "sim-competing-risks" = 300L, "sim-recurrent" = 150L, "sim-hurdle" = 500L)

bm_args <- function(seed) list(num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = ITER, num_chains = NUM_CHAINS, seed = seed)
bm_plain_args <- function(seed) c(bm_args(seed), list(verbose = FALSE))
wrapper_competitor <- function(pkg, r) {
  r <= competitor_reps && competitor_arg != "none" && (competitor_arg == "all" || pkg %in% strsplit(competitor_arg, ",")[[1]]) &&
    requireNamespace(pkg, quietly = TRUE)
}
covers <- function(lower, upper, truth) mean(lower <= truth & truth <= upper)
interval_metrics <- function(prefix, estimate, lower, upper, truth, suffix = "") {
  m <- list(sqrt(mean((estimate - truth)^2)), covers(lower, upper, truth), mean(upper - lower))
  names(m) <- paste0(c("rmse_", "cov_", "width_"), prefix, suffix)
  m
}
draws_interval <- function(draws, margin = 1) {  # rows of draws (margin 1) or columns (2): mean, 2.5% and 97.5%
  q <- apply(draws, margin, quantile, c(0.025, 0.975), names = FALSE)
  list(estimate = apply(draws, margin, mean), lower = q[1, ], upper = q[2, ])
}
quiet <- function(expr) { out <- NULL; utils::capture.output(out <- suppressWarnings(suppressMessages(expr))); out }
# bartMachine with the model of the other packages (competitors.R's MATCHED_OPTIONS: sparse = FALSE, sample_k = FALSE), the
# fit every competitor here is compared with; bartMachine at its defaults (bm_args) is reported but compared with no package
bm_matched_args <- function(seed) c(bm_args(seed), MATCHED_OPTIONS)
# value, wall seconds and CPU seconds (all threads) of expr
metered <- function(expr) {
  t0 <- elapsed(); c0 <- cpu_now(); v <- expr
  list(value = v, secs = elapsed() - t0, cpu = cpu_now() - c0)
}
# time_, cpu_ and, on the first replicate, mem_ (a fresh R process running adapter fit_predict_<adapter>(inputs), competitors.R's
# mem_probe()) of one method, suffixed
resources <- function(m, suffix, adapter, inputs, seed, r, ns) {
  out <- setNames(list(m$secs, m$cpu), paste0(c("time_", "cpu_"), suffix))
  if (r == 1) out[[paste0("mem_", suffix)]] <- mem_probe(adapter, inputs, NULL, NULL, seed, "", cores, ns = ns,
    sources = "study_wrappers.R")$mem
  out
}
# grid times for BART's survival functions: each time moved up to bartMachine's grid point at or above it, so that
# surv.bart / crisk.bart use bartMachine's grid (they build theirs from the distinct times)
onto_grid <- function(time, grid) grid[pmin(findInterval(time, grid, left.open = TRUE) + 1L, length(grid))]

# ---- causal effects ------------------------------------------------------------------------------------------------
simulate_causal <- function(setting, n) {
  X <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = runif(n), x4 = rbinom(n, 1, 0.5), x5 = runif(n))
  mu <- 1 + 2 * sin(X$x1) + X$x2^2 / 2 + 2 * X$x3 * X$x4
  tau <- 1 + 0.5 * X$x2 + X$x5
  e <- if (setting == "targeted") 0.8 * pnorm(3 * (mu - mean(mu)) / sd(mu) - 0.5 * X$x1) + 0.05 + runif(n) / 10 else
    pnorm(-0.2 + 0.6 * X$x1 - 0.4 * X$x2)
  z <- rbinom(n, 1, e)
  if (setting == "binary") {
    a <- (mu - 2) / 2; b <- a + tau / 2
    list(X = X, z = z, y = factor(rbinom(n, 1, pnorm(ifelse(z == 1, b, a))), levels = 0:1), ite = pnorm(b) - pnorm(a))
  } else {
    list(X = X, z = z, y = mu + tau * z + rnorm(n), ite = tau)
  }
}

causal_metrics <- function(icate, d, suffix) {  # icate: n x draws
  m <- list()
  for (est in c("ate", "att", "atc")) {
    units <- switch(est, ate = rep(TRUE, length(d$z)), att = d$z == 1, atc = d$z == 0)
    draws <- colMeans(icate[units, , drop = FALSE])
    truth <- mean(d$ite[units])
    q <- quantile(draws, c(0.025, 0.975), names = FALSE)
    m[[paste0("bias_", est, suffix)]] <- mean(draws) - truth
    m[[paste0("cov_", est, suffix)]] <- as.numeric(q[1] <= truth && truth <= q[2])
    m[[paste0("width_", est, suffix)]] <- q[2] - q[1]
  }
  ci <- draws_interval(icate)
  c(m, interval_metrics("cate", ci$estimate, ci$lower, ci$upper, d$ite, suffix))
}

run_causal <- function() {
  n <- WRAPPER_N[["sim-causal"]]
  for (setting in c("hill", "targeted", "binary")) for (r in seq_len(reps)) {
    seed <- 200000L + 1000L * match(setting, c("hill", "targeted", "binary")) + r
    set.seed(seed)
    d <- simulate_causal(setting, n)
    t0 <- elapsed()
    fit <- do.call(bart_machine_causal, c(list(X = d$X, treatment = d$z, y = d$y), bm_args(seed)))
    m <- c(causal_metrics(fit$cate_draws, d, ""), list(num_flagged = fit$num_flagged, time_bartmachine = elapsed() - t0))
    inputs <- list(d = d)
    if (wrapper_competitor("bartCause", r)) m <- c(m, tryCatch({
      mm <- metered(fit_predict_wr_causal_matched(inputs, NULL, NULL, seed, "", cores))
      bc <- metered(fit_predict_wr_causal_bartcause(inputs, NULL, NULL, seed, "", cores))
      c(causal_metrics(mm$value, d, "_matched"), resources(mm, "matched", "wr_causal_matched", inputs, seed, r, "bartMachine"),
        causal_metrics(bc$value, d, "_bartcause"), resources(bc, "bartcause", "wr_causal_bartcause", inputs, seed, r, "bartCause"))
    }, error = function(e) { message("bartCause: ", conditionMessage(e)); list(fail_bartcause = 1) }))
    if (wrapper_competitor("grf", r)) m <- c(m, tryCatch({  # a reference that is not BART
      t0 <- elapsed()
      y <- if (is.factor(d$y)) as.integer(d$y == "1") else d$y
      cf <- grf::causal_forest(as.matrix(d$X), y, d$z, seed = seed, num.threads = cores)
      g <- list(time_grf = elapsed() - t0)
      for (est in c("ate", "att", "atc")) {
        a <- grf::average_treatment_effect(cf, target.sample = switch(est, ate = "all", att = "treated", atc = "control"))
        units <- switch(est, ate = rep(TRUE, n), att = d$z == 1, atc = d$z == 0)
        truth <- mean(d$ite[units])
        g[[paste0("bias_", est, "_grf")]] <- a[["estimate"]] - truth
        g[[paste0("cov_", est, "_grf")]] <- as.numeric(abs(a[["estimate"]] - truth) <= 1.96 * a[["std.err"]])
        g[[paste0("width_", est, "_grf")]] <- 2 * 1.96 * a[["std.err"]]
      }
      p <- predict(cf, estimate.variance = TRUE)
      se <- sqrt(p$variance.estimates)
      c(g, interval_metrics("cate", p$predictions, p$predictions - 1.96 * se, p$predictions + 1.96 * se, d$ite, "_grf"))
    }, error = function(e) list(fail_grf = 1)))
    record(setting, n, r, m)
  }
}
# the compared causal fits (n x draws of the individual effects): bartMachine's S-learner with the propensity score and the
# other packages' model, and bartCause::bartc (the same S-learner with a BART propensity score, through dbarts)
fit_predict_wr_causal_matched <- function(X, y, X_test, seed, type, cores) {
  d <- X$d
  do.call(bartMachine::bart_machine_causal, c(list(X = d$X, treatment = d$z, y = d$y), bm_matched_args(seed)))$cate_draws
}
fit_predict_wr_causal_bartcause <- function(X, y, X_test, seed, type, cores) {
  d <- X$d
  yy <- if (is.factor(d$y)) as.integer(d$y == "1") else d$y
  bc <- quiet(bartCause::bartc(yy, d$z, d$X, seed = seed, verbose = FALSE, n.threads = cores))
  t(bartCause::extract(bc, type = "icate"))
}

# ---- discrete-time survival and competing risks ----------------------------------------------------------------------
SURV_K <- 20L
RMST_HORIZON <- 6
surv_X <- function(n) data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n), x4 = runif(n), x5 = runif(n))
surv_risk <- function(X) 1.5 * sin(pi * X$x1) - 1 + 1.2 * (X$x2 > 0.5) - 0.8 * X$x3
surv_true <- function(X, t) exp(-outer(exp(surv_risk(X)), (t / 5)^1.5))  # n x length(t)

# the area under a step function that is S[, j - 1] on [t_{j-1}, t_j) (S[, 0] = 1, t_0 = 0), up to the horizon
step_rmst <- function(S, times, horizon) {
  left <- cbind(1, S[, -ncol(S), drop = FALSE])
  widths <- pmax(0, pmin(times, horizon) - pmin(c(0, head(times, -1)), horizon))
  drop(left %*% widths)
}

run_survival <- function() {
  n <- WRAPPER_N[["sim-survival"]]; n_test <- 100L
  for (r in seq_len(reps)) {
    seed <- 210000L + r
    set.seed(seed)
    X <- surv_X(n); X_test <- surv_X(n_test)
    t_event <- 5 * (rexp(n) / exp(surv_risk(X)))^(1 / 1.5)
    t_censor <- runif(n, 0, 15)
    time <- pmin(t_event, t_censor); status <- as.integer(t_event <= t_censor)
    inputs <- list(X = X, X_test = X_test, time = time, status = status)
    t0 <- elapsed()
    fit <- fit_predict_wr_surv_bm(inputs, NULL, NULL, seed, "", cores, args = bm_args(seed))
    secs <- elapsed() - t0
    truth <- surv_true(X_test, fit$times)
    rmst_truth <- step_rmst(truth, fit$times, RMST_HORIZON)
    surv_metrics <- function(pred, suffix) c(
      interval_metrics("surv", c(pred$survival), c(pred$survival_lower), c(pred$survival_upper), c(truth), suffix),
      interval_metrics("rmst", pred$rmst$estimate, pred$rmst$lower, pred$rmst$upper, rmst_truth, suffix))
    m <- c(surv_metrics(fit$pred, ""), list(share_censored = 1 - mean(status), time_bartmachine = secs))
    if (wrapper_competitor("BART", r)) m <- c(m, tryCatch({
      mm <- metered(fit_predict_wr_surv_bm(inputs, NULL, NULL, seed, "", cores))
      inputs$grid <- mm$value$times
      bb <- metered(fit_predict_wr_surv_bart(inputs, NULL, NULL, seed, "", cores))
      b <- bb$value
      K <- length(b$times)
      S <- b$surv.test  # ndpost x (n_test * K), subject-major
      ci <- draws_interval(S, 2)
      truth_b <- surv_true(X_test, b$times)
      rmst_draws <- vapply(seq_len(n_test), function(i) step_rmst(S[, (i - 1) * K + seq_len(K), drop = FALSE], b$times, RMST_HORIZON),
        numeric(nrow(S)))  # ndpost x n_test
      rci <- draws_interval(rmst_draws, 2)
      c(surv_metrics(mm$value$pred, "_matched"), resources(mm, "matched", "wr_surv_bm", inputs, seed, r, "bartMachine"),
        interval_metrics("surv", ci$estimate, ci$lower, ci$upper, c(t(truth_b)), "_bart"),
        interval_metrics("rmst", rci$estimate, rci$lower, rci$upper, step_rmst(truth_b, b$times, RMST_HORIZON), "_bart"),
        resources(bb, "bart", "wr_surv_bart", inputs, seed, r, "BART"))
    }, error = function(e) { message("surv.bart: ", conditionMessage(e)); list(fail_bart = 1) }))
    record("survival", n, r, m)
  }
}
# bartMachine's survival model and its predictions (args: bartMachine's arguments; the other packages' model by default)
fit_predict_wr_surv_bm <- function(X, y, X_test, seed, type, cores, args = bm_matched_args(seed)) {
  fit <- do.call(bartMachine::bart_machine_survival, c(list(X = X$X, time = X$time, event = X$status, num_time_points = SURV_K), args))
  list(times = fit$times, pred = predict(fit, X$X_test, rmst_horizon = RMST_HORIZON, keep_draws = TRUE))
}
# BART::surv.bart on bartMachine's grid (X$grid), with bartMachine's probit (no offset)
fit_predict_wr_surv_bart <- function(X, y, X_test, seed, type, cores) {
  quiet(BART::surv.bart(x.train = as.matrix(X$X), times = onto_grid(X$time, X$grid), delta = X$status, x.test = as.matrix(X$X_test),
    offset = 0, ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, keepevery = THIN, seed = seed))
}

run_competing_risks <- function() {
  n <- WRAPPER_N[["sim-competing-risks"]]; n_test <- 100L
  rates <- function(X) cbind(0.12 * exp(1.2 * sin(pi * X$x1) - 0.5), 0.08 * exp(1.5 * (X$x2 - 0.5) + 0.5 * X$x3))
  cif_true <- function(X, t, cause) {
    l <- rates(X); total <- rowSums(l)
    (l[, cause] / total) * (1 - exp(-outer(total, t)))
  }
  for (r in seq_len(reps)) {
    seed <- 220000L + r
    set.seed(seed)
    X <- surv_X(n); X_test <- surv_X(n_test)
    l <- rates(X)
    t1 <- rexp(n, l[, 1]); t2 <- rexp(n, l[, 2]); t_censor <- runif(n, 0, 15)
    time <- pmin(t1, t2, t_censor)
    cause <- ifelse(time == t_censor, 0L, ifelse(t1 < t2, 1L, 2L))
    inputs <- list(X = X, X_test = X_test, time = time, cause = cause)
    t0 <- elapsed()
    fit <- fit_predict_wr_crisk_bm(inputs, NULL, NULL, seed, "", cores, args = bm_args(seed))
    secs <- elapsed() - t0
    crisk_metrics <- function(f, suffix) {
      pred <- f$pred; out <- list()
      for (k in 1:2) out <- c(out, interval_metrics(paste0("cif", k), c(pred$incidence[, , k]), c(pred$incidence_lower[, , k]),
        c(pred$incidence_upper[, , k]), c(cif_true(X_test, f$times, k)), suffix))
      S_true <- 1 - cif_true(X_test, f$times, 1) - cif_true(X_test, f$times, 2)
      c(out, interval_metrics("surv", c(pred$survival), c(pred$survival_lower), c(pred$survival_upper), c(S_true), suffix))
    }
    m <- c(list(share_censored = mean(cause == 0), time_bartmachine = secs), crisk_metrics(fit, ""))
    if (wrapper_competitor("BART", r)) m <- c(m, tryCatch({
      mm <- metered(fit_predict_wr_crisk_bm(inputs, NULL, NULL, seed, "", cores))
      inputs$grid <- mm$value$times
      bb <- metered(fit_predict_wr_crisk_bart(inputs, NULL, NULL, seed, "", cores))
      b <- bb$value
      out <- c(crisk_metrics(mm$value, "_matched"), resources(mm, "matched", "wr_crisk_bm", inputs, seed, r, "bartMachine"),
        resources(bb, "bart", "wr_crisk_bart", inputs, seed, r, "BART"))
      for (k in 1:2) {
        ci <- draws_interval(if (k == 1) b$cif.test else b$cif.test2, 2)
        out <- c(out, interval_metrics(paste0("cif", k), ci$estimate, ci$lower, ci$upper, c(t(cif_true(X_test, b$times, k))), "_bart"))
      }
      ci <- draws_interval(b$surv.test, 2)
      S_true <- 1 - cif_true(X_test, b$times, 1) - cif_true(X_test, b$times, 2)
      c(out, interval_metrics("surv", ci$estimate, ci$lower, ci$upper, c(t(S_true)), "_bart"))
    }, error = function(e) { message("crisk.bart: ", conditionMessage(e)); list(fail_bart = 1) }))
    record("competing-risks", n, r, m)
  }
}
fit_predict_wr_crisk_bm <- function(X, y, X_test, seed, type, cores, args = bm_matched_args(seed)) {
  fit <- do.call(bartMachine::bart_machine_competing_risks, c(list(X = X$X, time = X$time, event = X$cause, num_time_points = SURV_K), args))
  list(times = fit$times, pred = predict(fit, X$X_test))
}
# BART::crisk.bart (its factorisation: cause 1, then cause 2 among the records without cause 1, as bartMachine's) on
# bartMachine's grid, with no probit offsets
fit_predict_wr_crisk_bart <- function(X, y, X_test, seed, type, cores) {
  quiet(BART::crisk.bart(x.train = as.matrix(X$X), times = onto_grid(X$time, X$grid), delta = X$cause, x.test = as.matrix(X$X_test),
    offset = 0, offset2 = 0, ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, keepevery = THIN, seed = seed))
}

# ---- recurrent events ------------------------------------------------------------------------------------------------
run_recurrent <- function() {
  n <- WRAPPER_N[["sim-recurrent"]]; n_test <- 50L
  daily <- function(X) pnorm(-2 + 0.8 * sin(pi * X$x1) + 0.6 * X$x2)
  simulate <- function(m) {
    X <- data.frame(x1 = runif(m), x2 = runif(m), x3 = runif(m))
    end_time <- sample(20:60, m, replace = TRUE)
    p <- daily(X)
    event_times <- lapply(seq_len(m), function(i) which(runif(end_time[i]) < p[i]))
    list(X = X, end_time = end_time, event_times = lapply(event_times, as.numeric), p = p)
  }
  for (r in seq_len(reps)) {
    seed <- 230000L + r
    set.seed(seed)
    d <- simulate(n); d_test <- simulate(n_test)
    t0 <- elapsed()
    fit <- do.call(bart_machine_recurrent, c(list(X = d$X, event_times = d$event_times, end_time = d$end_time), bm_args(seed)))
    # the model knows no day after the last of its time grid: end the test subjects' follow-up there
    last_day <- max(fit$times)
    d_test$end_time <- pmin(d_test$end_time, last_day)
    d_test$event_times <- lapply(d_test$event_times, function(e) e[e <= last_day])
    pred <- predict(fit, d_test$X, d_test$event_times, d_test$end_time)
    secs <- elapsed() - t0
    records <- pred$records
    p_true <- d_test$p[records$subject]
    events_true <- d_test$p * d_test$end_time
    m <- c(interval_metrics("intensity", records$intensity, records$intensity_lower, records$intensity_upper, p_true),
      interval_metrics("events", pred$expected_events$estimate, pred$expected_events$lower, pred$expected_events$upper, events_true),
      list(time_bartmachine = secs))
    if (wrapper_competitor("BART", r)) m <- c(m, tryCatch({
      inputs <- list(d = d, d_test = d_test)
      mm <- metered(fit_predict_wr_recur_bm(inputs, NULL, NULL, seed, "", cores))
      pm <- mm$value$pred
      # BART::pbart on bartMachine's person-time records (recur.bart's model: recur.pre.bart builds the same t, v and N),
      # with bartMachine's probit (binaryOffset = 0)
      inputs$fit <- mm$value$fit
      inputs$records <- pm$records
      bb <- metered(fit_predict_wr_recur_bart(inputs, NULL, NULL, seed, "", cores))
      b <- bb$value
      p_true_m <- d_test$p[pm$records$subject]
      ci <- draws_interval(b$prob.test, 2)
      totals <- t(rowsum(t(b$prob.test), pm$records$subject))  # draws x subjects
      eci <- draws_interval(totals, 2)
      c(interval_metrics("intensity", pm$records$intensity, pm$records$intensity_lower, pm$records$intensity_upper, p_true_m, "_matched"),
        interval_metrics("events", pm$expected_events$estimate, pm$expected_events$lower, pm$expected_events$upper, events_true, "_matched"),
        resources(mm, "matched", "wr_recur_bm", list(d = d, d_test = d_test), seed, r, "bartMachine"),
        interval_metrics("intensity", ci$estimate, ci$lower, ci$upper, p_true_m, "_bart"),
        interval_metrics("events", eci$estimate, eci$lower, eci$upper, events_true, "_bart"),
        resources(bb, "bart", "wr_recur_bart", inputs, seed, r, "BART"))
    }, error = function(e) { message("pbart: ", conditionMessage(e)); list(fail_bart = 1) }))
    record("recurrent", n, r, m)
  }
}
fit_predict_wr_recur_bm <- function(X, y, X_test, seed, type, cores) {
  d <- X$d; d_test <- X$d_test
  fit <- do.call(bartMachine::bart_machine_recurrent, c(list(X = d$X, event_times = d$event_times, end_time = d$end_time), bm_matched_args(seed)))
  last_day <- max(fit$times)
  d_test$end_time <- pmin(d_test$end_time, last_day)
  d_test$event_times <- lapply(d_test$event_times, function(e) e[e <= last_day])
  list(fit = fit, pred = predict(fit, d_test$X, d_test$event_times, d_test$end_time))
}
fit_predict_wr_recur_bart <- function(X, y, X_test, seed, type, cores) {
  pt <- X$fit$person_time; records <- X$records; d <- X$d; d_test <- X$d_test
  X_train <- cbind(as.matrix(d$X[pt$subject, ]), time = X$fit$times[pt$time_position], num_previous = pt$num_previous, time_since = pt$time_since)
  X_new <- cbind(as.matrix(d_test$X[records$subject, ]), time = records$time, num_previous = records$num_previous, time_since = records$time_since)
  quiet(BART::pbart(X_train, pt$y, X_new, ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, keepevery = THIN, binaryOffset = 0))
}

# ---- two-part (hurdle) model -----------------------------------------------------------------------------------------
run_hurdle <- function() {
  n <- WRAPPER_N[["sim-hurdle"]]; n_test <- 500L
  sigma <- 0.5
  simulate <- function(m) {
    X <- data.frame(x1 = runif(m), x2 = runif(m), x3 = runif(m), x4 = runif(m), x5 = runif(m))
    p <- pnorm(1.5 * sin(pi * X$x1) - 0.8 + 0.8 * (X$x2 - 0.5))
    mu <- 0.5 + 1.5 * X$x3 + X$x4^2
    y <- ifelse(runif(m) < p, exp(mu + sigma * rnorm(m)), 0)
    list(X = X, y = y, p = p, mean = p * exp(mu + sigma^2 / 2))
  }
  for (r in seq_len(reps)) {
    seed <- 240000L + r
    set.seed(seed)
    d <- simulate(n); d_test <- simulate(n_test)
    t0 <- elapsed()
    fit <- do.call(bart_machine_hurdle, c(list(X = d$X, y = d$y), bm_args(seed)))
    s <- predict(fit, d_test$X)$summary
    secs <- elapsed() - t0
    m <- c(interval_metrics("mean", s$y_hat, s$ci_lower, s$ci_upper, d_test$mean),
      list(cov_pi_y = covers(s$pi_lower, s$pi_upper, d_test$y), width_pi_y = mean(s$pi_upper - s$pi_lower),
        mae_pzero = mean(abs(s$prob_zero - (1 - d_test$p))), share_zero = mean(d$y == 0), time_bartmachine = secs))
    plain <- do.call(bartMachine, c(list(X = d$X, y = d$y), bm_plain_args(seed)))
    ci <- calc_credible_intervals(plain, d_test$X)
    ends <- calc_prediction_intervals(plain, d_test$X)
    m <- c(m, interval_metrics("mean", predict(plain, d_test$X), ci[, 1], ci[, 2], d_test$mean, "_plain"),
      list(cov_pi_y_plain = covers(ends[, 1], ends[, 2], d_test$y), width_pi_y_plain = mean(ends[, 2] - ends[, 1])))
    record("hurdle", n, r, m)
  }
}

read_forest_fires <- function() {
  tryCatch({
    d <- read_arff(download_to_temp("https://openml.org/data/v1/download/22111826/forest_fires.arff", ".arff"))
    d$month <- factor(d$month); d$day <- factor(d$day)
    list(name = "ctr23_forest_fires", X = d[, setdiff(names(d), "area")], y = d$area)
  }, error = function(e) {
    message("forest_fires download failed (", conditionMessage(e), "): datasets/r_forestfires.csv instead")
    d <- read.csv(file.path(datasets_dir, "r_forestfires.csv"))
    list(name = "r_forestfires", X = d[, setdiff(names(d), "y")], y = d$y)
  })
}

bench_hurdle <- function() {
  d <- read_forest_fires()
  n <- length(d$y)
  set.seed(250000L)
  fold <- sample(rep_len(seq_len(FOLDS), n))
  for (k in seq_len(FOLDS)) guarded(d$name, {
    train <- fold != k
    X <- d$X[train, , drop = FALSE]; y <- d$y[train]; X_test <- d$X[!train, , drop = FALSE]; y_test <- d$y[!train]
    seed <- 250000L + k
    t0 <- elapsed()
    fit <- do.call(bart_machine_hurdle, c(list(X = X, y = y), bm_args(seed)))
    s <- predict(fit, X_test)$summary
    m <- list(rmse = sqrt(mean((s$y_hat - y_test)^2)), mae = mean(abs(s$y_hat - y_test)),
      cov_pi_y = covers(s$pi_lower, s$pi_upper, y_test), width_pi_y = mean(s$pi_upper - s$pi_lower),
      share_zero = mean(y == 0), time_bartmachine = elapsed() - t0)
    plain <- do.call(bartMachine, c(list(X = X, y = y), bm_plain_args(seed)))
    yhat <- predict(plain, X_test)
    ends <- calc_prediction_intervals(plain, X_test)
    m <- c(m, list(rmse_plain = sqrt(mean((yhat - y_test)^2)), mae_plain = mean(abs(yhat - y_test)),
      cov_pi_y_plain = covers(ends[, 1], ends[, 2], y_test), width_pi_y_plain = mean(ends[, 2] - ends[, 1])))
    logged <- do.call(bartMachine, c(list(X = X, y = log1p(y)), bm_plain_args(seed)))
    yhat <- pmax(0, expm1(predict(logged, X_test)))  # the back-transformed posterior mean of log(1 + y)
    ends <- expm1(calc_prediction_intervals(logged, X_test))
    ends[] <- pmax(0, ends)
    m <- c(m, list(rmse_log1p = sqrt(mean((yhat - y_test)^2)), mae_log1p = mean(abs(yhat - y_test)),
      cov_pi_y_log1p = covers(ends[, 1], ends[, 2], y_test), width_pi_y_log1p = mean(ends[, 2] - ends[, 1])))
    record(d$name, n, k, m)
  })
}

WRAPPER_COMPONENTS <- list(
  "sim-causal" = run_causal,
  "sim-survival" = run_survival,
  "sim-competing-risks" = run_competing_risks,
  "sim-recurrent" = run_recurrent,
  "sim-hurdle" = run_hurdle,
  "bench-hurdle" = bench_hurdle
)

# ---- report (called by analyze_study.R, whose table_of() and emit() it uses) -----------------------------------------
report_wrappers <- function(d) {
  d <- d[d$component %in% names(WRAPPER_COMPONENTS), ]
  if (!nrow(d)) return(invisible())
  emit("## Models built on the fits (2.3.0; reported only, never gated)")
  emit("")
  emit("bartMachine's wrappers against the truth of each simulation. The first table of each model is bartMachine at its",
    " defaults (`sparse = TRUE`, but FALSE for causal effects, and a sampled k for the probit models), compared with no other package. The packages that fit",
    " the same kind of model are compared only with `matched`, bartMachine with their model (`sparse = FALSE, sample_k =",
    " FALSE`) on the same replicates: `_bart` for BART's surv.bart and crisk.bart (on bartMachine's time grid) and pbart on",
    " bartMachine's person-time records (recur.bart's model), all with bartMachine's probit (no offset); `_bartcause` for",
    " bartCause::bartc (the S-learner with a BART propensity score, through dbarts). Near matches: BART never splits a node",
    " into a child with fewer than 5 records; bartCause estimates the propensity score with its own fit. `_grf` is a causal",
    " forest, a reference that is not BART; `_plain`: bartMachine on y itself, `_log1p`: on log(1 + y). `cov_*` is the",
    " coverage of 95% intervals; `time_*` the wall seconds and `cpu_*` the CPU seconds (all threads) of the fit and",
    " predictions; `mem_*` the peak MB of the fit in a fresh R process, first replicate only. The competitors run on the",
    " first replicates only.")
  emit("")
  with_suffixes <- function(base, keys) c(base, as.vector(outer(base, keys, paste, sep = "_")))
  tables <- list(
    "sim-causal" = with_suffixes(c("bias_ate", "cov_ate", "width_ate", "cov_att", "cov_atc", "rmse_cate", "cov_cate", "width_cate"), c("matched", "bartcause", "grf")),
    "sim-survival" = with_suffixes(c("rmse_surv", "cov_surv", "width_surv", "rmse_rmst", "cov_rmst", "width_rmst"), c("matched", "bart")),
    "sim-competing-risks" = with_suffixes(c("rmse_cif1", "cov_cif1", "rmse_cif2", "cov_cif2", "rmse_surv", "cov_surv"), c("matched", "bart")),
    "sim-recurrent" = with_suffixes(c("rmse_intensity", "cov_intensity", "rmse_events", "cov_events"), c("matched", "bart")),
    "sim-hurdle" = c(with_suffixes(c("rmse_mean", "cov_mean", "width_mean", "cov_pi_y", "width_pi_y"), "plain"), "mae_pzero"),
    "bench-hurdle" = with_suffixes(c("rmse", "mae", "cov_pi_y", "width_pi_y"), c("plain", "log1p")))
  method_re <- "_(matched|bartcause|grf|bart|plain|log1p)$"
  for (comp in names(tables)) {
    sub <- d[d$component == comp, ]
    if (!nrow(sub)) next
    emit("### ", comp)
    emit("")
    metrics <- tables[[comp]]
    # one table per method, so that the tables stay narrow
    methods <- unique(c("", sub(paste0("^.*?", method_re), "\\1", grep(method_re, metrics, value = TRUE))))
    for (method in methods) {
      ms <- if (method == "") metrics[!grepl(method_re, metrics)] else grep(paste0("_", method, "$"), metrics, value = TRUE)
      tag <- if (method == "") "bartmachine" else method
      ms <- c(ms, paste0(c("time_", "cpu_", "mem_"), tag))
      if (any(ms %in% sub$metric)) {
        emit(if (method == "") "bartMachine at its defaults:" else if (method == "matched")
          "bartMachine with the other packages' model (matched):" else paste0(method, ":"))
        emit("")
        table_of(sub, ms)
      }
    }
  }
}
