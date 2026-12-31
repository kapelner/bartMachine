# The calibration components of the additions to the sampler and the second forests of 2.3.0 (R/src/bart_augment.h), sourced by
# run_study.R, whose globals (record, reps, cores, NUM_TREES, BURN_IN, ITER, NUM_CHAINS, CALIBRATION_DIR, datasets_dir, competitor_reps,
# competitors) they use. Each compares bartMachine with the R packages that fit the same model, where one is installed, against the truth of a
# simulation; metrics carry the fit's name as a suffix (_bartmachine, _bartmachine_plain, _matched, _rbart_vi, ...).
#   sim-linear-part             y = linear + nonlinear part; also the DGP of sim-linear: does a linear part fix its prediction intervals? (no package fits the same model)
#   sim-grouped                 grouped data with random intercepts: bartMachine, dbarts::rbart_vi
#   sim-aft                     right-censored log times (AFT): bartMachine, BART::abart, and bartMachine ignoring the censoring
#   sim-ordinal                 a cumulative probit and a cumulative cloglog with 4 levels: bartMachine with each link (no package fits the same model)
#   sim-heteroskedastic-forest  y = f(x) + s(x) e, and Friedman with 300 predictors: bartMachine with and without the variance forest, stochtree
#   sim-bcf                     the DGP of Hahn et al. (2020): bartMachine's BCF, stochtree::bcf, bcf::bcf, and bartMachine with the treatment as a predictor
#   bench-forestfires-hetero    datasets/r_forestfires.csv, 10 folds: the prediction intervals with and without the variance forest, stochtree
# Comparisons with other packages (first --competitor-reps replicates) are of the same model: each competitor is set to
# bartMachine's priors where an argument allows, and compared with "matched", bartMachine with the competitor's model
# (sparse = FALSE; for the variance forest also sigma0^2 = var(y), as stochtree), on the same data; bartMachine at its
# defaults is compared with no package. abart: centred at the midrange and given bartMachine's sigma-hat; it never splits a
# node into a child with fewer than 5 records. stochtree (variance forest, BCF): bartMachine's leaf variances, no minimum leaf
# size or depth limit; it centres at the mean of y. bcf::bcf is not run (a different treatment coding). Every compared fit
# records seconds and CPU seconds, and on the first replicate its peak memory in a fresh R process (mem_<suffix>).
SAMPLER_COMPONENTS <- c("sim-linear-part", "sim-grouped", "sim-aft", "sim-ordinal", "sim-heteroskedastic-forest", "sim-bcf", "bench-forestfires-hetero")

sampler_n <- function() as.integer(strsplit(Sys.getenv("BART_STUDY_SAMPLER_N", "500,2000"), ",")[[1]])
N_TEST <- 1000L

has <- function(pkg) requireNamespace(pkg, quietly = TRUE)
# value, wall seconds and CPU seconds (all threads; cpu_now() from competitors.R)
timed <- function(expr) {
  t0 <- proc.time()[["elapsed"]]; c0 <- cpu_now(); value <- expr
  list(value = value, seconds = proc.time()[["elapsed"]] - t0, cpu = cpu_now() - c0)
}
# peak MB of a compared fit in a fresh R process (competitors.R's mem_probe() running fit_predict_<adapter>(inputs) of this
# file), on the first replicate only, as mem_<suffix>
probe_mem <- function(adapter, inputs, seed, r, suffix, ns) {
  if (r != 1) return(list())
  setNames(list(mem_probe(adapter, inputs, NULL, NULL, seed, "", cores, ns = ns, sources = "study_sampler.R")$mem), paste0("mem_", suffix))
}
# runs a competitor; on an error records nothing for it and says why
attempt <- function(name, expr) tryCatch(expr, error = function(e) { message(name, " failed: ", conditionMessage(e)); NULL })
# suffixed() comes from competitors.R (sourced first); a copy here without its empty-input guard replaced it and broke every simulation

fit_bm <- function(X, y, seed, ...) bartMachine(X, y, num_trees = NUM_TREES, num_burn_in = BURN_IN, num_samples = ITER, num_chains = NUM_CHAINS,
  seed = seed, verbose = FALSE, ...)

# regression metrics against the truth f at test rows: RMSE, coverage and width of 95% credible intervals of f and prediction intervals of y
regression_truth_metrics <- function(f_hat, f_draws, f_true, y_test, pint = NULL) {
  ci <- t(apply(f_draws, 1, quantile, c(0.025, 0.975)))
  out <- list(rmse_f = sqrt(mean((f_hat - f_true)^2)), ci_coverage = mean(ci[, 1] <= f_true & f_true <= ci[, 2]),
    ci_width = mean(ci[, 2] - ci[, 1]))
  if (!is.null(pint)) {
    out$pi_coverage <- mean(pint[, 1] <= y_test & y_test <= pint[, 2])
    out$pi_width <- mean(pint[, 2] - pint[, 1])
  }
  out
}

bm_regression_metrics <- function(m, X_test, f_true, y_test) {
  post <- bart_machine_get_posterior(m, X_test)
  regression_truth_metrics(post$y_hat, post$y_hat_posterior_samples, f_true, y_test, calc_prediction_intervals(m, X_test))
}

# ---------------------------------------------------------------------------------------------------------------------
run_linear_part <- function() {
  dgps <- list(
    "linear-plus-nonlinear" = list(f = function(X) 3 * X[, 1] - 2 * X[, 2] + 2 * sin(pi * X[, 3] * X[, 4]), linear = c("X1", "X2"), sd = 0.5,
      beta = c(3, -2)),
    "sim-linear" = list(f = function(X) 3 * X[, 1] - 2 * X[, 2] + X[, 3] + 0.5 * X[, 4], linear = paste0("X", 1 : 4), sd = 0.5, beta = c(3, -2, 1, 0.5)))
  for (setting in names(dgps)) for (n in sampler_n()) for (r in seq_len(reps)) {
    d <- dgps[[setting]]
    seed <- 2300000L + 1000L * match(setting, names(dgps)) + 100L * match(n, sampler_n()) + r
    set.seed(seed)
    X <- as.data.frame(matrix(runif((n + N_TEST) * 10), ncol = 10)); names(X) <- paste0("X", 1 : 10)
    f <- d$f(as.matrix(X)); y <- f + rnorm(n + N_TEST, 0, d$sd)
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    plain <- timed(fit_bm(X[tr, ], y[tr], seed))
    lin <- timed(fit_bm(X[tr, ], y[tr], seed, linear_covariates = d$linear))
    metrics <- c(suffixed(c(bm_regression_metrics(plain$value, X[te, ], f[te], y[te]), seconds = plain$seconds, cpu = plain$cpu), "bartmachine_plain"),
      suffixed(c(bm_regression_metrics(lin$value, X[te, ], f[te], y[te]), seconds = lin$seconds, cpu = lin$cpu), "bartmachine"))
    beta <- get_linear_part(lin$value)$beta
    ci <- apply(beta, 2, quantile, c(0.025, 0.975))
    metrics$beta_coverage_bartmachine <- mean(ci[1, ] <= d$beta & d$beta <= ci[2, ])
    metrics$beta_bias_bartmachine <- mean(colMeans(beta) - d$beta)
    # stan4bart (a linear part plus BART) is not run: its priors on sigma (exponential) and on the coefficients (rstanarm's)
    # cannot be set to bartMachine's (scaled inverse chi-square on sigma^2; its prior on the linear part)
    record(setting, n, r, metrics)
  }
}

# ---------------------------------------------------------------------------------------------------------------------
run_grouped <- function() {
  G <- 20L
  for (n in sampler_n()) for (r in seq_len(reps)) {
    seed <- 2310000L + 100L * match(n, sampler_n()) + r
    set.seed(seed)
    b <- rnorm(G)
    X <- as.data.frame(matrix(runif((n + N_TEST) * 5), ncol = 5)); names(X) <- paste0("X", 1 : 5)
    X$g <- factor(sample(sprintf("g%02d", seq_len(G)), n + N_TEST, TRUE), levels = sprintf("g%02d", seq_len(G)))
    f <- 10 * sin(pi * X$X1 * X$X2) + 5 * X$X3 + b[as.integer(X$g)]
    y <- f + rnorm(n + N_TEST)
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    plain <- timed(fit_bm(X[tr, ], y[tr], seed))  # the group as a factor predictor
    ri <- timed(fit_bm(X[tr, ], y[tr], seed, random_intercepts = "g"))
    metrics <- c(suffixed(c(bm_regression_metrics(plain$value, X[te, ], f[te], y[te]), seconds = plain$seconds, cpu = plain$cpu), "bartmachine_plain"),
      suffixed(c(bm_regression_metrics(ri$value, X[te, ], f[te], y[te]), seconds = ri$seconds, cpu = ri$cpu), "bartmachine"))
    lp <- get_linear_part(ri$value)
    metrics$tau_sq_mean_bartmachine <- mean(lp$tau_sq)
    metrics$tau_sq_covered_bartmachine <- as.numeric(quantile(lp$tau_sq, 0.025) <= 1 & 1 <= quantile(lp$tau_sq, 0.975))
    b_hat <- colMeans(lp$random_intercepts)
    metrics$b_cor_bartmachine <- cor(b_hat, b)
    # stan4bart is not run: its priors on the group sd (rstanarm's decov(), a gamma on the sd scaled by sigma) and on sigma
    # (exponential) cannot be set to bartMachine's (half-Cauchy on tau since 2.4.0; scaled inverse chi-square on sigma^2)
    if (r <= competitor_reps && has("dbarts")) {
      inputs <- list(X = X[tr, ], y = y[tr], X_test = X[te, ])
      mt <- timed(fit_predict_sp_ri_matched(inputs, NULL, NULL, seed, "", cores))
      metrics <- c(metrics, suffixed(c(bm_regression_metrics(mt$value, X[te, ], f[te], y[te]), seconds = mt$seconds, cpu = mt$cpu), "matched"),
        probe_mem("sp_ri_matched", inputs, seed, r, "matched", "bartMachine"))
      inputs$sig_sq_est <- mt$value$sig_sq_est
      rb <- attempt("rbart_vi", timed(fit_predict_sp_ri_rbart(inputs, NULL, NULL, seed, "", cores)))
      if (!is.null(rb)) {
        # its test predictions leave out the random intercepts: add each test row's group's draws
        # yhat.test and ranef are chains x draws x (test rows | groups): flattened the same way, draws in the same order
        ranef <- rb$value$ranef
        ranef_draws <- t(matrix(ranef, ncol = dim(ranef)[3], dimnames = list(NULL, dimnames(ranef)[[3]])))  # groups x draws
        draws <- t(matrix(rb$value$yhat.test, ncol = N_TEST)) + ranef_draws[as.character(X$g[te]), , drop = FALSE]  # rows x draws
        sig <- as.vector(rb$value$sigma)
        pint <- t(vapply(seq_len(N_TEST), function(i) quantile(draws[i, ] + rnorm(length(sig), 0, sig), c(0.025, 0.975)), numeric(2)))
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(draws), draws, f[te], y[te], pint), seconds = rb$seconds, cpu = rb$cpu), "rbart_vi"),
          probe_mem("sp_ri_rbart", inputs, seed, r, "rbart_vi", "dbarts"))
      }
    }
    record("random-intercepts-20-groups", n, r, metrics)
  }
}

fit_predict_sp_ri_matched <- function(X, y, X_test, seed, type, cores) fit_bm(X$X, X$y, seed, random_intercepts = "g", sparse = FALSE)
# dbarts::rbart_vi with bartMachine's random-intercept model: tau ~ half-Cauchy(0, sigma-hat) (bartMachine's prior since 2.4.0,
# given to rbart_vi as the log density of the sd), bartMachine's sigma-hat and every draw kept. Left unmatched: during burn-in
# rbart_vi rescales its leaf prior to the range of y minus the intercepts (bartMachine: the range of y)
fit_predict_sp_ri_rbart <- function(X, y, X_test, seed, type, cores) {
  s2 <- X$sig_sq_est
  if (is.null(s2)) s2 <- fit_predict_sp_ri_matched(X, y, X_test, seed, type, cores)$sig_sq_est
  ri_prior <- eval(substitute(function(x, rel.scale) log(2 / pi) - 0.5 * log(S2) - log1p(x^2 / S2), list(S2 = s2)))
  dat <- X$X; dat$y <- X$y
  eval(substitute(dbarts::rbart_vi(y ~ X1 + X2 + X3 + X4 + X5, data = DAT, test = TEST, group.by = G, group.by.test = GT,
    prior = PRIOR, sigest = SIGEST, n.thin = 1, n.trees = NUM_TREES, n.burn = BURN_IN, n.samples = ITER / NUM_CHAINS,
    n.chains = NUM_CHAINS, n.threads = 1, seed = SEED, verbose = FALSE),
    list(DAT = dat, TEST = X$X_test, G = X$X$g, GT = X$X_test$g, PRIOR = ri_prior, SIGEST = sqrt(s2), SEED = seed)))
}

# ---------------------------------------------------------------------------------------------------------------------
# The mean of the exponential censoring time: heavy (about 60% censored) and light censoring (about 10%). BART::abart fits the light case
# without bias but is biased upward by about 0.9 under heavy censoring, with the event indicator as its documentation says (delta = 1 for
# an event; reversed it is biased by -0.5) and with or without its centring (offset); bartMachine's AFT is unbiased on the same data
# (calibration/sampler_additions/README.md). So abart is compared in both.
AFT_CENSORING <- c("aft-right-censored" = 8, "aft-light-censoring" = 60)

run_aft <- function() {
  for (setting in names(AFT_CENSORING)) for (n in sampler_n()) for (r in seq_len(reps)) {
    seed <- 2320000L + 10000L * (match(setting, names(AFT_CENSORING)) - 1L) + 100L * match(n, sampler_n()) + r
    set.seed(seed)
    X <- as.data.frame(matrix(runif((n + N_TEST) * 5), ncol = 5)); names(X) <- paste0("X", 1 : 5)
    f <- 1 + sin(pi * X$X1 * X$X2) + X$X3
    log_t <- f + rnorm(n + N_TEST, 0, 0.5)
    log_c <- log(rexp(n + N_TEST, 1 / AFT_CENSORING[[setting]]))
    y <- pmin(log_t, log_c); censored <- log_t > log_c
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    aft <- timed(fit_bm(X[tr, ], y[tr], seed, censored = censored[tr]))
    naive <- timed(fit_bm(X[tr, ], y[tr], seed))
    metrics <- c(list(share_censored = mean(censored[tr])),
      suffixed(c(bm_regression_metrics(aft$value, X[te, ], f[te], log_t[te]), seconds = aft$seconds, cpu = aft$cpu), "bartmachine"),
      suffixed(c(bm_regression_metrics(naive$value, X[te, ], f[te], log_t[te]), seconds = naive$seconds, cpu = naive$cpu), "bartmachine_ignoring_censoring"))
    if (r <= competitor_reps && has("BART")) {
      inputs <- list(X = X[tr, ], y = y[tr], censored = censored[tr], X_test = X[te, ])
      # bartMachine's AFT with abart's model (sparse = FALSE) and abart with bartMachine's centre and sigma-hat
      mt <- timed(fit_predict_sp_aft_matched(inputs, NULL, NULL, seed, "", cores))
      metrics <- c(metrics, suffixed(c(bm_regression_metrics(mt$value, X[te, ], f[te], log_t[te]), seconds = mt$seconds, cpu = mt$cpu), "matched"),
        probe_mem("sp_aft_matched", inputs, seed, r, "matched", "bartMachine"))
      ab <- attempt("abart", timed(fit_predict_sp_aft_abart(inputs, NULL, NULL, seed, "", cores)))
      if (!is.null(ab)) {
        fit <- ab$value
        metrics <- c(metrics, probe_mem("sp_aft_abart", inputs, seed, r, "abart", "BART"))
        draws <- t(fit$yhat.test)  # log times, rows x draws
        sig <- fit$sigma[-seq_len(BURN_IN)]
        sig <- sig[seq_len(ncol(draws))]
        pint <- t(vapply(seq_len(N_TEST), function(i) quantile(draws[i, ] + rnorm(ncol(draws), 0, sig), c(0.025, 0.975)), numeric(2)))
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(draws), draws, f[te], log_t[te], pint), seconds = ab$seconds, cpu = ab$cpu), "abart"))
      }
    }
    record(setting, n, r, metrics)
  }
}

fit_predict_sp_aft_matched <- function(X, y, X_test, seed, type, cores) fit_bm(X$X, X$y, seed, censored = X$censored, sparse = FALSE)
# abart centred at the midrange of the log times (bartMachine's centre; abart's default is their mean) and given bartMachine's
# sigma-hat (OLS residual variance, divisor n - 1)
fit_predict_sp_aft_abart <- function(X, y, X_test, seed, type, cores) {
  fit <- NULL
  capture.output(fit <- BART::abart(as.matrix(X$X), exp(X$y), as.integer(!X$censored), x.test = as.matrix(X$X_test),
    offset = midrange(X$y), sigest = sqrt(sigsq_hat(X$X, X$y)), ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, seed = seed))
  fit
}

# ---------------------------------------------------------------------------------------------------------------------
ordinal_metrics <- function(P, y_int, P_true) {
  list(log_loss = -mean(log(pmax(P[cbind(seq_along(y_int), y_int)], 1e-15))), accuracy = mean(max.col(P) == y_int),
    rmse_prob = sqrt(mean((P - P_true)^2)), brier = mean(rowSums((P - outer(y_int, seq_len(ncol(P)), "=="))^2)))
}

# Two links of the truth, cumulative probit and cumulative cloglog (both bartMachine's), P(y <= k | x) = F(c_k - f(x))
# with F the normal or the minimum Gumbel distribution function, 1 - exp(-exp(t)), so that each package is once on its own ground
ORDINAL_LINKS <- list(
  "cumulative-probit-4-levels" = list(cdf = pnorm, noise = function(m) rnorm(m)),
  "cumulative-cloglog-4-levels" = list(cdf = function(t) 1 - exp(-exp(t)), noise = function(m) log(-log(1 - runif(m)))))

run_ordinal <- function() {
  cuts <- c(-Inf, 0, 1, 2, Inf)
  for (setting in names(ORDINAL_LINKS)) for (n in sampler_n()) for (r in seq_len(reps)) {
    link <- ORDINAL_LINKS[[setting]]
    seed <- 2330000L + 10000L * (match(setting, names(ORDINAL_LINKS)) - 1L) + 100L * match(n, sampler_n()) + r
    set.seed(seed)
    X <- as.data.frame(matrix(runif((n + N_TEST) * 5), ncol = 5)); names(X) <- paste0("X", 1 : 5)
    f <- 2 * sin(pi * X$X1 * X$X2) + 2 * X$X3 - 1
    P_true <- sapply(1 : 4, function(k) link$cdf(cuts[k + 1] - f) - link$cdf(cuts[k] - f))
    y_int <- findInterval(f + link$noise(n + N_TEST), cuts[2 : 4]) + 1L
    y <- factor(y_int, levels = 1 : 4, ordered = TRUE)
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    # bartMachine with each link (2.3.0d): coverage of the class probabilities overall and per level, and the mean width of their intervals
    metrics <- list()
    for (link_name in c("probit", "cloglog")) {
      bm <- timed(fit_bm(X[tr, ], y[tr], seed, ordinal_link = link_name))
      P <- predict(bm$value, X[te, ])
      draws <- bartMachine:::additions_posterior(bm$value, bartMachine:::prepare_prediction_data(bm$value, X[te, ]), class_draws = TRUE)$class_draws
      lo <- apply(draws, c(1, 3), quantile, 0.025); hi <- apply(draws, c(1, 3), quantile, 0.975)
      covered <- lo <= P_true[te, ] & P_true[te, ] <= hi
      per_level <- setNames(as.list(colMeans(covered)), paste0("prob_ci_coverage_level_", 1 : 4))
      width_level <- setNames(as.list(colMeans(hi - lo)), paste0("prob_ci_width_level_", 1 : 4))
      bias_level <- setNames(as.list(colMeans(P - P_true[te, ])), paste0("prob_bias_level_", 1 : 4))
      metrics <- c(metrics, suffixed(c(ordinal_metrics(P, y_int[te], P_true[te, ]), prob_ci_coverage = mean(covered), per_level, width_level, bias_level,
        seconds = bm$seconds, cpu = bm$cpu), if (link_name == "probit") "bartmachine" else "bartmachine_cloglog"))
    }
    # stochtree's cumulative cloglog model is not run: its likelihood is bartMachine's ordinal_link = "cloglog", but its leaf
    # prior (each tree's exp(leaf) ~ gamma(2, 2), hard-coded) and its cutpoint prior cannot be set to bartMachine's
    record(setting, n, r, metrics)
  }
}

# ---------------------------------------------------------------------------------------------------------------------
run_heteroskedastic <- function() {
  dgps <- list(
    "heteroskedastic" = list(p = 5, f = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 5 * X[, 3], s = function(X) 0.25 + 2 * X[, 4]^2),
    "friedman-300-homoskedastic" = list(p = 300, f = function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5],
      s = function(X) rep(1, nrow(X))))
  for (setting in names(dgps)) for (n in sampler_n()) for (r in seq_len(reps)) {
    d <- dgps[[setting]]
    seed <- 2340000L + 1000L * match(setting, names(dgps)) + 100L * match(n, sampler_n()) + r
    set.seed(seed)
    X <- as.data.frame(matrix(runif((n + N_TEST) * d$p), ncol = d$p))
    f <- d$f(as.matrix(X)); s <- d$s(as.matrix(X)); y <- f + s * rnorm(n + N_TEST)
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    plain <- timed(fit_bm(X[tr, ], y[tr], seed))
    het <- timed(fit_bm(X[tr, ], y[tr], seed, heteroskedastic = TRUE))
    metrics <- c(suffixed(c(bm_regression_metrics(plain$value, X[te, ], f[te], y[te]), seconds = plain$seconds, cpu = plain$cpu), "bartmachine_plain"),
      suffixed(c(bm_regression_metrics(het$value, X[te, ], f[te], y[te]), seconds = het$seconds, cpu = het$cpu), "bartmachine"))
    sd_post <- bart_machine_get_sd_posterior(het$value, X[te, ])
    metrics$rmse_s_bartmachine <- sqrt(mean((sd_post$sd_hat - s[te])^2))
    sci <- t(apply(sd_post$sd_posterior_samples, 1, quantile, c(0.025, 0.975)))
    metrics$s_ci_coverage_bartmachine <- mean(sci[, 1] <= s[te] & s[te] <= sci[, 2])
    # coverage of the prediction intervals among the noisiest third of the test rows, where a constant sigma fails
    noisy <- s[te] >= quantile(s[te], 2 / 3)
    for (m in list(list(plain$value, "bartmachine_plain"), list(het$value, "bartmachine"))) {
      pint <- calc_prediction_intervals(m[[1]], X[te[noisy], ])
      metrics[[paste0("pi_coverage_noisiest_third_", m[[2]])]] <- mean(pint[, 1] <= y[te[noisy]] & y[te[noisy]] <= pint[, 2])
    }
    if (r <= competitor_reps && has("stochtree")) {
      inputs <- list(X = X[tr, ], y = y[tr], X_test = X[te, ])
      # bartMachine's variance forest with stochtree's model (sparse = FALSE, sigma0^2 from var(y) as stochtree's), against
      # stochtree with bartMachine's priors
      mt <- timed(fit_predict_sp_het_matched(inputs, NULL, NULL, seed, "", cores))
      metrics <- c(metrics, suffixed(c(bm_regression_metrics(mt$value, X[te, ], f[te], y[te]), seconds = mt$seconds, cpu = mt$cpu), "matched"),
        probe_mem("sp_het_matched", inputs, seed, r, "matched", "bartMachine"))
      sdm <- bart_machine_get_sd_posterior(mt$value, X[te, ])
      metrics$rmse_s_matched <- sqrt(mean((sdm$sd_hat - s[te])^2))
      pm <- calc_prediction_intervals(mt$value, X[te[noisy], ])
      metrics$pi_coverage_noisiest_third_matched <- mean(pm[, 1] <= y[te[noisy]] & y[te[noisy]] <= pm[, 2])
      st <- attempt("stochtree", timed(fit_predict_sp_het_stochtree(inputs, NULL, NULL, seed, "", cores)))
      if (!is.null(st)) {
        metrics <- c(metrics, probe_mem("sp_het_stochtree", inputs, seed, r, "stochtree", "stochtree"))
        fd <- st$value$y_hat_test
        s2 <- st$value$sigma2_x_hat_test
        pint <- mixture_pi(fd, s2)
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(fd), fd, f[te], y[te], pint), rmse_s = sqrt(mean((sqrt(rowMeans(s2)) - s[te])^2)),
          pi_coverage_noisiest_third = mean(pint[noisy, 1] <= y[te[noisy]] & y[te[noisy]] <= pint[noisy, 2]), seconds = st$seconds, cpu = st$cpu), "stochtree"))
      }
    }
    record(setting, n, r, metrics)
  }
}

fit_predict_sp_het_matched <- function(X, y, X_test, seed, type, cores) fit_bm(X$X, X$y, seed, heteroskedastic = TRUE, sparse = FALSE, s_sq_y = "var")
# stochtree's heteroskedastic BART (Murray's log-linear variance forest, the same variance-leaf prior as bartMachine's, 50 trees)
# with bartMachine's priors on its standardised scale: fixed mean-leaf variance of bartMachine's size, no minimum leaf size or
# depth limit in either forest. Left unmatched: its centre (the mean of y; bartMachine: the midrange)
fit_predict_sp_het_stochtree <- function(X, y, X_test, seed, type, cores) {
  yy <- X$y; v <- var(yy); limits <- list(min_samples_leaf = 1, max_depth = -1)
  stochtree::bart(X_train = as.matrix(X$X), y_train = yy, X_test = as.matrix(X$X_test), num_gfr = 0, num_burnin = BURN_IN, num_mcmc = ITER,
    general_params = list(random_seed = seed, sample_sigma2_global = FALSE, num_threads = 1),
    mean_forest_params = c(list(num_trees = NUM_TREES, sample_sigma2_leaf = FALSE,
      sigma2_leaf_init = (diff(range(yy)) / (2 * 2 * sqrt(NUM_TREES)))^2 / v), limits),
    variance_forest_params = c(list(num_trees = 50, leaf_prior_calibration_param = 1.5), limits))
}

# 95% intervals of equal mixtures of N(means, variances), a row each, from 4000 draws per row
mixture_pi <- function(means, variances) {
  t(vapply(seq_len(nrow(means)), function(i) { k <- sample.int(ncol(means), 4000, TRUE)
    quantile(means[i, k] + sqrt(variances[i, k]) * rnorm(4000), c(0.025, 0.975)) }, numeric(2)))
}

# ---------------------------------------------------------------------------------------------------------------------
run_bcf <- function() {
  for (setting in c("homogeneous", "heterogeneous")) for (n in sampler_n()) for (r in seq_len(reps)) {
    seed <- 2350000L + 1000L * (setting == "heterogeneous") + 100L * match(n, sampler_n()) + r
    set.seed(seed)
    # Hahn, Murray & Carvalho (2020), section 6: five covariates, a nonlinear prognostic function, targeted selection
    m <- n + N_TEST
    X <- data.frame(x1 = rnorm(m), x2 = rnorm(m), x3 = rnorm(m), x4 = rbinom(m, 1, 0.5), x5 = sample(1 : 3, m, TRUE))
    g <- c(2, -1, -4)[X$x5]
    mu <- -6 + g + 6 * abs(X$x3 - 1)
    tau <- if (setting == "homogeneous") rep(3, m) else 1 + 2 * X$x2 * X$x4
    pi <- 0.8 * pnorm(3 * mu / sd(mu) - 0.5 * X$x1) + 0.05 + runif(m) / 10
    z <- rbinom(m, 1, pi)
    y <- mu + tau * z + rnorm(m)
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    ate_true <- mean(tau[tr])
    effect_metrics <- function(cate_train_draws, cate_test_draws) {
      ate <- colMeans(cate_train_draws)
      ci <- t(apply(cate_test_draws, 1, quantile, c(0.025, 0.975)))
      list(ate_bias = mean(ate) - ate_true, ate_covered = as.numeric(quantile(ate, 0.025) <= ate_true & ate_true <= quantile(ate, 0.975)),
        ate_ci_width = diff(quantile(ate, c(0.025, 0.975))), cate_rmse = sqrt(mean((rowMeans(cate_test_draws) - tau[te])^2)),
        cate_coverage = mean(ci[, 1] <= tau[te] & tau[te] <= ci[, 2]))
    }
    b <- timed(bart_machine_bcf(X[tr, ], z[tr], y[tr], propensity = pi[tr], num_burn_in = BURN_IN, num_samples = ITER, num_chains = NUM_CHAINS,
      seed = seed, verbose = FALSE))
    metrics <- suffixed(c(effect_metrics(b$value$cate_draws, bcf_effects(b$value, X[te, ], propensity = pi[te])$cate_draws), seconds = b$seconds, cpu = b$cpu),
      "bartmachine_bcf")
    # an S-learner: one forest with the treatment as a predictor
    s <- timed(fit_bm(cbind(X[tr, ], z = z[tr], pihat = pi[tr]), y[tr], seed))
    diff_draws <- function(rows) bart_machine_get_posterior(s$value, cbind(X[rows, ], z = 1, pihat = pi[rows]))$y_hat_posterior_samples -
      bart_machine_get_posterior(s$value, cbind(X[rows, ], z = 0, pihat = pi[rows]))$y_hat_posterior_samples
    metrics <- c(metrics, suffixed(c(effect_metrics(diff_draws(tr), diff_draws(te)), seconds = s$seconds, cpu = s$cpu), "bartmachine_slearner"))
    # bcf::bcf is not run: its treatment coding (z - 1/2) tau(x) lets every row inform the effect forest, a different model
    # from bartMachine's and stochtree's z tau(x), which no argument changes
    if (r <= competitor_reps && has("stochtree")) {
      inputs <- list(X = X[tr, ], z = z[tr], y = y[tr], pi = pi[tr], X_test = X[te, ], z_test = z[te], pi_test = pi[te])
      metrics <- c(metrics, probe_mem("sp_bcf_bartmachine", inputs, seed, r, "bartmachine_bcf", "bartMachine"))
      st <- attempt("stochtree bcf", timed(fit_predict_sp_bcf_stochtree(inputs, NULL, NULL, seed, "", cores)))
      if (!is.null(st)) {
        tr_tau <- predict(st$value, X = as.matrix(X[tr, ]), Z = z[tr], propensity = pi[tr])$tau_hat
        metrics <- c(metrics, suffixed(c(effect_metrics(tr_tau, st$value$tau_hat_test), seconds = st$seconds, cpu = st$cpu), "stochtree_bcf"),
          probe_mem("sp_bcf_stochtree", inputs, seed, r, "stochtree_bcf", "stochtree"))
      }
    }
    record(setting, n, r, metrics)
  }
}

fit_predict_sp_bcf_bartmachine <- function(X, y, X_test, seed, type, cores) {
  bart_machine_bcf(X$X, X$z, X$y, propensity = X$pi, num_burn_in = BURN_IN, num_samples = ITER, num_chains = NUM_CHAINS, seed = seed, verbose = FALSE)
}
# stochtree::bcf with bartMachine's BCF model (calibration checked: posterior of the ATE and CATEs within simulation noise of
# bartMachine's): the effect z b(x) without adaptive coding or intercept, the propensity in both forests, 200 / 50 trees with
# alpha / beta 0.95 / 2 and 0.25 / 3, fixed leaf variances of bartMachine's size, no minimum leaf size or depth limit, and the
# sigma^2 prior from bartMachine's sigma-hat (OLS on X, propensity and treatment, divisor n - 1). Left unmatched: the prior
# centre of mu, the mean of y (bartMachine: the midrange), as standardize = FALSE diverges in stochtree 0.4.5
fit_predict_sp_bcf_stochtree <- function(X, y, X_test, seed, type, cores) {
  yy <- X$y; n <- length(yy); R <- diff(range(yy)); v <- var(yy)
  s2 <- sum(stats::lm.fit(cbind(1, as.matrix(X$X), X$pi, X$z), yy)$residuals^2) / (n - 1)
  lam <- stats::qchisq(0.1, 3) / 3 * s2
  limits <- list(min_samples_leaf = 1, max_depth = -1, sample_sigma2_leaf = FALSE)
  stochtree::bcf(X_train = as.matrix(X$X), Z_train = X$z, y_train = yy, propensity_train = X$pi, X_test = as.matrix(X$X_test), Z_test = X$z_test,
    propensity_test = X$pi_test, num_gfr = 0, num_burnin = BURN_IN, num_mcmc = ITER,
    general_params = list(random_seed = seed, num_threads = 1, adaptive_coding = FALSE, propensity_covariate = "both",
      sigma2_global_shape = 1.5, sigma2_global_scale = 1.5 * lam / v, sample_sigma2_global = TRUE),
    prognostic_forest_params = c(list(num_trees = 200, alpha = 0.95, beta = 2, sigma2_leaf_init = (R / (4 * sqrt(200)))^2 / v), limits),
    treatment_effect_forest_params = c(list(num_trees = 50, alpha = 0.25, beta = 3, sigma2_leaf_init = (R / (4 * sqrt(50)))^2 / v,
      sample_intercept = FALSE), limits))
}

# ---------------------------------------------------------------------------------------------------------------------
run_forestfires_hetero <- function() {
  d <- read.csv(file.path(datasets_dir, "r_forestfires.csv"))
  y <- d[[ncol(d)]]; X <- d[, -ncol(d), drop = FALSE]
  set.seed(2360000L)
  fold <- sample(rep_len(1 : 10, nrow(X)))
  for (k in seq_len(min(10L, FOLDS))) {
    tr <- fold != k; te <- fold == k
    metrics <- list()
    for (het in c(FALSE, TRUE)) {
      fit <- timed(fit_bm(X[tr, ], y[tr], 2360000L + k, heteroskedastic = het))
      pint <- calc_prediction_intervals(fit$value, X[te, ])
      who <- if (het) "bartmachine" else "bartmachine_plain"
      metrics[[paste0("rmse_", who)]] <- sqrt(mean((predict(fit$value, X[te, ]) - y[te])^2))
      metrics[[paste0("pi_coverage_", who)]] <- mean(pint[, 1] <= y[te] & y[te] <= pint[, 2])
      metrics[[paste0("pi_width_", who)]] <- mean(pint[, 2] - pint[, 1])
      metrics[[paste0("seconds_", who)]] <- fit$seconds
    }
    if (k <= competitor_reps && has("stochtree")) {
      Xm <- as.matrix(bartMachine::dummify_data(X))
      st <- attempt("stochtree", timed(stochtree::bart(X_train = Xm[tr, ], y_train = y[tr], X_test = Xm[te, ], num_gfr = 0, num_burnin = BURN_IN,
        num_mcmc = ITER, general_params = list(random_seed = 2360000L + k, sample_sigma2_global = FALSE, num_threads = 1), mean_forest_params = list(num_trees = NUM_TREES),
        variance_forest_params = list(num_trees = 50))))
      if (!is.null(st)) {
        pint <- mixture_pi(st$value$y_hat_test, st$value$sigma2_x_hat_test)
        metrics <- c(metrics, list(rmse_stochtree = sqrt(mean((rowMeans(st$value$y_hat_test) - y[te])^2)),
          pi_coverage_stochtree = mean(pint[, 1] <= y[te] & y[te] <= pint[, 2]), pi_width_stochtree = mean(pint[, 2] - pint[, 1]), seconds_stochtree = st$seconds))
      }
    }
    record("r_forestfires", sum(tr), k, metrics)
  }
}

run_sampler_component <- function(component) {
  switch(component,
    "sim-linear-part" = run_linear_part(),
    "sim-grouped" = run_grouped(),
    "sim-aft" = run_aft(),
    "sim-ordinal" = run_ordinal(),
    "sim-heteroskedastic-forest" = run_heteroskedastic(),
    "sim-bcf" = run_bcf(),
    "bench-forestfires-hetero" = run_forestfires_hetero())
}
