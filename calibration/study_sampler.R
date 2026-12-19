# The calibration components of the additions to the sampler and the second forests of 2.3.0 (bartMachine/src/bart_augment.h), sourced by
# run_study.R, whose globals (record, reps, cores, NUM_TREES, BURN_IN, ITER, NUM_CHAINS, CALIBRATION_DIR, datasets_dir, competitor_reps,
# competitors) they use. Each compares bartMachine with the R packages that fit the same model, where one is installed, against the truth of a
# simulation; metrics carry the fit's name as a suffix (_bartmachine, _bartmachine_plain, _stan4bart, ...).
#   sim-linear-part             y = linear + nonlinear part; also the DGP of sim-linear: does a linear part fix its prediction intervals?
#   sim-grouped                 grouped data with random intercepts: bartMachine, stan4bart, dbarts::rbart_vi
#   sim-aft                     right-censored log times (AFT): bartMachine, BART::abart, and bartMachine ignoring the censoring
#   sim-ordinal                 a cumulative probit with 4 levels: bartMachine, stochtree (cumulative cloglog)
#   sim-heteroskedastic-forest  y = f(x) + s(x) e, and Friedman with 300 predictors: bartMachine with and without the variance forest, stochtree
#   sim-bcf                     the DGP of Hahn et al. (2020): bartMachine's BCF, stochtree::bcf, bcf::bcf, and bartMachine with the treatment as a predictor
#   bench-forestfires-hetero    datasets/r_forestfires.csv, 10 folds: the prediction intervals with and without the variance forest, stochtree
SAMPLER_COMPONENTS <- c("sim-linear-part", "sim-grouped", "sim-aft", "sim-ordinal", "sim-heteroskedastic-forest", "sim-bcf", "bench-forestfires-hetero")

sampler_n <- function() as.integer(strsplit(Sys.getenv("BART_STUDY_SAMPLER_N", "500,2000"), ",")[[1]])
N_TEST <- 1000L

has <- function(pkg) requireNamespace(pkg, quietly = TRUE)
# stan4bart finds bart() in its formulas only when it is attached
if (has("stan4bart")) suppressPackageStartupMessages(library(stan4bart))
timed <- function(expr) { t0 <- proc.time()[["elapsed"]]; value <- expr; list(value = value, seconds = proc.time()[["elapsed"]] - t0) }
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
    metrics <- c(suffixed(c(bm_regression_metrics(plain$value, X[te, ], f[te], y[te]), seconds = plain$seconds), "bartmachine_plain"),
      suffixed(c(bm_regression_metrics(lin$value, X[te, ], f[te], y[te]), seconds = lin$seconds), "bartmachine"))
    beta <- get_linear_part(lin$value)$beta
    ci <- apply(beta, 2, quantile, c(0.025, 0.975))
    metrics$beta_coverage_bartmachine <- mean(ci[1, ] <= d$beta & d$beta <= ci[2, ])
    metrics$beta_bias_bartmachine <- mean(colMeans(beta) - d$beta)
    if (r <= competitor_reps && has("stan4bart")) {
      s4 <- attempt("stan4bart", timed({
        data <- cbind(X, y = y)
        form <- as.formula(paste("y ~", paste(d$linear, collapse = " + "), "+ bart(", paste(setdiff(names(X), d$linear), collapse = " + "), ")"))
        # stan4bart reads the formula from its call (to strip bart() for its initial fit), so it must be written into the call, not passed
        # as a variable: with a variable the initial fit evaluated bart() itself ("argument y.train is missing")
        train <- data[tr, ]; test <- data[te, ]
        suppressWarnings(eval(bquote(stan4bart::stan4bart(.(form), data = train, test = test, chains = NUM_CHAINS, iter = BURN_IN + ITER / NUM_CHAINS,
          warmup = BURN_IN, cores = 1, verbose = -1, seed = seed, bart_args = list(n.trees = NUM_TREES)))))
      }))
      if (!is.null(s4)) {
        ev <- stan4bart:::extract.stan4bartFit(s4$value, type = "ev", sample = "test")
        ppd <- stan4bart:::extract.stan4bartFit(s4$value, type = "ppd", sample = "test")
        pint <- t(apply(ppd, 1, quantile, c(0.025, 0.975)))
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(ev), ev, f[te], y[te], pint), seconds = s4$seconds), "stan4bart"))
      }
    }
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
    metrics <- c(suffixed(c(bm_regression_metrics(plain$value, X[te, ], f[te], y[te]), seconds = plain$seconds), "bartmachine_plain"),
      suffixed(c(bm_regression_metrics(ri$value, X[te, ], f[te], y[te]), seconds = ri$seconds), "bartmachine"))
    lp <- get_linear_part(ri$value)
    metrics$tau_sq_mean_bartmachine <- mean(lp$tau_sq)
    metrics$tau_sq_covered_bartmachine <- as.numeric(quantile(lp$tau_sq, 0.025) <= 1 & 1 <= quantile(lp$tau_sq, 0.975))
    b_hat <- colMeans(lp$random_intercepts)
    metrics$b_cor_bartmachine <- cor(b_hat, b)
    if (r <= competitor_reps && has("stan4bart")) {
      s4 <- attempt("stan4bart", timed(suppressWarnings(stan4bart::stan4bart(y ~ (1 | g) + bart(X1 + X2 + X3 + X4 + X5), data = cbind(X, y = y)[tr, ],
        test = cbind(X, y = y)[te, ], chains = NUM_CHAINS, iter = BURN_IN + ITER / NUM_CHAINS, warmup = BURN_IN, cores = 1, verbose = -1, seed = seed,
        bart_args = list(n.trees = NUM_TREES)))))
      if (!is.null(s4)) {
        ev <- stan4bart:::extract.stan4bartFit(s4$value, type = "ev", sample = "test")
        ppd <- stan4bart:::extract.stan4bartFit(s4$value, type = "ppd", sample = "test")
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(ev), ev, f[te], y[te], t(apply(ppd, 1, quantile, c(0.025, 0.975)))),
          seconds = s4$seconds), "stan4bart"))
      }
    }
    if (r <= competitor_reps && has("dbarts")) {
      rb <- attempt("rbart_vi", timed(dbarts::rbart_vi(y ~ X1 + X2 + X3 + X4 + X5, data = cbind(X, y = y)[tr, ], test = X[te, ], group.by = X$g[tr],
        group.by.test = X$g[te], n.trees = NUM_TREES, n.burn = BURN_IN, n.samples = ITER / NUM_CHAINS, n.chains = NUM_CHAINS, n.threads = 1,
        seed = seed, verbose = FALSE)))
      if (!is.null(rb)) {
        draws <- t(matrix(rb$value$yhat.test, ncol = N_TEST))  # rows x draws
        sig <- as.vector(rb$value$sigma)
        pint <- t(vapply(seq_len(N_TEST), function(i) quantile(draws[i, ] + rnorm(length(sig), 0, sig), c(0.025, 0.975)), numeric(2)))
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(draws), draws, f[te], y[te], pint), seconds = rb$seconds), "rbart_vi"))
      }
    }
    record("random-intercepts-20-groups", n, r, metrics)
  }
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
      suffixed(c(bm_regression_metrics(aft$value, X[te, ], f[te], log_t[te]), seconds = aft$seconds), "bartmachine"),
      suffixed(c(bm_regression_metrics(naive$value, X[te, ], f[te], log_t[te]), seconds = naive$seconds), "bartmachine_ignoring_censoring"))
    if (r <= competitor_reps && has("BART")) {
      ab <- attempt("abart", timed(capture.output(fit <- BART::abart(as.matrix(X[tr, ]), exp(y[tr]), as.integer(!censored[tr]), x.test = as.matrix(X[te, ]),
        ntree = NUM_TREES, nskip = BURN_IN, ndpost = ITER, seed = seed))) )
      if (!is.null(ab)) {
        draws <- t(fit$yhat.test)  # log times, rows x draws
        sig <- fit$sigma[-seq_len(BURN_IN)]
        sig <- sig[seq_len(ncol(draws))]
        pint <- t(vapply(seq_len(N_TEST), function(i) quantile(draws[i, ] + rnorm(ncol(draws), 0, sig), c(0.025, 0.975)), numeric(2)))
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(draws), draws, f[te], log_t[te], pint), seconds = ab$seconds), "abart"))
      }
    }
    record(setting, n, r, metrics)
  }
}

# ---------------------------------------------------------------------------------------------------------------------
ordinal_metrics <- function(P, y_int, P_true) {
  list(log_loss = -mean(log(pmax(P[cbind(seq_along(y_int), y_int)], 1e-15))), accuracy = mean(max.col(P) == y_int),
    rmse_prob = sqrt(mean((P - P_true)^2)), brier = mean(rowSums((P - outer(y_int, seq_len(ncol(P)), "=="))^2)))
}

# Two links of the truth: cumulative probit (bartMachine's model) and cumulative cloglog (stochtree's model), P(y <= k | x) = F(c_k - f(x))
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
        seconds = bm$seconds), if (link_name == "probit") "bartmachine" else "bartmachine_cloglog"))
    }
    if (r <= competitor_reps && has("stochtree")) {
      st <- attempt("stochtree", timed(stochtree::bart(X_train = as.matrix(X[tr, ]), y_train = y_int[tr] - 1, X_test = as.matrix(X[te, ]), num_gfr = 0,
        num_burnin = BURN_IN, num_mcmc = ITER, general_params = list(outcome_model = stochtree::OutcomeModel(outcome = "ordinal", link = "cloglog"),
        random_seed = seed, num_threads = 1), mean_forest_params = list(num_trees = NUM_TREES))))
      if (!is.null(st)) {
        Pst <- attempt("stochtree probabilities", stochtree_ordinal_probabilities(st$value, as.matrix(X[te, ])))
        if (!is.null(Pst)) metrics <- c(metrics, suffixed(c(ordinal_metrics(Pst, y_int[te], P_true[te, ]), seconds = st$seconds), "stochtree_cloglog"))
      }
    }
    record(setting, n, r, metrics)
  }
}

# the posterior mean class probabilities of stochtree's cumulative cloglog model: P(y <= k | x) = 1 - exp(-exp(gamma_k + f(x)))
stochtree_ordinal_probabilities <- function(model, X) {
  pred <- predict(model, X = X, type = "posterior", terms = "y_hat", scale = "probability")
  if (is.array(pred) && length(dim(pred)) == 3) return(apply(pred, c(1, 2), mean))
  stop("unknown shape of stochtree's ordinal predictions")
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
    metrics <- c(suffixed(c(bm_regression_metrics(plain$value, X[te, ], f[te], y[te]), seconds = plain$seconds), "bartmachine_plain"),
      suffixed(c(bm_regression_metrics(het$value, X[te, ], f[te], y[te]), seconds = het$seconds), "bartmachine"))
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
      st <- attempt("stochtree", timed(stochtree::bart(X_train = as.matrix(X[tr, ]), y_train = y[tr], X_test = as.matrix(X[te, ]), num_gfr = 0,
        num_burnin = BURN_IN, num_mcmc = ITER, general_params = list(random_seed = seed, sample_sigma2_global = FALSE, num_threads = 1),
        mean_forest_params = list(num_trees = NUM_TREES), variance_forest_params = list(num_trees = 50))))
      if (!is.null(st)) {
        fd <- st$value$y_hat_test
        s2 <- st$value$sigma2_x_hat_test
        pint <- mixture_pi(fd, s2)
        metrics <- c(metrics, suffixed(c(regression_truth_metrics(rowMeans(fd), fd, f[te], y[te], pint), rmse_s = sqrt(mean((sqrt(rowMeans(s2)) - s[te])^2)),
          pi_coverage_noisiest_third = mean(pint[noisy, 1] <= y[te[noisy]] & y[te[noisy]] <= pint[noisy, 2]), seconds = st$seconds), "stochtree"))
      }
    }
    record(setting, n, r, metrics)
  }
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
    metrics <- suffixed(c(effect_metrics(b$value$cate_draws, bcf_effects(b$value, X[te, ], propensity = pi[te])$cate_draws), seconds = b$seconds),
      "bartmachine_bcf")
    # an S-learner: one forest with the treatment as a predictor
    s <- timed(fit_bm(cbind(X[tr, ], z = z[tr], pihat = pi[tr]), y[tr], seed))
    diff_draws <- function(rows) bart_machine_get_posterior(s$value, cbind(X[rows, ], z = 1, pihat = pi[rows]))$y_hat_posterior_samples -
      bart_machine_get_posterior(s$value, cbind(X[rows, ], z = 0, pihat = pi[rows]))$y_hat_posterior_samples
    metrics <- c(metrics, suffixed(c(effect_metrics(diff_draws(tr), diff_draws(te)), seconds = s$seconds), "bartmachine_slearner"))
    if (r <= competitor_reps && has("stochtree")) {
      st <- attempt("stochtree bcf", timed(stochtree::bcf(X_train = as.matrix(X[tr, ]), Z_train = z[tr], y_train = y[tr], propensity_train = pi[tr],
        X_test = as.matrix(X[te, ]), Z_test = z[te], propensity_test = pi[te], num_gfr = 0, num_burnin = BURN_IN, num_mcmc = ITER,
        general_params = list(random_seed = seed, num_threads = 1), prognostic_forest_params = list(num_trees = NUM_TREES))))
      if (!is.null(st)) {
        tr_tau <- predict(st$value, X = as.matrix(X[tr, ]), Z = z[tr], propensity = pi[tr])$tau_hat
        metrics <- c(metrics, suffixed(c(effect_metrics(tr_tau, st$value$tau_hat_test), seconds = st$seconds), "stochtree_bcf"))
      }
    }
    if (r <= competitor_reps && has("bcf")) {
      bc <- attempt("bcf", timed(bcf::bcf(y[tr], z[tr], as.matrix(X[tr, ]), as.matrix(X[tr, ]), pi[tr], nburn = BURN_IN, nsim = ITER / NUM_CHAINS,
        n_chains = NUM_CHAINS, n_threads = 1, ntree_control = NUM_TREES, random_seed = seed, no_output = TRUE, save_tree_directory = tempdir(), verbose = FALSE)))
      if (!is.null(bc)) {
        tau_draws <- t(bc$value$tau)
        metrics <- c(metrics, list(ate_bias_bcf = mean(colMeans(tau_draws)) - ate_true, seconds_bcf = bc$seconds,
          ate_covered_bcf = as.numeric(quantile(colMeans(tau_draws), 0.025) <= ate_true & ate_true <= quantile(colMeans(tau_draws), 0.975))))
      }
    }
    record(setting, n, r, metrics)
  }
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
