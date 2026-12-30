# The convergence line and the held-out errors of summary() and print(): rhat is the largest split R-hat of f(x) at the training rows that
# bart_machine_convergence_diagnostics() checks by default, and the errors are those of the prediction functions at the data given

sho_split <- function(n = 90, classification = FALSE) {
  d <- cov_data(n = n, classification = classification)
  test <- seq_len(n) %% 3 == 0
  list(X = d$X[!test, ], y = d$y[!test], new_data = d$X[test, ], new_y = d$y[test])
}
sho_max_rhat_f <- function(m) {
  d <- bart_machine_convergence_diagnostics(m, verbose = FALSE)$diagnostics
  max(d$rhat[!is.na(d$row)])
}

test_that("rhat of summary(), print() and glance() is the largest of f(x) at the rows of the diagnostics", {
  skip_on_cran()
  s <- sho_split()
  k <- sho_split(classification = TRUE)
  g <- factor(rep(c("a", "b", "c"), length.out = 60))
  models <- with_num_cores(2, list(
    regression = cov_fit(s$X, s$y, num_chains = 2, num_samples = 60, seed = 1),
    uneven = cov_fit(s$X, s$y, num_chains = 3, num_samples = 61, seed = 1),
    thinned = cov_fit(s$X, s$y, num_chains = 2, num_samples = 60, thin = 2, seed = 1),
    log = cov_fit(s$X, exp(s$y), num_chains = 2, num_samples = 60, seed = 1, response_transform = "log"),
    heteroskedastic = cov_fit(s$X, s$y, num_chains = 2, num_samples = 60, seed = 1, heteroskedastic = TRUE),
    classification = cov_fit(k$X, k$y, num_chains = 2, num_samples = 60, seed = 1),
    #f(x) with the linear part and the random intercepts
    linear = cov_fit(s$X, s$y, num_chains = 2, num_samples = 60, seed = 1, linear_covariates = "X1"),
    grouped = cov_fit(cbind(s$X, g), s$y, num_chains = 2, num_samples = 60, seed = 1, random_intercepts = "g"),
    mixed_classification = cov_fit(cbind(k$X, g), k$y, num_chains = 2, num_samples = 60, seed = 1, linear_covariates = "X1", random_intercepts = "g"),
    mixed_log = cov_fit(cbind(s$X, g), exp(s$y), num_chains = 2, num_samples = 60, seed = 1, linear_covariates = "X1", random_intercepts = "g",
      response_transform = "log")
  ))
  for (name in names(models)) {
    m <- models[[name]]
    v <- summary(m, verbose = FALSE)
    expect_identical(v$rhat, sho_max_rhat_f(m), info = name)
    expect_identical(v$rhat_of, "f(x)", info = name)
    out <- capture.output(print(m))
    expect_equal(sum(grepl(paste0("split R-hat for f(x), largest of 50 training rows: ", formatC(v$rhat, format = "f", digits = 3)), out, fixed = TRUE)),
      1, info = name)
    expect_false(any(grepl("burn-in (num_burn_in)|longer burn-in", out)), info = name)
  }
  skip_if_not_installed("generics")
  expect_identical(generics::glance(models$regression)$rhat, sho_max_rhat_f(models$regression))
})

test_that("summary() changes neither R's random numbers nor the data kept for the next prediction", {
  skip_on_cran()
  s <- sho_split()
  m <- cov_fit(s$X, s$y, num_samples = 40, seed = 1)
  invisible(predict(m, s$new_data))
  cached <- bartMachine:::.bartMachine_pred_cache$raw_data
  set.seed(3)
  before <- .Random.seed
  invisible(summary(m, verbose = FALSE))
  invisible(summary(m, verbose = FALSE, new_data = s$new_data, new_y = s$new_y))
  expect_identical(.Random.seed, before)
  expect_identical(bartMachine:::.bartMachine_pred_cache$raw_data, cached)
})

test_that("where f(x) cannot be had at the training rows, rhat is NA and the line says why", {
  skip_on_cran()
  s <- sho_split()
  file <- tempfile(fileext = ".bart")
  on.exit(unlink(file))
  bart_machine_save(cov_fit(s$X, s$y, num_chains = 2, num_samples = 40, seed = 1), file)
  mixed_file <- tempfile(fileext = ".bart")
  on.exit(unlink(mixed_file), add = TRUE)
  bart_machine_save(cov_fit(s$X, s$y, num_chains = 2, num_samples = 40, seed = 1, linear_covariates = "X1"), mixed_file)
  models <- list(
    "no training data" = bart_machine_load(file),
    "no training data" = bart_machine_load(mixed_file),
    "too few draws per chain" = cov_fit(s$X, s$y, num_chains = 2, num_samples = 6, seed = 1)
  )
  for (i in seq_along(models)) {
    v <- summary(models[[i]], verbose = FALSE)
    expect_true(is.na(v$rhat))
    expect_identical(v$rhat_of, "f(x)")
    line <- grep("split R-hat", capture.output(print(models[[i]])), value = TRUE)
    expect_match(line, "split R-hat for f(x): NA (", fixed = TRUE)
    expect_match(line, names(models)[i], fixed = TRUE)
  }
})

test_that("the held-out errors are those of the prediction functions", {
  skip_on_cran()
  s <- sho_split()
  for (transform in c("none", "log")) {
    y <- if (transform == "log") exp(s$y) else s$y
    new_y <- if (transform == "log") exp(s$new_y) else s$new_y
    for (heteroskedastic in c(FALSE, TRUE)) {
      m <- cov_fit(s$X, y, num_samples = 40, seed = 1, response_transform = transform, heteroskedastic = heteroskedastic)
      v <- summary(m, verbose = FALSE, new_data = s$new_data, new_y = new_y)
      expect_equal(v$held_out_n, 30)
      #on the scale of y, also for a model of log(y)
      expect_equal(v$held_out_rmse, sqrt(mean((predict(m, s$new_data) - new_y)^2)))
      ends <- calc_prediction_intervals(m, s$new_data)
      expect_equal(v$held_out_coverage, mean(new_y >= ends[, 1] & new_y <= ends[, 2]))
      expect_identical(v[setdiff(names(v), grep("^held_out", names(v), value = TRUE))], summary(m, verbose = FALSE))
    }
  }
  out <- capture.output(print(m, new_data = s$new_data, new_y = new_y))
  expect_true(any(grepl("held-out statistics (n = 30, on the scale of y):", out, fixed = TRUE)))
  expect_true(any(grepl(paste("rmse =", round(v$held_out_rmse, 4)), out, fixed = TRUE)))
  expect_true(any(grepl(paste("coverage of 95% prediction intervals =", round(v$held_out_coverage, 4)), out, fixed = TRUE)))
  expect_false(any(grepl("held-out error:", out, fixed = TRUE)))
})

test_that("held-out errors of classification, multiclass and ordinal models", {
  skip_on_cran()
  k <- sho_split(classification = TRUE)
  m <- cov_fit(k$X, k$y, num_samples = 40, seed = 1, prob_rule_class = 0.7)
  p <- predict(m, k$new_data, verbose = FALSE)
  v <- summary(m, verbose = FALSE, new_data = k$new_data, new_y = k$new_y)
  first <- k$new_y == m$y_levels[1]
  expect_equal(v$held_out_brier_score, mean((p - first)^2))
  expect_equal(v$held_out_misclassification_error, mean((p > 0.7) != first))
  out <- capture.output(summary(m, new_data = k$new_data, new_y = k$new_y))
  expect_true(any(grepl(paste("Brier score =", round(v$held_out_brier_score, 4)), out, fixed = TRUE)))
  #only some of the levels in the test data
  one <- k$new_y == "yes"
  expect_equal(summary(m, verbose = FALSE, new_data = k$new_data[one, ], new_y = droplevels(k$new_y[one]))$held_out_n, sum(one))

  s <- sho_split()
  levels_of <- function(y, ordered) cut(y, c(-Inf, 1.8, 3, Inf), labels = c("low", "mid", "high"), ordered_result = ordered)
  for (ordered in c(FALSE, TRUE)) {
    m <- cov_fit(s$X, levels_of(s$y, ordered), num_samples = 40, seed = 1)
    new_y <- levels_of(s$new_y, ordered)
    v <- summary(m, verbose = FALSE, new_data = s$new_data, new_y = new_y)
    p <- predict(m, s$new_data, type = "prob")
    truth <- outer(as.character(new_y), colnames(p), "==")
    expect_equal(v$held_out_brier_score, mean(rowSums((p - truth)^2)))
    expect_equal(v$held_out_misclassification_error, mean(colnames(p)[max.col(p, "first")] != as.character(new_y)))
    expect_true(any(grepl("held-out statistics (n = 30):", capture.output(print(m, new_data = s$new_data, new_y = new_y)), fixed = TRUE)))
    expect_true(any(grepl("held-out error:", capture.output(print(m)), fixed = TRUE)))
  }
})

test_that("without test data one line says how to get the held-out error", {
  skip_on_cran()
  s <- sho_split()
  m <- cov_fit(s$X, s$y)
  hint <- function(m) grep("held-out error:", capture.output(print(m)), value = TRUE, fixed = TRUE)
  expect_match(hint(m), "summary(model, new_data = , new_y = ), or k_fold_cv()", fixed = TRUE)
  expect_false(any(grepl("held_out", names(summary(m, verbose = FALSE)))))
  #what k_fold_cv() does not support
  expect_no_match(hint(cov_fit(s$X, s$y, linear_covariates = names(s$X)[1])), "k_fold_cv")
  expect_match(hint(cov_fit(s$X, s$y, heteroskedastic = TRUE)), "k_fold_cv")
})

test_that("bad or unusable test data are errors", {
  skip_on_cran()
  s <- sho_split()
  m <- cov_fit(s$X, s$y)
  expect_error(summary(m, new_data = s$new_data), "both new_data and new_y")
  expect_error(summary(m, new_y = s$new_y), "both new_data and new_y")
  expect_error(summary(m, new_data = s$new_data, new_y = s$new_y[-1]), "one value for every row")
  expect_error(summary(m, new_data = s$new_data, new_y = replace(s$new_y, 2, NA)), "missing values")
  expect_error(summary(m, new_data = s$new_data, new_y = factor(s$new_y > 2)), "numeric")
  gap <- s$new_data
  gap[2, 1] <- NA
  expect_error(summary(m, new_data = gap, new_y = s$new_y), "missing values")
  censored <- cov_fit(s$X, s$y, censored = seq_along(s$y) %% 4 == 0)
  expect_error(summary(censored, new_data = s$new_data, new_y = s$new_y), "censored")
  expect_false(any(grepl("held-out", capture.output(print(censored)), fixed = TRUE)))
  k <- sho_split(classification = TRUE)
  m <- cov_fit(k$X, k$y)
  expect_error(summary(m, new_data = k$new_data, new_y = as.character(k$new_y)), "factor")
  expect_error(summary(m, new_data = k$new_data, new_y = factor(rep("other", 30))), "not trained on")
  expect_no_error(summary(m, verbose = FALSE, new_data = k$new_data, new_y = k$new_y))
})

test_that("the R-hat line points to the held-out error only if summary() can give it", {
  stats <- list(name = "f(x)", rhat = 1.2, num_rows = 50, num_chains = 2)
  line <- "split R-hat for f(x), largest of 50 training rows: 1.200 (2 chains)  > 1.01, common for BART: see bart_machine_convergence_diagnostics()"
  expect_identical(bartMachine:::convergence_summary_line(stats), paste0(line, " and the held-out error"))
  expect_identical(bartMachine:::convergence_summary_line(stats, held_out = FALSE), line)
  skip_on_cran()
  s <- sho_split()
  args <- list(s$X, s$y, num_chains = 4, num_burn_in = 10, num_samples = 80, dispersed_starts = TRUE)
  r_hat_line <- function(m) grep("^split R-hat", capture.output(print(m)), value = TRUE)
  expect_match(r_hat_line(do.call(cov_fit, args)), "> 1.01, common for BART: see .* and the held-out error")
  censored <- do.call(cov_fit, c(args, list(censored = seq_along(s$y) %% 4 == 0)))
  expect_match(r_hat_line(censored), "> 1.01, common for BART: see bart_machine_convergence_diagnostics\\(\\) ?$")
})

test_that("the diagnostics no longer advise to lengthen the burn-in", {
  skip_on_cran()
  m <- with_num_cores(2, cov_reg_model(num_chains = 4, num_samples = 80, dispersed_starts = TRUE, seed = 1))
  out <- capture.output(d <- bart_machine_convergence_diagnostics(m))
  expect_false(d$converged)
  expect_true(any(grepl("WARNING: R-hat > 1.01: the chains do not agree.", out, fixed = TRUE)))
  expect_true(any(grepl("held-out error", out, fixed = TRUE)))
  expect_false(any(grepl("consider a longer burn-in", out)))
})

test_that("the diagnostics of a censored model do not point to the held-out error, which neither summary() nor k_fold_cv() gives", {
  skip_on_cran()
  s <- sho_split()
  censored <- seq_along(s$y) %% 4 == 0
  expect_error(k_fold_cv(s$X, s$y, censored = censored), "Cross-validation does not support models with .* censoring")
  m <- cov_fit(s$X, s$y, num_chains = 4, num_samples = 80, dispersed_starts = TRUE, censored = censored)
  out <- capture.output(d <- bart_machine_convergence_diagnostics(m))
  expect_true(d$censored)
  expect_false(d$converged)
  expect_true("WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse." %in% out)
  expect_false(any(grepl("held-out", out)))
  expect_false(bart_machine_convergence_diagnostics(cov_fit(s$X, s$y), verbose = FALSE)$censored)
})

test_that("the diagnostics name k_fold_cv() only for models that it supports", {
  skip_on_cran()
  s <- sho_split()
  group <- cbind(s$X, g = factor(rep(1:4, length.out = nrow(s$X))))
  said <- function(...) {
    m <- cov_fit(..., num_chains = 4, num_samples = 80, dispersed_starts = TRUE)
    out <- capture.output(d <- bart_machine_convergence_diagnostics(m, rhat_threshold = 1))
    expect_false(d$converged)
    list(advice = out[length(out)], k_fold_cv = d$k_fold_cv)
  }
  test_data_only <- list(advice = "  compare settings by their held-out error (test data), not by R-hat.", k_fold_cv = FALSE)
  expect_identical(said(s$X, s$y, linear_covariates = names(s$X)[1]), test_data_only)
  expect_identical(said(group, s$y, random_intercepts = "g"), test_data_only)
  expect_error(k_fold_cv(group, s$y, random_intercepts = "g"), "Cross-validation does not support")
  level <- cut(s$y, 3, labels = c("low", "mid", "high"), ordered_result = TRUE)
  both <- list(advice = "  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.", k_fold_cv = TRUE)
  for (y in list(s$y, level)) {
    expect_identical(said(s$X, y), both)
  }
  expect_identical(said(s$X, s$y, heteroskedastic = TRUE), both)
  #k_fold_cv() takes ordinal models with these additions
  expect_identical(said(group, level, linear_covariates = names(s$X)[1], random_intercepts = "g"), both)
})

test_that("summary() has the sampling error of the mean prediction, from the variance between the chains", {
  set.seed(4)
  n <- 80
  X <- data.frame(matrix(runif(n * 3), ncol = 3))
  y <- 4 * X[, 1] + rnorm(n, sd = 0.3)
  build <- function(y, ...) bartMachine(X, y, num_trees = 15, num_burn_in = 30, seed = 2, verbose = FALSE, ...)
  # directly: the chains and draws of each that R-hat compares; y is the response that the draws belong to
  direct <- function(m, y, draws_per_chain, chains, share = draws_per_chain) {
    rows <- unique(round(seq(1, n, length.out = 50)))
    draws <- bart_machine_get_posterior(m, X[rows, , drop = FALSE], verbose = FALSE)$y_hat_posterior_samples
    means <- sapply(seq_len(chains), function(k) rowMeans(draws[, (k - 1) * share + seq_len(draws_per_chain)]))
    mean(apply(means, 1, var)) / chains / var(y)
  }
  label <- factor(ifelse(y > 2, "a", "b"))
  cases <- list(
    list(build(y, num_samples = 90, num_chains = 3), direct = function(m) direct(m, y, 30, 3)),
    list(build(y, num_samples = 50, num_chains = 3), direct = function(m) direct(m, y, 16, 3, share = 17)), # 17, 17 and 16
    list(build(y, num_samples = 17, num_chains = 4), direct = function(m) direct(m, y, 5, 3)),              # 5, 5, 5 and 2: without the last
    list(build(label, num_samples = 60, num_chains = 2), direct = function(m) direct(m, as.numeric(label == "a"), 30, 2)),
    list(build(y, num_samples = 60, num_chains = 2, heteroskedastic = TRUE), direct = function(m) direct(m, y, 30, 2)),
    list(build(y, num_samples = 60, num_chains = 2, quantile = 0.7), direct = function(m) direct(m, y, 30, 2)),
    list(build(y, num_samples = 60, num_chains = 2, soft_splits = TRUE), direct = function(m) direct(m, y, 30, 2)))
  for (case in cases) {
    m <- case[[1]]
    e <- summary(m, verbose = FALSE)$sampling_error
    expect_equal(e, case$direct(m), tolerance = 1e-8)
    expect_output(summary(m), "sampling error of the mean prediction: [0-9.]+ of the variance of y \\([23] chains\\)")
  }
  # of log(y), where the model is
  positive <- exp(y)
  logged <- summary(build(positive, num_samples = 60, num_chains = 2, response_transform = "log"), verbose = FALSE)$sampling_error
  expect_equal(logged, summary(build(log(positive), num_samples = 60, num_chains = 2), verbose = FALSE)$sampling_error, tolerance = 1e-6)

  # where there is none
  one <- build(y, num_samples = 30, num_chains = 1)
  expect_true(is.na(summary(one, verbose = FALSE)$sampling_error))
  expect_output(summary(one), "sampling error of the mean prediction: NA (one chain cannot show it: see num_chains)", fixed = TRUE)
  censored <- build(pmin(y, 3), num_samples = 60, num_chains = 2, censored = y > 3)
  expect_output(summary(censored), "sampling error of the mean prediction: NA (the variance of a censored response", fixed = TRUE)
  ordinal <- build(cut(y, c(-Inf, 1.5, 3, Inf), labels = c("l", "m", "h"), ordered_result = TRUE), num_samples = 60, num_chains = 2)
  expect_null(summary(ordinal, verbose = FALSE)$sampling_error)
  expect_false(any(grepl("sampling error", capture.output(summary(ordinal)))))
  expect_output(summary(build(y, num_samples = 4, num_chains = 2)), "sampling error of the mean prediction: NA (too few draws per chain)", fixed = TRUE)
  file <- tempfile()
  on.exit(unlink(file))
  bart_machine_export(cases[[1]][[1]], file)
  expect_output(summary(bart_machine_import(file)), "sampling error of the mean prediction: NA (a loaded model has no training data)", fixed = TRUE)
})
