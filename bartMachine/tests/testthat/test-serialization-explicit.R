# A model is plain R data, so saving and loading it keeps everything. (In bartMachine 1.x its trees were a Java object, which
# survived only with serialize = TRUE.)

test_that("a saved and reloaded model is the same model, whatever serialize is", {
  d <- cov_data()
  for (serialize in c(FALSE, TRUE)) {
    m <- expect_no_warning(cov_fit(d$X, d$y, seed = 1, serialize = serialize))
    path <- tempfile(fileext = ".rds")
    saveRDS(m, path)
    loaded <- readRDS(path)
    unlink(path)
    expect_identical(loaded$fit, m$fit)
    bartMachine:::clear_prediction_cache()
    y_hat <- predict(m, d$X, verbose = FALSE)
    bartMachine:::clear_prediction_cache()
    expect_identical(predict(loaded, d$X, verbose = FALSE), y_hat)
    expect_identical(get_var_counts_over_chain(loaded), get_var_counts_over_chain(m))
    expect_identical(bart_machine_upgrade(loaded), loaded)
  }
})

test_that("prediction intervals are correct on a model reloaded in a fresh session (issue #63)", {
  skip_on_cran()

  set.seed(BART_TESTS$seed)
  n <- 100
  X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  y <- 10 * X$x1 + rnorm(n, sd = 5)

  model <- bartMachine(
    X, y,
    num_trees = 20,
    num_burn_in = 50,
    num_iterations_after_burn_in = 200,
    seed = BART_TESTS$seed,
    verbose = FALSE
  )
  rds_path <- tempfile(fileext = ".rds")
  out_path <- tempfile(fileext = ".rds")
  script_path <- tempfile(fileext = ".R")
  on.exit(unlink(c(rds_path, out_path, script_path)), add = TRUE)
  saveRDS(model, rds_path)
  pi_here <- calc_prediction_intervals(model, model$X[1:10, ], num_samples_per_data_point = 2000)

  writeLines(c(
    sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
    "suppressMessages(library(bartMachine))",
    sprintf("mod <- readRDS(%s)", deparse(rds_path)),
    "new_x <- mod$X[1:10, ]",
    "res <- list(",
    "  pred = predict(mod, new_x, verbose = FALSE),",
    "  ci = calc_credible_intervals(mod, new_x),",
    "  pi = calc_prediction_intervals(mod, new_x, num_samples_per_data_point = 2000),",
    "  sigma = mean(sqrt(get_sigsqs(mod)))",
    ")",
    sprintf("saveRDS(res, %s)", deparse(out_path))
  ), script_path)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  status <- system2(rscript, c("--vanilla", shQuote(script_path)), stdout = FALSE, stderr = FALSE)
  expect_equal(status, 0L)
  res <- readRDS(out_path)

  ci_width <- res$ci[, 2] - res$ci[, 1]
  pi_width <- res$pi[, 2] - res$pi[, 1]
  pi_center <- rowMeans(res$pi)

  # Noise must widen the PI well beyond the CI (with the bug they were equal) ... The excess is about
  # 3.92 * (sqrt(sigma^2 + sd_f^2) - sd_f), which is below 2 * sigma when the posterior sd of f is near sigma (record 10
  # here, whose excess was within Monte Carlo error of 2 * sigma before and after the 1.4.5 change of which sigma^2 draws
  # the noise uses)
  expect_true(all(pi_width > ci_width + res$sigma))
  # ... and the PI must stay centered on the prediction (with the bug it was shifted up by E[sigma]).
  expect_lt(max(abs(pi_center - res$pred)), 0.5 * res$sigma)
  # ... and it draws exactly what the model drew where it was built (not from a fallback generator)
  expect_identical(res$pi, pi_here)
})
