test_that("bartMachine serialization works when serialize = TRUE", {
  skip_on_cran() # Serialization tests can be slow or problematic on CRAN
  
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  y <- X[, 1] + rnorm(BART_TESTS$small_data_n, sd = 0.1)
  
  # Build model with serialization enabled
  model <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_iterations_after_burn_in = 5,
    serialize = TRUE,
    verbose = FALSE
  )
  
  # Save to a temporary file
  tmp_path <- tempfile(fileext = ".rds")
  saveRDS(model, tmp_path)
  
  # Load it back
  model_loaded <- readRDS(tmp_path)
  
  # Check if the loaded model can predict
  # This verifies that the Java object was correctly restored
  pred <- predict(model_loaded, X, verbose = FALSE)
  expect_length(pred, nrow(X))
  expect_false(is.null(model_loaded$java_bart_machine))
  
  unlink(tmp_path)
})

test_that("bartMachine serialization fails/warns when serialize = FALSE", {
  skip_on_cran()
  
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  y <- X[, 1] + rnorm(BART_TESTS$small_data_n, sd = 0.1)
  
  # Build model with serialization disabled (default)
  model <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_iterations_after_burn_in = 5,
    serialize = FALSE,
    verbose = FALSE
  )
  
  # Save to a temporary file
  tmp_path <- tempfile(fileext = ".rds")
  saveRDS(model, tmp_path)
  
  # Load it back
  model_loaded <- readRDS(tmp_path)
  
  # The Java object pointer should be dead or null, or prediction should fail
  # Note: rJava objects that are not serialized become null or invalid pointers upon reload
  # attempting to use them usually throws an error.
  
  expect_error(predict(model_loaded, X, verbose = FALSE))
  
  unlink(tmp_path)
})

test_that("prediction intervals are correct on a model reloaded in a fresh JVM (issue #63)", {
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
    serialize = TRUE,
    seed = BART_TESTS$seed,
    verbose = FALSE
  )
  rds_path <- tempfile(fileext = ".rds")
  out_path <- tempfile(fileext = ".rds")
  script_path <- tempfile(fileext = ".R")
  on.exit(unlink(c(rds_path, out_path, script_path)), add = TRUE)
  saveRDS(model, rds_path)
  # the model's first prediction intervals here: its generator is seeded from `seed` on first use (and not saved), so
  # the reloaded model's first intervals must be the same draws (the noise is drawn directly from that generator)
  pi_here <- calc_prediction_intervals(model, model$X[1:10, ], num_samples_per_data_point = 2000)

  # The fresh session must not build a model before predicting: the normal draws used to come from one JVM-wide
  # table, which building a model filled (hiding the bug); there are no tables since 1.4.5.
  writeLines(c(
    "options(java.parameters = c('-Xmx1g', '--add-modules=jdk.incubator.vector'))",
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
