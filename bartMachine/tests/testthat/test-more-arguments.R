test_that("bartMachine runs with Xy argument", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  y <- X[, 1] + rnorm(BART_TESTS$small_data_n, sd = 0.1)
  Xy <- cbind(X, y)
  colnames(Xy)[3] <- "y"
  
  model <- bartMachine(
    Xy = Xy,
    num_trees = 10,
    num_burn_in = 5,
    num_samples = 5,
    verbose = FALSE
  )
  expect_s3_class(model, "bartMachine")
  expect_equal(model$y, y)
})

test_that("bartMachine runs with prob_rule_class", {
  set.seed(BART_TESTS$seed)
  n <- BART_TESTS$small_data_n
  p <- 2
  X <- data.frame(matrix(runif(n * p), ncol = p))
  y <- factor(ifelse(X[, 1] > 0.5, "1", "0"))
  
  model <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_samples = 5,
    prob_rule_class = 0.3,
    verbose = FALSE
  )
  expect_s3_class(model, "bartMachine")
  # Note: The prob_rule_class is used during prediction, but stored in the model?
  # Let's check if it's stored. Based on documentation it might not be directly exposed 
  # in the list but used in internal Java object or classification logic.
  # However, it is an argument, so we test it doesn't crash.
})

test_that("bartMachine runs with run_in_sample = FALSE", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  y <- X[, 1] + rnorm(BART_TESTS$small_data_n, sd = 0.1)
  
  model <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_samples = 5,
    run_in_sample = FALSE,
    verbose = FALSE
  )
  expect_s3_class(model, "bartMachine")
  expect_null(model$y_hat_train)
  expect_null(model$residuals)
  expect_null(model$L1_err_train)
  expect_null(model$L2_err_train)
  expect_null(model$PseudoRsq)
  expect_null(model$rmse_train)
})


test_that("bartMachine runs with seed argument", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  y <- X[, 1] + rnorm(BART_TESTS$small_data_n, sd = 0.1)
  
  # We should get identical results if we pass the same seed
  set.seed(BART_TESTS$seed)
  model1 <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_samples = 5,
    seed = BART_TESTS$seed,
    verbose = FALSE
  )
  
  set.seed(BART_TESTS$seed)
  model2 <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_samples = 5,
    seed = BART_TESTS$seed,
    verbose = FALSE
  )
  
  expect_equal(model1$y_hat_train, model2$y_hat_train)
})

test_that("bartMachine runs with impute_missingness_with_x_j_bar_for_lm", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  X[1:5, 1] <- NA
  y <- X[, 2] + rnorm(BART_TESTS$small_data_n, sd = 0.1)
  
  model <- bartMachine(
    X, y,
    num_trees = 10,
    num_burn_in = 5,
    num_samples = 5,
    use_missing_data = TRUE,
    impute_for_lm = TRUE,
    verbose = FALSE
  )
  expect_s3_class(model, "bartMachine")
})

test_that("bartMachine runs with print_tree_illustrations", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(BART_TESTS$small_data_n * 2), ncol = 2))
  y <- X[, 1] + rnorm(BART_TESTS$small_data_n, sd = 0.1)

  # The illustrations are written as PNGs to the working directory, so keep them out of tests/testthat/
  png_dir <- tempfile("tree_illustrations")
  dir.create(png_dir)
  old_wd <- setwd(png_dir)
  on.exit({ setwd(old_wd); unlink(png_dir, recursive = TRUE) }, add = TRUE)

  # Capturing output because it prints to stdout
  capture.output({
    model <- bartMachine(
      X, y,
      num_trees = 2, # Small number to reduce output
      num_burn_in = 2,
      num_samples = 2,
      print_tree_illustrations = TRUE,
      verbose = FALSE
    )
  })
  expect_s3_class(model, "bartMachine")

  # also with a response transform and of the model that cross-validation builds: once
  drawn <- function(fit, y, ...) {
    unlink(list.files())
    said <- capture.output(fit(X, y, num_burn_in = 2, num_samples = 2, seed = 1, print_tree_illustrations = TRUE, verbose = TRUE, ...))
    expect_length(grep("printing the illustrations of the trees of 2 posterior samples", said), 1)
    expect_identical(list.files(), c("BART_sample_00001.png", "BART_sample_00002.png"))
  }
  grade <- cut(y, quantile(y, 0:3 / 3), c("a", "b", "c"), include.lowest = TRUE, ordered_result = TRUE)
  drawn(bartMachine, exp(y), num_trees = 2, response_transform = "log")
  drawn(bartMachineCV, exp(y), num_trees_cvs = 2, k_cvs = 2, k_folds = 2, response_transform = "log")
  drawn(bartMachineCV, grade, num_trees_cvs = 2, k_cvs = 2, k_folds = 2)
})

test_that("change_any_node changes the sampler, is kept by refits and is off by default", {
  d <- cov_data(n = 80)
  fit <- function(...) cov_fit(d$X, d$y, num_trees = 10, num_burn_in = 50, num_samples = 50, seed = 2, ...)
  off <- fit()
  on <- fit(change_any_node = TRUE)
  expect_identical(fit(change_any_node = FALSE)$fit$forest, off$fit$forest)
  expect_false(identical(on$fit$forest, off$fit$forest))
  expect_gt(on$PseudoRsq, 0.8)
  expect_true(bartMachine:::refit_settings(on)$change_any_node)
  # with ties, missing data, a grid, constraints and a covariate prior
  X <- data.frame(a = round(d$X[[1]], 1), b = d$X[[2]], c = factor(rep(1:4, 20)))
  X$b[1:15] <- NA
  m <- cov_fit(X, d$y, num_burn_in = 100, use_missing_data = TRUE, change_any_node = TRUE, interaction_constraints = list(c(1, 2)))
  expect_true(all(is.finite(predict(m, X))))
  expect_true(all(is.finite(predict(cov_fit(X, d$y, num_burn_in = 100, use_missing_data = TRUE, change_any_node = TRUE, num_cuts = 5), X))))
})
