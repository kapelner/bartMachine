test_that("bartMachine handles missing data in both training and prediction", {
  set.seed(BART_TESTS$seed)
  n <- 100
  p <- 5
  X <- data.frame(matrix(runif(n * p), ncol = p))
  
  # Introduce missingness in training data
  X[1:10, 1] <- NA
  X[11:20, 2] <- NA
  
  y <- 5 * ifelse(is.na(X[, 1]), 0.5, X[, 1]) + 2 * X[, 3] + rnorm(n, sd = 0.1)
  
  # Train model with missing data support
  model <- bartMachine(
    X, 
    y,
    num_trees = 10,
    num_burn_in = 50,
    num_samples = 50,
    use_missing_data = TRUE,
    verbose = FALSE
  )
  
  expect_s3_class(model, "bartMachine")
  
  # Create prediction data with missing values
  X_pred <- data.frame(matrix(runif(20 * p), ncol = p))
  colnames(X_pred) <- colnames(X)
  X_pred[1:5, 1] <- NA
  X_pred[6:10, 3] <- NA
  
  # Predict on data with missing values
  preds <- predict(model, X_pred)
  expect_length(preds, 20)
  expect_false(any(is.na(preds)))
})


test_that("bartMachine warns on missing data in prediction when feature is off", {
  set.seed(BART_TESTS$seed)
  n <- 50
  X <- data.frame(x1 = runif(n), x2 = runif(n))
  y <- 2 * X$x1 + rnorm(n, sd = 0.1)
  
  # Train model WITHOUT missing data support
  model <- bartMachine(
    X, 
    y,
    num_trees = 5,
    num_burn_in = 10,
    num_samples = 10,
    use_missing_data = FALSE,
    verbose = FALSE
  )
  
  X_pred <- data.frame(x1 = runif(5), x2 = runif(5))
  X_pred[1, 1] <- NA
  
  # Should issue a warning but still predict
  expect_warning(predict(model, X_pred), "rows omitted due to missing data")
})

test_that("bartMachine handles missing data in classification", {
  set.seed(BART_TESTS$seed)
  n <- 100
  X <- data.frame(x1 = runif(n), x2 = runif(n))
  X[1:10, 1] <- NA
  y <- factor(ifelse(ifelse(is.na(X$x1), 0.5, X$x1) + X$x2 > 1, "yes", "no"))
  
  model <- bartMachine(
    X, 
    y,
    num_trees = 5,
    num_burn_in = 20,
    num_samples = 20,
    use_missing_data = TRUE,
    verbose = FALSE
  )
  
  expect_s3_class(model, "bartMachine")
  
  X_pred <- data.frame(x1 = c(NA, 0.1, 0.9), x2 = c(0.5, 0.5, 0.5))
  preds <- predict(model, X_pred, type = "prob")
  expect_length(preds, 3)
  expect_false(any(is.na(preds)))
})

test_that("a missing factor value is predicted the same whichever rows come with it", {
  set.seed(BART_TESTS$seed)
  n <- 150
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b", "c"), n, TRUE)))
  y <- 3 * X$x1 + c(a = 0, b = 2, c = -2)[as.character(X$f)] + rnorm(n, sd = 0.3)
  X$f[sample(n, 20)] <- NA
  model <- bartMachine(X, y, use_missing_data = TRUE, num_trees = 10, num_burn_in = 50, num_samples = 50, seed = 1, verbose = FALSE)
  row_na <- data.frame(x1 = 0.5, f = factor(NA, levels = c("a", "b", "c")))
  alone <- predict(model, row_na)
  with_a <- predict(model, data.frame(x1 = c(0.5, 0.5), f = factor(c(NA, "a"), levels = c("a", "b", "c"))))[1]
  with_ab <- predict(model, data.frame(x1 = c(0.5, 0.5, 0.5), f = factor(c(NA, "a", "b"), levels = c("a", "b", "c"))))[1]
  expect_identical(with_a, alone)
  expect_identical(with_ab, alone)
  # coded as in training: missing in the dummy of every level
  m <- bartMachine:::pre_process_new_data(row_na, model)
  expect_true(all(is.na(m[1, c("f_a", "f_b", "f_c")])))
  # a character column and a factor with fewer levels give the same rows as the training factor
  expect_identical(predict(model, data.frame(x1 = 0.5, f = NA_character_)), alone)
  expect_identical(predict(model, data.frame(x1 = c(0.5, 0.5), f = c("b", "a")))[2],
    predict(model, data.frame(x1 = 0.5, f = factor("a")))[1])
})
