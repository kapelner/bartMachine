# linearity_test()'s null (2.3.0): sign flips of the OLS residuals, scaled by 1 / sqrt(1 - h_i) and projected on the design again, in place of
# permutations of the residuals

test_that("the engine's leverages are those of lm()", {
  set.seed(3)
  X <- data.frame(a = rnorm(60), b = runif(60), f = factor(sample(c("u", "v", "w"), 60, TRUE)))
  design <- unname(bartMachine:::pre_process_training_data(X)$data)
  storage.mode(design) <- "double"
  y <- rnorm(60)
  expect_equal(bartMachine:::bart_ols_leverages_cpp(design), unname(hatvalues(lm(y ~ design))), tolerance = 1e-12)
})

test_that("linearity_test() draws sign flips: the result differs from permuting the residuals, and lin_mod gives the same test", {
  set.seed(5)
  n <- 80
  X <- data.frame(a = runif(n), b = runif(n))
  y <- 2 * X$a - X$b + rnorm(n, sd = 0.1 + X$a)
  args <- list(num_trees = 10, num_burn_in = 50, num_iterations_after_burn_in = 100, seed = 7)
  flips <- do.call(linearity_test, c(list(X = X, y = y, num_permutations = 8, plot = FALSE, verbose = FALSE), args))
  expect_length(flips$permutation_samples_of_error, 8)
  expect_true(all(flips$permutation_samples_of_error < 1))
  expect_equal(flips$pval, (sum(flips$permutation_samples_of_error >= flips$observed_error_estimate) + 1) / 9)

  # the permutation test of the same model of the residuals is another test
  residuals <- y - fitted(lm(y ~ ., data = cbind(X, y = y)))
  model <- do.call(bartMachine, c(list(X, as.numeric(residuals), verbose = FALSE), args))
  permuted <- cov_importance_test(model, num_permutations = 8, plot = FALSE, verbose = FALSE)
  expect_equal(permuted$observed_error_estimate, flips$observed_error_estimate)
  expect_false(isTRUE(all.equal(permuted$permutation_samples_of_error, flips$permutation_samples_of_error)))

  # lm(y ~ a + b) has the design that linearity_test(X, y) builds, so its residuals and projection are the same
  with_lm <- do.call(linearity_test, c(list(lin_mod = lm(y ~ a + b, data = cbind(X, y = y)), X = X, y = y, num_permutations = 8,
                                            plot = FALSE, verbose = FALSE), args))
  expect_equal(with_lm$observed_error_estimate, flips$observed_error_estimate, tolerance = 1e-6)
  expect_equal(with_lm$permutation_samples_of_error, flips$permutation_samples_of_error, tolerance = 1e-6)
})

test_that("linearity_test() refuses missing values", {
  X <- data.frame(a = c(NA, runif(29)), b = runif(30))
  expect_error(linearity_test(X = X, y = rnorm(30), num_permutations = 2, plot = FALSE, verbose = FALSE), "missing")
})
