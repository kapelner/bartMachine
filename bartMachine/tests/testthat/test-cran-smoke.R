# The short tests that CRAN runs (all other files are skipped there, see ../testthat.R)

test_that("regression and classification models build, predict and survive saving", {
  set.seed(1)
  X <- data.frame(x1 = runif(60), x2 = factor(sample(c("a", "b"), 60, TRUE)))
  y <- 3 * X$x1 + (X$x2 == "a") + rnorm(60, sd = 0.2)
  m <- bartMachine(X, y, num_trees = 10, num_burn_in = 50, num_iterations_after_burn_in = 50, seed = 1, verbose = FALSE)
  expect_gt(cor(predict(m, X), y), 0.8)
  expect_identical(bartMachine(X, y, num_trees = 10, num_burn_in = 50, num_iterations_after_burn_in = 50, seed = 1,
                               verbose = FALSE)$fit$forest, m$fit$forest)
  path <- tempfile(fileext = ".rds")
  saveRDS(m, path)
  expect_identical(predict(readRDS(path), X), predict(m, X))
  ci <- calc_credible_intervals(m, X)
  pi <- calc_prediction_intervals(m, X)
  expect_true(all(ci[, "ci_lower"] <= ci[, "ci_upper"]) && mean(pi[, "pi_upper"] - pi[, "pi_lower"]) > mean(ci[, "ci_upper"] - ci[, "ci_lower"]))
  mc <- bartMachine(X, factor(y > 2), num_trees = 10, num_burn_in = 50, num_iterations_after_burn_in = 50, verbose = FALSE)
  expect_true(all(predict(mc, X, verbose = FALSE) >= 0 & predict(mc, X, verbose = FALSE) <= 1))
})

test_that("the random draws leave R's generator alone", {
  set.seed(1)
  X <- data.frame(x = runif(30))
  before <- .Random.seed
  m <- bartMachine(X, X$x, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, verbose = FALSE)
  calc_prediction_intervals(m, X)
  expect_identical(.Random.seed, before)
})
