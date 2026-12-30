# constant_variance_share: the first part of the burn-in of a heteroskedastic model fits the mean forest at a constant variance

n = 150
set.seed(5)
X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
y = 4 * X$x1 + (0.1 + X$x2) * rnorm(n)
het = function(..., y. = y) bartMachine(X, y., num_trees = 10, num_burn_in = 40, num_samples = 40, seed = 3, num_chains = 2, verbose = FALSE, num_variance_trees = 5, ...)

test_that("it is off by default, changes the start and starts as the model of constant variance", {
  off = het(heteroskedastic = TRUE)
  expect_identical(het(heteroskedastic = TRUE, constant_variance_share = 0)$fit$forest, off$fit$forest)
  expect_null(off$constant_variance_share)
  expect_null(off$engine_settings$constant_variance_share)
  on = het(heteroskedastic = TRUE, constant_variance_share = 0.5)
  expect_identical(het(heteroskedastic = TRUE, constant_variance_share = 0.5)$fit$forest, on$fit$forest)
  expect_false(identical(predict(on, X), predict(off, X)))
  plain = bartMachine(X, y, num_trees = 10, num_burn_in = 40, num_samples = 40, seed = 3, num_chains = 2, verbose = FALSE)
  expect_identical(on$fit$sigsqs[1 : 20, ], plain$fit$sigsqs[1 : 20, ])
  expect_identical(on$fit$sigsqs[21 : 60, ], off$fit$sigsqs[21 : 60, ])
  expect_identical(on$fit$kept_sigsqs, off$fit$kept_sigsqs)
  expect_true(all(bart_machine_get_sd_posterior(on, X)$sd_hat > 0))
})

test_that("it finds a jump of the mean in a few rows, which else is taken for noise", {
  set.seed(1)
  m = 400
  Z = as.data.frame(matrix(runif(m * 5), m))
  jump = Z$V1 > 0.8 & Z$V2 > 0.8
  f = 3 * Z$V3 + 20 * jump
  error = function(...) {
    b = bartMachine(Z, f + rnorm(m), num_trees = 200, seed = 2, num_chains = 2, num_samples = 400, verbose = FALSE, heteroskedastic = TRUE, ...)
    sqrt(mean((predict(b, Z) - f)[jump]^2))
  }
  expect_lt(error(constant_variance_share = 0.5), 2)
})

test_that("it goes with the other options, refits, cross-validation and a build in the background", {
  for (more in list(list(thin = 3L), list(dispersed_starts = TRUE), list(num_warm_start = 5L), list(num_warm_start = 40L), list(sample_k = TRUE), list(sparse = FALSE),
      list(linear_covariates = "x3"), list(censored = rep(c(TRUE, FALSE, FALSE), 50)))) {
    m = do.call(het, c(list(heteroskedastic = TRUE, constant_variance_share = 0.3), more))
    expect_true(all(is.finite(predict(m, X))))
  }
  expect_true(all(is.finite(predict(het(y. = exp(y / 4), heteroskedastic = TRUE, constant_variance_share = 0.3, response_transform = "log"), X))))
  m = het(heteroskedastic = TRUE, constant_variance_share = 0.3)
  expect_identical(bartMachine:::refit_settings(m, chain_share = 0.5)$constant_variance_share, 0.3)
  waited = bart_machine_wait(het(heteroskedastic = TRUE, constant_variance_share = 0.3, wait = FALSE))
  expect_identical(waited$fit$forest, m$fit$forest)
  folds = rep(1 : 3, 50)
  cv = function(...) k_fold_cv(X, y, folds_vec = folds, num_trees = 5, num_burn_in = 40, num_samples = 40, seed = 1, verbose = FALSE, heteroskedastic = TRUE, num_variance_trees = 5, ...)
  expect_false(identical(cv()$y_hat, cv(constant_variance_share = 0.5)$y_hat))
  tuned = bartMachineCV(X, y, folds_vec = folds, num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), heteroskedastic_cvs = c(FALSE, TRUE), num_variance_trees = 5, num_burn_in = 40,
    num_samples = 40, seed = 1, verbose = FALSE, constant_variance_share = 0.5, cv_chain_share = 0.5)
  expect_equal(nrow(tuned$cv_stats), 2L)
  expect_identical(tuned$constant_variance_share, if (isTRUE(tuned$additions$heteroskedastic)) 0.5)
})

test_that("it is refused where it means nothing", {
  expect_error(het(constant_variance_share = 0.5), "constant_variance_share is for heteroskedastic")
  expect_error(het(y. = factor(y > 2), constant_variance_share = 0.5), "constant_variance_share is for heteroskedastic")
  expect_error(het(heteroskedastic = TRUE, constant_variance_share = 1), "below 1")
  expect_error(het(heteroskedastic = TRUE, constant_variance_share = -0.1), "constant_variance_share")
  expect_error(het(heteroskedastic = TRUE, num_warm_start = 5), "constant_variance_share")
})
