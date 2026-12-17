# num_warm_start: the first iterations draw every tree from its root down
set.seed(22)
X = data.frame(a = runif(150), b = round(runif(150), 1), c = factor(sample(letters[1:3], 150, TRUE)))
X$a[1:10] = NA
y = ifelse(is.na(X$a), 1, 5 * (X$a > 0.5)) + X$b + (X$c == "b") + rnorm(150, sd = 0.2)
fit_warm = function(..., X. = X, y. = y, num_burn_in = 20) bartMachine(X., y., num_trees = 10, num_burn_in = num_burn_in, num_samples = 60, num_chains = 2, seed = 4, verbose = FALSE,
  use_missing_data = TRUE, ...)

test_that("a warm start changes the chain's start, is off by default and is reproducible", {
  off = fit_warm()
  expect_identical(fit_warm(num_warm_start = 0)$fit$forest, off$fit$forest)
  on = fit_warm(num_warm_start = 3)
  expect_identical(fit_warm(num_warm_start = 3)$fit$forest, on$fit$forest)
  expect_identical(on$fit$num_leaves[1, ], c(10L, 10L))
  expect_true(all(on$fit$num_leaves[2, ] > off$fit$num_leaves[2, ]))
  expect_lt(mean(on$fit$sigsqs[4, ]), mean(off$fit$sigsqs[4, ])) #already fits after 3 iterations
  expect_true(all(as.integer(on$fit$mh_record[2:4, , ]) == 0L) && any(as.integer(on$fit$mh_record[5, , ]) > 0L))
  expect_gt(on$PseudoRsq, 0.9)
})

test_that("a warm start works with the other options and is kept by refits", {
  for (more in list(list(num_cuts = 5), list(sample_k = TRUE), list(cov_prior_vec = c(1, 2, 1, 1, 1)), list(interaction_constraints = list(c("a", "b"))), list(change_any_node = TRUE),
      list(dispersed_starts = TRUE))) {
    m = do.call(fit_warm, c(list(num_warm_start = 2), more))
    expect_true(all(is.finite(predict(m, X))), info = names(more))
  }
  expect_identical(bartMachine:::refit_settings(m)$num_warm_start, 2L)
  classes = fit_warm(num_warm_start = 2, y. = factor(ifelse(y > 3, "u", "v")))
  expect_lt(classes$misclassification_error, 0.15)
  constant = fit_warm(num_warm_start = 2, X. = data.frame(a = rep(1, 150), b = 1:150 %% 2)) #a predictor that cannot split
  expect_true(all(is.finite(predict(constant, constant$X))))
})

test_that("num_warm_start is checked", {
  expect_error(fit_warm(num_warm_start = -1), "num_warm_start")
  expect_error(fit_warm(num_warm_start = 21), "num_warm_start")
})
