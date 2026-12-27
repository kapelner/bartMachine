# alpha_cvs: bartMachineCV cross-validates the tree prior's root split probability alpha. The default, c(0.95), is the
# default alpha alone, so the default fit is the one from before alpha_cvs existed.

cv_alpha_data <- function(n = 90) {
  set.seed(11)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  list(X = X, y = 10 * sin(pi * X$x1 * X$x2) + 5 * X$x3 + rnorm(n), folds = rep(1:3, length.out = n))
}

cv_alpha_args <- function(d, ...) {
  c(list(d$X, d$y, num_trees_cvs = 20, k_cvs = 2, nu_q_cvs = list(c(3, 0.9), c(10, 0.75)), folds_vec = d$folds,
         num_burn_in = 100, num_samples = 200, seed = 5, num_chains = 1, verbose = FALSE),
    list(...))
}

test_that("the default alpha_cvs gives the fit of not giving it", {
  d <- cv_alpha_data()
  default <- do.call(bartMachineCV, cv_alpha_args(d))
  explicit <- do.call(bartMachineCV, cv_alpha_args(d, alpha_cvs = 0.95))
  null <- do.call(bartMachineCV, cv_alpha_args(d, alpha_cvs = NULL))
  expect_identical(default$cv_stats, explicit$cv_stats)
  expect_identical(default$cv_stats, null$cv_stats)
  expect_identical(predict(default, d$X), predict(explicit, d$X))
  expect_equal(default$alpha, 0.95)
  # alpha is the last column; the columns before it are those of earlier versions
  expect_identical(colnames(default$cv_stats),
                   c("k", "nu", "q", "num_trees", "oos_error", "% diff with lowest", "alpha"))
  expect_true(all(default$cv_stats[, "alpha"] == 0.95))
})

test_that("an alpha given through ... is used by every model, and giving it with alpha_cvs is an error", {
  d <- cv_alpha_data()
  via_dots <- do.call(bartMachineCV, cv_alpha_args(d, alpha = 0.5))
  via_grid <- do.call(bartMachineCV, cv_alpha_args(d, alpha_cvs = 0.5))
  expect_identical(via_dots$cv_stats, via_grid$cv_stats)
  expect_equal(via_dots$alpha, 0.5)
  expect_error(do.call(bartMachineCV, cv_alpha_args(d, alpha = 0.5, alpha_cvs = c(0.95, 0.5))),
               "not both")
})

test_that("a grid over alpha is cross-validated and the winner's alpha is used by the final model", {
  d <- cv_alpha_data()
  cv <- do.call(bartMachineCV, cv_alpha_args(d, alpha_cvs = c(0.95, 0.5)))
  expect_equal(nrow(cv$cv_stats), 4)
  expect_setequal(unique(unname(cv$cv_stats[, "alpha"])), c(0.95, 0.5))
  expect_equal(cv$alpha, unname(cv$cv_stats[1, "alpha"]))
  expect_true(all(diff(cv$cv_stats[, "oos_error"]) >= 0))
  # each grid point's error is that of k_fold_cv with its alpha (for the prior of sigma^2 whose models are built; the other one's
  # error comes from them by reweighting, unless the weights are too uneven)
  row <- cv$cv_stats[cv$cv_stats[, "alpha"] == 0.5 & cv$cv_stats[, "nu"] == 10, ]
  rmse <- k_fold_cv(d$X, d$y, k_folds = 3, folds_vec = d$folds, num_trees = 20, k = 2, nu = 10, q = 0.75, alpha = 0.5,
                    num_burn_in = 100, num_samples = 200, seed = 5, num_chains = 1)$rmse
  expect_identical(unname(row["oos_error"]), rmse)
})

test_that("a grid over alpha works for classification", {
  d <- cv_alpha_data()
  yc <- factor(ifelse(d$y > median(d$y), "a", "b"))
  cv <- bartMachineCV(d$X, yc, num_trees_cvs = 20, k_cvs = 2, alpha_cvs = c(0.95, 0.5), folds_vec = d$folds,
                      num_burn_in = 100, num_samples = 200, seed = 5, num_chains = 1, verbose = FALSE)
  expect_equal(nrow(cv$cv_stats), 2)
  expect_equal(cv$alpha, unname(cv$cv_stats[1, "alpha"]))
})

test_that("alpha_cvs is validated", {
  d <- cv_alpha_data(n = 30)
  for (bad in list(0, 1, c(0.5, 1.2), c(0.5, NA), "0.5", numeric(0))) {
    expect_error(do.call(bartMachineCV, cv_alpha_args(d, alpha_cvs = bad)))
  }
})
