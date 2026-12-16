# The fold models of a regression's cross-validation (k_fold_cv, and so bartMachineCV) are built in Java
# (runKFoldCV); they get the interaction constraints and the number of chains (when set) of the model of all the
# data, as the fold models of a classification (built by build_bart_machine) always did.

cv_fold_data <- function(n = 150) {
  set.seed(11)
  X <- data.frame(x1 = runif(n, -1, 1), x2 = runif(n, -1, 1), x3 = runif(n, -1, 1))
  # all of the signal is the interaction of x1 and x2
  list(X = X, y = 4 * X$x1 * X$x2 + rnorm(n, 0, 0.1), folds = rep(1:3, length.out = n))
}

cv_fold_args <- function(d, ...) {
  c(list(d$X, d$y, k_folds = 3, folds_vec = d$folds, num_trees = 20, num_burn_in = 100,
         num_iterations_after_burn_in = 200, seed = 5), list(...))
}

test_that("the fold models of a regression respect the interaction constraints", {
  d <- cv_fold_data()
  free <- do.call(k_fold_cv, cv_fold_args(d))
  # x1 and x2 may not split in the same tree: an additive fit cannot find the signal
  constrained <- do.call(k_fold_cv, cv_fold_args(d, interaction_constraints = list(1, 2, 3)))
  expect_gt(free$PseudoRsq, 0.6)
  expect_lt(constrained$PseudoRsq, 0.25)
  expect_gt(constrained$rmse, 1.5 * free$rmse)
  # constraints that allow the interaction fit it
  allowed <- do.call(k_fold_cv, cv_fold_args(d, interaction_constraints = list(c(1, 2), 3)))
  expect_gt(allowed$PseudoRsq, 0.6)
})

test_that("the fold models of a regression run the number of chains set", {
  d <- cv_fold_data(n = 90)
  default <- do.call(k_fold_cv, cv_fold_args(d))
  one <- do.call(k_fold_cv, cv_fold_args(d, num_chains = 1))
  two <- do.call(k_fold_cv, cv_fold_args(d, num_chains = 2))
  # with no number of chains set a fold model has one chain, as before
  expect_identical(default$y_hat, one$y_hat)
  expect_false(identical(two$y_hat, one$y_hat))
  # reproducible with the seed
  expect_identical(do.call(k_fold_cv, cv_fold_args(d, num_chains = 2))$y_hat, two$y_hat)
})

test_that("bartMachineCV's regression fold models get num_chains and interaction_constraints", {
  d <- cv_fold_data(n = 90)
  cv_args <- list(d$X, d$y, num_tree_cvs = 20, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), folds_vec = d$folds,
                  num_burn_in = 100, num_iterations_after_burn_in = 200, seed = 5, verbose = FALSE)
  for (extra in list(list(), list(num_chains = 2), list(interaction_constraints = list(1, 2, 3)))) {
    cv <- do.call(bartMachineCV, c(cv_args, extra))
    rmse <- do.call(k_fold_cv, c(cv_fold_args(d, k = 2, nu = 3, q = 0.9), extra))$rmse
    expect_identical(unname(cv$cv_stats[1, "oos_error"]), rmse)
  }
})
