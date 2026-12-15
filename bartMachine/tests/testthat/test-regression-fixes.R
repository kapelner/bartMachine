# Regression tests for bugs found while writing the coverage tests.

quick_sel <- list(num_reps_for_avg = 1, num_permute_samples = 5, num_trees_for_permute = 5, num_trees_pred_cv = 5)
sel_methods <- c("important_vars_local_names", "important_vars_global_max_names", "important_vars_global_se_names")

test_that("var_selection_by_permute_cv accepts preset folds (n was undefined)", {
  m <- cov_reg_model()
  folds <- rep(1:2, length.out = m$n)
  res <- do.call(var_selection_by_permute_cv, c(list(m, folds_vec = folds, verbose = FALSE), quick_sel))
  expect_true(res$best_method %in% sel_methods)
  expect_type(res$important_vars_cv, "character")
})

test_that("var_selection_by_permute_cv works for classification models", {
  mc <- cov_class_model()
  res <- do.call(var_selection_by_permute_cv, c(list(mc, k_folds = 2, verbose = FALSE), quick_sel))
  expect_true(res$best_method %in% sel_methods)
  expect_true(all(res$important_vars_cv %in% mc$training_data_features))

  # preset folds on a classification model exercise both fixes together
  res_folds <- do.call(var_selection_by_permute_cv,
                       c(list(mc, folds_vec = rep(1:2, length.out = mc$n), verbose = FALSE), quick_sel))
  expect_true(res_folds$best_method %in% sel_methods)
})

test_that("bisectK ignores columns with zero permutation sd", {
  set.seed(BART_TESTS$seed)
  permute_mat <- matrix(rnorm(200), nrow = 50)
  args <- list(tol = 0.01, coverage = 0.95, x_left = 1, x_right = 20, countLimit = 100)
  k_plain <- do.call(bartMachine:::bisectK, c(args, list(
    permute_mat = permute_mat, perm_mean = colMeans(permute_mat), perm_se = matrixStats::colSds(permute_mat)
  )))

  with_zero <- cbind(permute_mat, 0)
  k_zero <- do.call(bartMachine:::bisectK, c(args, list(
    permute_mat = with_zero, perm_mean = colMeans(with_zero), perm_se = matrixStats::colSds(with_zero)
  )))
  expect_false(is.na(k_zero))
  expect_equal(k_zero, k_plain)

  all_zero <- matrix(0, nrow = 10, ncol = 3)
  k_all <- do.call(bartMachine:::bisectK, c(args, list(
    permute_mat = all_zero, perm_mean = colMeans(all_zero), perm_se = rep(0, 3)
  )))
  expect_true(is.finite(k_all))
})

test_that("var_selection_by_permute copes with a constant covariate and never selects it", {
  d <- cov_data()
  X <- d$X
  X$const <- 1
  m <- cov_fit(X, d$y)
  res <- var_selection_by_permute(m, num_reps_for_avg = 1, num_permute_samples = 5, num_trees_for_permute = 5,
                                  plot = FALSE, verbose = FALSE)
  expect_equal(unname(res$var_true_props_avg["const"]), 0)
  expect_false("const" %in% res$important_vars_local_names)
  expect_false("const" %in% res$important_vars_global_max_names)
  expect_false("const" %in% res$important_vars_global_se_names)
})

test_that("node_prediction_training_data_indices accepts a data frame of new data", {
  m <- cov_reg_model(flush_indices_to_save_RAM = FALSE)
  d <- cov_data()
  new <- d$X[1:3, ]
  idx_new <- node_prediction_training_data_indices(m, new)
  expect_true(is.array(idx_new))
  expect_equal(dim(idx_new)[1], 3)
  idx_train <- node_prediction_training_data_indices(m)
  expect_equal(dim(idx_new)[-1], dim(idx_train)[-1])
})

test_that("node indices and projection weights preprocess factor predictors in new data", {
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
  y <- X$x1 + (X$f == "a") + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y, flush_indices_to_save_RAM = FALSE)
  new <- X[1:4, ]

  idx <- node_prediction_training_data_indices(m, new)
  expect_equal(dim(idx)[1], 4)

  w <- get_projection_weights(m, new)
  expect_equal(dim(w), c(4, n))
  # each row is a set of weights over the training responses
  expect_equal(unname(rowSums(w)), rep(1, 4), tolerance = 1e-6)
  expect_true(all(w >= 0))
  expect_equal(dim(get_projection_weights(m, new, regression_kludge = TRUE)), c(4, n))
})
