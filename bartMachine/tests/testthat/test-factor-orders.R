# factor_orders: a factor as numeric predictors with its levels in random orders
set.seed(24)
n = 200
X = data.frame(x = runif(n), g = factor(sample(sprintf("l%02d", 1:20), n, TRUE)), h = factor(sample(c("u", "v"), n, TRUE)))
high = as.integer(X$g) %% 2 == 0
y = 3 * high + X$x + rnorm(n, sd = 0.2)
fit_orders = function(..., X. = X) bartMachine(X., y, num_trees = 20, num_burn_in = 200, num_samples = 200, num_chains = 2, seed = 7, verbose = FALSE, ...)

test_that("factors with more than two levels become orders, off by default", {
  expect_identical(fit_orders(factor_orders = 0)$fit$forest, fit_orders()$fit$forest)
  m = fit_orders(factor_orders = 4)
  expect_identical(m$training_data_features, c("x", paste0("g_order_", 1:4), "h_u", "h_v"))
  codes = m$model_matrix_training_data[, 2:5]
  expect_true(all(codes > 0 & codes < 1))
  for (k in 1:4) expect_equal(length(unique(codes[, k])), nlevels(X$g)) #a number per level
  expect_false(identical(rank(codes[, 1]), rank(codes[, 2])))
  expect_equal(m$engine_settings$cov_split_prior, c(1, rep(1 / 4, 4), 0.5, 0.5))
  expect_lt(fit_orders(factor_orders = 30, sparse = FALSE)$rmse_train, fit_orders(sparse = FALSE)$rmse_train) #levels that behave alike
})

test_that("predictions, refits and exported models use the same orders", {
  m = fit_orders(factor_orders = 10)
  some = droplevels(X[X$g %in% c("l03", "l17"), ][1:5, ]) #other levels, other numbers of the levels
  expect_identical(predict(m, some), predict(m, X)[match(rownames(some), rownames(X))])
  as_text = transform(some, g = as.character(g))
  expect_identical(predict(m, as_text), predict(m, some))
  unseen = data.frame(x = 0.5, g = "new", h = "u")
  expect_true(is.finite(predict(m, unseen)))
  expect_true(is.finite(k_fold_cv(X, y, k_folds = 3, num_trees = 10, num_burn_in = 30, num_samples = 50, seed = 1, verbose = FALSE, factor_orders = 5)$rmse))
  expect_true(is.finite(cov_importance_test(m, covariates = "g", num_permutations = 3, plot = FALSE, verbose = FALSE)$pval))
  file = tempfile(fileext = ".rds")
  bart_machine_export(m, file)
  expect_equal(predict(bart_machine_import(file), some), predict(m, some))
  places = readRDS(file)$features$level_places$g
  expect_equal(unname(places[as.character(X$g), ]), unname(m$model_matrix_training_data[, paste0("g_order_", 1:10)]))
})

test_that("missing levels, indicators of them and constraints work with orders", {
  X. = X
  X.$g[1:20] = NA
  m = fit_orders(X. = X., factor_orders = 3, use_missing_data = TRUE, missing_indicators = TRUE)
  expect_true("M_g_order_1" %in% colnames(m$model_matrix_training_data) && !"M_g_order_2" %in% colnames(m$model_matrix_training_data))
  expect_true(all(is.finite(predict(m, X.))))
  constrained = fit_orders(factor_orders = 3, interaction_constraints = list("x", c("g", "h")))
  expect_identical(constrained$engine_settings$interaction_groups[[2]], 1:5)
  expect_error(fit_orders(factor_orders = -1), "factor_orders")
})
