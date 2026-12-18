# sparse = TRUE: the split probabilities are drawn in every iteration (their posterior: calibration/stationarity/exact_check.R)
set.seed(23)
X = data.frame(matrix(runif(100 * 30), 100))
y = 5 * X$X1 + 3 * (X$X2 > 0.5) + rnorm(100, sd = 0.3)
fit_sparse = function(..., X. = X, y. = y) bartMachine(X., y., num_trees = 15, num_burn_in = 200, num_samples = 200, num_chains = 2, seed = 5, verbose = FALSE, ...)

test_that("the sparse prior learns which predictors matter, and is on by default (since 2.3.0)", {
  off = fit_sparse(sparse = FALSE)
  expect_null(off$fit$split_probs)
  on = fit_sparse(sparse = TRUE)
  expect_identical(fit_sparse()$fit$forest, on$fit$forest)
  expect_true(fit_sparse()$sparse)
  expect_identical(fit_sparse(sparse = TRUE)$fit$split_probs, on$fit$split_probs)
  expect_named(on$fit$split_probs, colnames(X))
  expect_equal(sum(on$fit$split_probs), 1)
  expect_setequal(names(sort(on$fit$split_probs, decreasing = TRUE))[1:2], c("X1", "X2"))
  expect_gt(sum(on$fit$split_probs[1:2]), 0.5)
  expect_identical(dim(on$fit$split_concentrations), dim(on$fit$sigsqs))
  expect_true(all(on$fit$split_concentrations[1:101, ] == 30)) #not drawn in the first half of the burn-in
  expect_gt(length(unique(c(on$fit$split_concentrations))), 100)
  share = function(m) mean(rowSums(get_var_counts_over_chain(m)[, 1:2]) / rowSums(get_var_counts_over_chain(m)))
  expect_gt(share(on), share(off) + 0.2)
})

test_that("the sparse prior works with the other options and is kept by refits", {
  X. = data.frame(a = X$X1, b = factor(rep(letters[1:5], 20)), c = round(X$X2, 1), d = 1)
  X.$a[1:8] = NA
  for (more in list(list(), list(num_cuts = 4), list(cov_prior_vec = c(1, rep(0.2, 5), 1, 1)), list(interaction_constraints = list(c("a", "b"))), list(change_any_node = TRUE, dispersed_starts = TRUE),
      list(num_warm_start = 3, sample_k = TRUE))) {
    m = suppressWarnings(do.call(fit_sparse, c(list(sparse = TRUE, X. = X., use_missing_data = TRUE), more)))
    expect_true(all(is.finite(predict(m, X.))))
    expect_equal(sum(m$fit$split_probs), 1)
    expect_identical(m$fit$split_probs[["d"]], 0) #constant
  }
  expect_true(bartMachine:::refit_settings(m)$sparse)
  classes = fit_sparse(sparse = TRUE, y. = factor(ifelse(y > 4, "u", "v")))
  #2 of 30 predictors matter: their share is several times the uniform 2/30 (with sample_k's prior centred on k since 2.3.0 it is 0.24 for this
  #seed, 0.56 on average over 20 seeds; with stochtree's more shrinking prior 0.67)
  expect_gt(sum(classes$fit$split_probs[1:2]), 0.2)
  importance = investigate_var_importance(classes, plot = FALSE, num_replicates = 2, verbose = FALSE)
  expect_identical(names(importance$split_probs), names(importance$avg_var_props))
  expect_error(fit_sparse(sparse = NA), "sparse")
})
