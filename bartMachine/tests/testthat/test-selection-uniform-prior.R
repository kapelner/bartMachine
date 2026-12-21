# Selection by permutation builds its models with uniform split probabilities whatever the fit's prior
# (permutation_settings()): the sparse prior raised the null cutoffs until hardly anything was selected.

test_that("var_selection_by_permute gives the same selection for a sparse and a uniform fit", {
  d <- cov_data()
  args <- list(num_trees = 10, num_burn_in = 20, num_samples = 50, seed = 7, verbose = FALSE)
  m_sparse <- do.call(bartMachine, c(list(d$X, d$y, sparse = TRUE), args))
  m_uniform <- do.call(bartMachine, c(list(d$X, d$y, sparse = FALSE), args))
  sel <- list(num_replicates = 2, num_permutations = 9, num_trees = 5, alpha = 0.2, plot = FALSE, verbose = FALSE)
  vs_sparse <- do.call(var_selection_by_permute, c(list(m_sparse), sel))
  vs_uniform <- do.call(var_selection_by_permute, c(list(m_uniform), sel))
  expect_identical(vs_sparse$var_true_props_avg, vs_uniform$var_true_props_avg)
  expect_identical(vs_sparse$permute_mat, vs_uniform$permute_mat)
  expect_identical(vs_sparse$important_vars_local_names, vs_uniform$important_vars_local_names)
})

test_that("permutation_settings turns the sparse prior off and keeps the rest", {
  d <- cov_data()
  m <- bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 20, num_samples = 50, sparse = TRUE, seed = 7, verbose = FALSE)
  s <- bartMachine:::permutation_settings(m, num_trees = 5)
  expect_false(s$sparse)
  expect_true(m$engine_settings$sparse)
  expect_identical(s$num_trees, 5L)
})
