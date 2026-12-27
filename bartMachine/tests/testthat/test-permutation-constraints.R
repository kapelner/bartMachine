# The models that var_selection_by_permute (and so var_selection_by_permute_cv) and cov_importance_test build on the
# model's data (permuted or not) have the model's interaction constraints. For regression they are built in the engine
# (src/bart_refits.h). Before 1.4.5 all of them dropped the constraints.

perm_constraint_data <- function(n = 120) {
  set.seed(11)
  X <- data.frame(x1 = runif(n, -1, 1), x2 = runif(n, -1, 1), x3 = runif(n, -1, 1))
  # all of the signal is the interaction of x1 and x2
  list(X = X, y = 4 * X$x1 * X$x2 + rnorm(n, 0, 0.1))
}

perm_constraint_model <- function(d, y = d$y, ...) {
  build_bart_machine(d$X, y, num_trees = 20, num_burn_in = 100, num_samples = 100, seed = 5,
                     verbose = FALSE, ...)
}

interaction_count_x1_x2 <- function(bart_machine) {
  counts <- bartMachine:::bart_count_interactions_cpp(bart_machine$fit$forest)
  counts[1, 2] + counts[2, 1]
}

test_that("cov_importance_test's regression permutation models have the model's interaction constraints", {
  d <- perm_constraint_data()
  free <- perm_constraint_model(d)
  # x1 and x2 may not split in the same tree: no additive fit finds the signal
  constrained <- perm_constraint_model(d, interaction_constraints = list(1, 2, 3))
  expect_gt(free$PseudoRsq, 0.9)
  expect_lt(constrained$PseudoRsq, 0.6)
  # permuting the useless x3 leaves the fit as it was: models with the constraints fit as badly as the model does
  # (without them they fit the interaction, as the free model's permutation models do)
  free_test <- cov_importance_test(free, covariates = 3, num_permutations = 4, plot = FALSE, verbose = FALSE)
  test <- cov_importance_test(constrained, covariates = 3, num_permutations = 4, plot = FALSE, verbose = FALSE)
  expect_gt(min(free_test$permutation_samples_of_error), 0.9)
  expect_lt(max(test$permutation_samples_of_error), 0.6)
})

test_that("var_selection_by_permute's regression models have the model's interaction constraints", {
  d <- perm_constraint_data()
  # the builds start from the data, settings and seed of the model, so without the constraints they would be the same
  # for both models
  free <- var_selection_by_permute(perm_constraint_model(d), num_replicates = 2, num_permutations = 3, alpha = 0.25,
                                   plot = FALSE, verbose = FALSE)
  constrained <- var_selection_by_permute(perm_constraint_model(d, interaction_constraints = list(1, 2, 3)),
                                          num_replicates = 2, num_permutations = 3, alpha = 0.25, plot = FALSE, verbose = FALSE)
  expect_false(identical(free$var_true_props_avg, constrained$var_true_props_avg))
  expect_false(identical(free$permute_mat, constrained$permute_mat))
  # with no constraints the result is reproducible with the seed
  expect_identical(var_selection_by_permute(perm_constraint_model(d), num_replicates = 2, num_permutations = 3, alpha = 0.25,
                                            plot = FALSE, verbose = FALSE), free)
})

test_that("the models built for a classification model have its interaction constraints", {
  d <- perm_constraint_data()
  yc <- factor(ifelse(d$y > 0, "pos", "neg"))
  bm <- perm_constraint_model(d, y = yc, interaction_constraints = list(1, 2, 3))
  expect_identical(interaction_count_x1_x2(bm), 0L)
  investigated <- interaction_investigator(bm, num_replicates = 2, plot = FALSE, verbose = FALSE)
  expect_identical(investigated$interaction_counts_avg["x1", "x2"], 0)
  free <- interaction_investigator(perm_constraint_model(d, y = yc), num_replicates = 2, plot = FALSE, verbose = FALSE)
  expect_gt(free$interaction_counts_avg["x1", "x2"], 0)
  test <- cov_importance_test(bm, covariates = "x3", num_permutations = 2, plot = FALSE, verbose = FALSE)
  expect_length(test$permutation_samples_of_error, 2)
})

test_that("permutation models have one chain (regression) or one per core (classification), whatever the model has", {
  d <- perm_constraint_data(n = 60)
  yc <- factor(ifelse(d$y > 0, "pos", "neg"))
  for (chains in list(NULL, 2)) {
    expect_identical(bartMachine:::permutation_settings(perm_constraint_model(d, y = yc, num_chains = chains))$num_chains,
                     as.integer(bart_machine_num_cores()))
    expect_identical(bartMachine:::permutation_settings(perm_constraint_model(d, num_chains = chains))$num_chains, 1L)
  }
  # other refits keep the number of chains that the user set
  set_two <- perm_constraint_model(d, y = yc, num_chains = 2)
  expect_identical(bartMachine:::refit_settings(set_two)$num_chains, 2L)
  expect_identical(bartMachine:::refit_settings(perm_constraint_model(d), one_chain = TRUE)$num_chains, 1L)
})

test_that("var_selection_by_permute_cv's models of the selected variables keep what is left of the constraints", {
  d <- perm_constraint_data(n = 60)
  bm <- perm_constraint_model(d, interaction_constraints = list(c(1, 2), 3))
  cv <- var_selection_by_permute_cv(bm, k_folds = 2, num_replicates = 1, num_permutations = 3, alpha = 0.25,
                                    num_trees_final = 10, verbose = FALSE)
  expect_true(all(cv$important_vars_cv %in% names(d$X)))
  expect_identical(cv, var_selection_by_permute_cv(bm, k_folds = 2, num_replicates = 1, num_permutations = 3, alpha = 0.25,
                                                   num_trees_final = 10, verbose = FALSE)) # reproducible with the model's seed
})

test_that("constraints are on the columns of X also when a factor takes several columns of the model matrix", {
  # up to 2.0.0 the number of a column of X was taken as that of a column of the model matrix, where factors come last
  d <- perm_constraint_data()
  X <- data.frame(f = factor(rep(c("a", "b", "c"), length.out = 120)), d$X)
  for (constraints in list(list("x1", "x2", "x3"), list(2, 3, 4))) {
    bm <- perm_constraint_model(list(X = X, y = d$y), interaction_constraints = constraints)
    expect_identical(bm$training_data_features[unlist(bm$engine_settings$interaction_groups) + 1], c("x1", "x2", "x3"))
    counts <- bartMachine:::bart_count_interactions_cpp(bm$fit$forest)[1:3, 1:3]
    expect_identical(sum(counts) - sum(diag(counts)), 0L)
  }
  # a factor stands for all its dummies
  bm <- perm_constraint_model(list(X = X, y = d$y), interaction_constraints = list(c("f", "x1")))
  expect_setequal(bm$training_data_features[bm$engine_settings$interaction_groups[[1]] + 1], c("f_a", "f_b", "f_c", "x1"))
  expect_error(perm_constraint_model(list(X = X, y = d$y), interaction_constraints = list(5)), "not one of 1")
})
