# The models that var_selection_by_permute (and so var_selection_by_permute_cv) and cov_importance_test build on the
# model's data (permuted or not) have the model's interaction constraints. For regression they are built in Java
# (runVarImportancePermutations, runCovariateImportancePermutations) with one chain; otherwise (classification, or a
# regression cov_importance_test of a factor) by bart_machine_duplicate. Before 1.4.5 all of them dropped the
# constraints.

perm_constraint_data <- function(n = 120) {
  set.seed(11)
  X <- data.frame(x1 = runif(n, -1, 1), x2 = runif(n, -1, 1), x3 = runif(n, -1, 1))
  # all of the signal is the interaction of x1 and x2
  list(X = X, y = 4 * X$x1 * X$x2 + rnorm(n, 0, 0.1))
}

perm_constraint_model <- function(d, y = d$y, ...) {
  build_bart_machine(d$X, y, num_trees = 20, num_burn_in = 100, num_iterations_after_burn_in = 100, seed = 5,
                     verbose = FALSE, ...)
}

interaction_count_x1_x2 <- function(bart_machine) {
  counts <- rJava::.jcall(bart_machine$java_bart_machine, "[[I", "getInteractionCounts", simplify = TRUE)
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
  free_test <- cov_importance_test(free, covariates = 3, num_permutation_samples = 4, plot = FALSE, verbose = FALSE)
  test <- cov_importance_test(constrained, covariates = 3, num_permutation_samples = 4, plot = FALSE, verbose = FALSE)
  expect_gt(min(free_test$permutation_samples_of_error), 0.9)
  expect_lt(max(test$permutation_samples_of_error), 0.6)
})

test_that("var_selection_by_permute's regression models have the model's interaction constraints", {
  d <- perm_constraint_data()
  # the builds start from the data, settings and seed of the model, so without the constraints they would be the same
  # for both models
  free <- var_selection_by_permute(perm_constraint_model(d), num_reps_for_avg = 2, num_permute_samples = 3,
                                   plot = FALSE, verbose = FALSE)
  constrained <- var_selection_by_permute(perm_constraint_model(d, interaction_constraints = list(1, 2, 3)),
                                          num_reps_for_avg = 2, num_permute_samples = 3, plot = FALSE, verbose = FALSE)
  expect_false(identical(free$var_true_props_avg, constrained$var_true_props_avg))
  expect_false(identical(free$permute_mat, constrained$permute_mat))
  # with no constraints the result is reproducible with the seed
  expect_identical(var_selection_by_permute(perm_constraint_model(d), num_reps_for_avg = 2, num_permute_samples = 3,
                                            plot = FALSE, verbose = FALSE), free)
})

test_that("bart_machine_duplicate keeps the interaction constraints (the models of classification permutations)", {
  d <- perm_constraint_data()
  yc <- factor(ifelse(d$y > 0, "pos", "neg"))
  bm <- perm_constraint_model(d, y = yc, interaction_constraints = list(1, 2, 3))
  dup <- bartMachine:::bart_machine_duplicate(bm)
  expect_identical(dup$interaction_constraints, bm$interaction_constraints)
  expect_identical(interaction_count_x1_x2(bm), 0L)
  expect_identical(interaction_count_x1_x2(dup), 0L)
  # a duplicate of a model with no constraints has none, and splits on x1 and x2 in the same trees
  free_dup <- bartMachine:::bart_machine_duplicate(perm_constraint_model(d, y = yc))
  expect_null(free_dup$interaction_constraints)
  expect_gt(interaction_count_x1_x2(free_dup), 0L)
  # the classification permutation tests run with the constraints
  test <- cov_importance_test(bm, covariates = "x3", num_permutation_samples = 2, plot = FALSE, verbose = FALSE)
  expect_length(test$permutation_samples_of_error, 2)
})

test_that("the permutation models built in R have one chain per core, whatever the model's number of chains", {
  d <- perm_constraint_data(n = 60)
  yc <- factor(ifelse(d$y > 0, "pos", "neg"))
  set_two <- perm_constraint_model(d, y = yc, num_chains = 2)
  expect_identical(bartMachine:::permutation_refit_num_chains(set_two), NA)
  refit <- bartMachine:::bart_machine_duplicate(set_two, num_chains = bartMachine:::permutation_refit_num_chains(set_two))
  expect_true(refit$chains_follow_cores)
  # a duplicate otherwise keeps the number of chains set
  expect_equal(bartMachine:::bart_machine_duplicate(set_two)$num_chains, 2)
  expect_false(bartMachine:::bart_machine_duplicate(set_two)$chains_follow_cores)
  # with the number of chains not set, the same
  unset <- perm_constraint_model(d, y = yc)
  expect_true(bartMachine:::bart_machine_duplicate(unset, num_chains = bartMachine:::permutation_refit_num_chains(unset))$chains_follow_cores)
})

test_that("the constraints of a duplicate on fewer columns follow their variables by name", {
  d <- perm_constraint_data(n = 60)
  bm <- perm_constraint_model(d, interaction_constraints = list(c(1, 2), 3))
  dup_constraints <- function(cols) bartMachine:::duplicate_interaction_constraints(bm, d$X[, cols, drop = FALSE])
  expect_identical(dup_constraints(c("x1", "x2", "x3")), list(c(1L, 2L), 3L))
  # x2 is dropped from its constraint and x1, x3 move to their columns
  expect_identical(dup_constraints(c("x3", "x1")), list(2L, 1L))
  # a constraint with no variable left is dropped
  expect_identical(dup_constraints("x2"), list(1L))
  expect_null(bartMachine:::duplicate_interaction_constraints(perm_constraint_model(d), d$X[, "x2", drop = FALSE]))
  # var_selection_by_permute_cv builds its models of the selected variables with the remaining constraints
  set.seed(3)
  cv <- var_selection_by_permute_cv(bm, k_folds = 2, num_reps_for_avg = 1, num_permute_samples = 3,
                                    num_trees_pred_cv = 10, verbose = FALSE)
  expect_true(all(cv$important_vars_cv %in% names(d$X)))
})
