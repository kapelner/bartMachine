# soft_splits = TRUE, a prototype for regression. The sampler itself is tested in cpp_tests/test_soft.cpp and calibration/soft_splits/exact_check.R

soft_data <- function(n = 150) {
  set.seed(4)
  X <- data.frame(x1 = runif(n), x2 = runif(n), g = factor(sample(c("a", "b", "c"), n, TRUE)))
  list(X = X, y = sin(6 * X$x1) + 2 * X$x2 + (X$g == "b") + rnorm(n, sd = 0.2))
}
soft_fit <- function(d, ...) bartMachine(d$X, d$y, num_trees = 15, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 3, soft_splits = TRUE, verbose = FALSE, ...)

test_that("a soft model predicts, with intervals, and prints", {
  d <- soft_data()
  m <- soft_fit(d)
  expect_true(m$soft_splits)
  new_data <- d$X[1:20, ]
  post <- bart_machine_get_posterior(m, new_data)
  expect_equal(dim(post$y_hat_posterior_samples), c(20L, 100L))
  expect_equal(predict(m, new_data), rowMeans(post$y_hat_posterior_samples), tolerance = 1e-10)
  expect_equal(m$y_hat_train[1:20], predict(m, new_data), tolerance = 1e-10)
  expect_gt(m$PseudoRsq, 0.8)
  ci <- calc_credible_intervals(m, new_data)
  expect_equal(unname(ci), unname(t(apply(post$y_hat_posterior_samples, 1, quantile, c(0.025, 0.975)))), tolerance = 1e-8)
  pi <- calc_prediction_intervals(m, new_data)
  expect_true(all(pi[, 1] < ci[, 1] & pi[, 2] > ci[, 2]))
  simulated <- calc_prediction_intervals(m, new_data, num_draws_per_row = 20000)
  expect_equal(unname(simulated), unname(pi), tolerance = 0.05)
  expect_equal(bart_predict_for_test_data(m, new_data, d$y[1:20], verbose = FALSE)$y_hat, predict(m, new_data))
  expect_length(get_sigsqs(m), 100)
  expect_output(print(m), "Soft splits ON")
  expect_output(summary(m), "Soft splits ON")
  # it can be saved as any R object
  file <- tempfile(fileext = ".rds")
  saveRDS(m, file)
  expect_identical(predict(readRDS(file), new_data), predict(m, new_data))
})

test_that("a soft model depends on its seed and not on the number of cores", {
  d <- soft_data()
  cores <- bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
  set_bart_machine_num_cores(1, verbose = FALSE)
  one <- soft_fit(d, sample_k = TRUE)
  set_bart_machine_num_cores(2, verbose = FALSE)
  two <- soft_fit(d, sample_k = TRUE)
  expect_identical(one$fit$forest, two$fit$forest)
  expect_identical(one$fit$sigsqs, two$fit$sigsqs)
  expect_identical(predict(one, d$X), predict(two, d$X))
  expect_false(is.null(one$fit$ks))
})

test_that("soft_splits = FALSE is the default and changes nothing", {
  d <- soft_data()
  fit <- function(...) bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 20, num_samples = 30, num_chains = 1, seed = 3, verbose = FALSE, ...)
  a <- fit()
  b <- fit(soft_splits = FALSE)
  expect_null(a$soft_splits)
  expect_identical(a$fit$forest, b$fit$forest)
})

test_that("what soft splits do not support stops with an error that says so", {
  d <- soft_data(60)
  fails <- function(...) expect_error(bartMachine(d$X, ..., soft_splits = TRUE, verbose = FALSE), "soft_splits = TRUE is a prototype that does not support")
  fails(factor(d$y > 1))
  fails(cut(d$y, 3))
  fails(cut(d$y, 3, ordered_result = TRUE))
  fails(d$y, use_missing_data = TRUE)
  fails(d$y, use_missing_data = TRUE, missing_indicators = TRUE)
  fails(d$y, interaction_constraints = list(c("x1", "x2")))
  fails(d$y, num_cuts = 20)
  fails(d$y, change_any_node = TRUE)
  fails(d$y, dispersed_starts = TRUE)
  fails(d$y, num_warm_start = 2)
  fails(d$y, linear_covariates = "x1")
  fails(d$y, random_intercepts = "g")
  fails(d$y, censored = d$y > 2)
  fails(d$y, heteroskedastic = TRUE)
  fails(d$y - min(d$y) + 1, response_transform = "log")
  fails(d$y, quantile = 0.5)
  fails(d$y, nonparametric_errors = TRUE)
  fails(d$y, error_prior = list(nu = 5))
  fails(d$y, keep_leaf_y_avg = TRUE)
  fails(d$y, print_tree_illustrations = TRUE)
  expect_error(k_fold_cv(d$X, d$y, k_folds = 3, soft_splits = TRUE, verbose = FALSE), "does not support cross-validation")
  expect_error(bartMachineCV(d$X, d$y, k_folds = 3, soft_splits = TRUE, verbose = FALSE), "does not support cross-validation")
  with_na <- d$X
  with_na$x1[3] <- NA
  expect_error(bartMachine(with_na, d$y, soft_splits = TRUE, verbose = FALSE), "missing data")
  expect_error(bart_machine_causal(d$X[, 1:2], rep(0:1, 30), d$y, soft_splits = TRUE), "Unknown argument")
})

test_that("every other function that takes a model stops for a soft one", {
  d <- soft_data(60)
  m <- soft_fit(d)
  message <- "does not support models with soft_splits = TRUE"
  file <- tempfile()
  calls <- list(
    function() bart_machine_export(m, file), function() bart_machine_save(m, file), function() bartMachineArr(m, R = 2),
    function() get_var_counts_over_chain(m), function() get_var_props_over_chain(m), function() investigate_var_importance(m, num_replicates = 1, plot = FALSE),
    function() interaction_investigator(m, num_replicates = 1, plot = FALSE), function() var_selection_by_permute(m, num_reps_for_avg = 1),
    function() cov_importance_test(m, "x1", num_permutations = 1), function() linearity_test(X = d$X[, 1:2], y = d$y, soft_splits = TRUE, num_permutations = 1, plot = FALSE, verbose = FALSE), function() pd_plot(m, "x1"),
    function() plot_y_vs_yhat(m), function() plot_convergence_diagnostics(m), function() bart_machine_convergence_diagnostics(m),
    function() check_assumption_error_normality(m), function() check_assumption_homoskedasticity(m), function() check_assumption_independence(m),
    function() extract_raw_node_data(m), function() get_projection_weights(m), function() node_prediction_training_data_indices(m), function() rmse_by_num_trees(m, num_trees = 5, num_replicates = 1),
    function() bart_machine_get_sd_posterior(m, d$X), function() get_linear_part(m), function() get_cutpoints(m), function() bart_machine_upgrade(m),
    function() get_error_density(m), function() generics::tidy(m), function() generics::glance(m))
  for (call in calls) {
    said <- tryCatch({ suppressWarnings(utils::capture.output(call())); "no error" }, error = conditionMessage)
    expect_true(grepl(message, said, fixed = TRUE), label = paste(deparse(body(call)), collapse = " "), info = said)
  }
})

test_that("summary() of a soft model gives the held-out errors of its predictions", {
  d <- soft_data(60)
  m <- soft_fit(d)
  expect_output(s <- summary(m, new_data = d$X[1:20, ], new_y = d$y[1:20]))
  expect_equal(s$held_out_rmse, sqrt(mean((predict(m, d$X[1:20, ]) - d$y[1:20])^2)))
  ends <- calc_prediction_intervals(m, d$X[1:20, ])
  expect_equal(s$held_out_coverage, mean(d$y[1:20] >= ends[, 1] & d$y[1:20] <= ends[, 2]))
})
