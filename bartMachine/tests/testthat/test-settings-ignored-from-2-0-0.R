# Settings that bartMachine >= 2.0 ignores (use_xoshiro, the bartMachine.use_gpu option) or removes (the imputation
# arguments) warn once per session when set to a value other than their default; the models the package builds
# internally do not warn.

# the other test files must not see the imputation warnings that these tests make shown again
withr::defer(mark_imputation_deprecations_warned(), teardown_env())

forget_2_0_0_warnings <- function() {
  assign("WARNED_IGNORED_FROM_2_0_0", character(0), envir = bartMachine:::bartMachine_globals)
}

# the messages of all warnings raised by expr (muffled, so options(warn = 2) does not turn them into errors)
warnings_of <- function(expr) {
  msgs <- character(0)
  withCallingHandlers(expr, warning = function(w) {
    msgs <<- c(msgs, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  msgs
}

test_that("no warning about bartMachine >= 2.0 at the default settings", {
  forget_2_0_0_warnings()
  d <- cov_data()
  expect_no_warning(cov_fit(d$X, d$y))
  expect_no_warning(cov_fit(d$X, d$y, use_xoshiro = FALSE))
  # options set to their default value do not warn either, nor do the settings bartMachine >= 2.0 keeps
  old <- options(bartMachine.use_gpu = TRUE)
  on.exit(options(old), add = TRUE)
  expect_no_warning(cov_fit(d$X, d$y, mem_cache_for_speed = FALSE, flush_indices_to_save_RAM = FALSE, serialize = TRUE))
  expect_no_warning(k_fold_cv(d$X, d$y, k_folds = 2, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 5))
  expect_no_warning(cov_fit(d$X, d$y, replace_missing_data_with_x_j_bar = FALSE, impute_missingness_with_rf_impute = FALSE))
  expect_length(get("WARNED_IGNORED_FROM_2_0_0", envir = bartMachine:::bartMachine_globals), 0)
})

test_that("use_xoshiro = TRUE warns that bartMachine >= 2.0 ignores it, once per session, and still works", {
  forget_2_0_0_warnings()
  d <- cov_data()
  expect_warning(m <- cov_fit(d$X, d$y, use_xoshiro = TRUE, seed = 1), "\"use_xoshiro = TRUE\" will be ignored by bartMachine >= 2.0", fixed = TRUE)
  expect_true(m$use_xoshiro)
  expect_no_warning(m2 <- cov_fit(d$X, d$y, use_xoshiro = TRUE, seed = 1))
  expect_no_warning(build_bart_machine(d$X, d$y, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 5,
                                       use_xoshiro = TRUE, verbose = FALSE))
  # the generator is still used: a different draw from the Mersenne Twister model with the same seed
  m_mt <- cov_fit(d$X, d$y, seed = 1)
  expect_identical(get_sigsqs(m), get_sigsqs(m2))
  expect_false(identical(get_sigsqs(m), get_sigsqs(m_mt)))
})

test_that("the bartMachine.use_gpu option set to FALSE warns that bartMachine >= 2.0 ignores it, once per session", {
  forget_2_0_0_warnings()
  old <- options(bartMachine.use_gpu = FALSE)
  on.exit(options(old), add = TRUE)
  d <- cov_data()
  expect_warning(cov_fit(d$X, d$y), "The option \"bartMachine.use_gpu\" will be ignored by bartMachine >= 2.0", fixed = TRUE)
  expect_no_warning(cov_fit(d$X, d$y))
})

test_that("both settings warn once each, also from bartMachineCV and k_fold_cv", {
  forget_2_0_0_warnings()
  old <- options(bartMachine.use_gpu = FALSE)
  on.exit(options(old), add = TRUE)
  d <- cov_data()
  msgs <- warnings_of(bartMachineCV(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2,
                                    num_burn_in = 5, num_iterations_after_burn_in = 5, use_xoshiro = TRUE))
  expect_equal(sum(grepl("use_xoshiro", msgs, fixed = TRUE)), 1L)
  expect_equal(sum(grepl("bartMachine.use_gpu", msgs, fixed = TRUE)), 1L)
  # k_fold_cv for classification builds every fold with build_bart_machine; it warns once, at the call
  forget_2_0_0_warnings()
  dc <- cov_data(classification = TRUE)
  msgs <- warnings_of(k_fold_cv(dc$X, dc$y, k_folds = 3, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 5,
                                use_xoshiro = TRUE))
  expect_equal(sum(grepl("use_xoshiro", msgs, fixed = TRUE)), 1L)
  expect_equal(sum(grepl("bartMachine.use_gpu", msgs, fixed = TRUE)), 1L)
})

test_that("models the package builds from a model do not warn about its settings", {
  forget_2_0_0_warnings()
  old <- options(bartMachine.use_gpu = FALSE)
  on.exit(options(old), add = TRUE)
  d <- cov_data()
  expect_length(warnings_of(m <- cov_fit(d$X, d$y, use_xoshiro = TRUE, seed = 1)), 2L)
  # forget the warnings, so any build that is not internal would warn again
  forget_2_0_0_warnings()
  expect_no_warning(dup <- bartMachine:::bart_machine_duplicate(m))
  expect_true(dup$use_xoshiro)
  expect_no_warning(cov_importance_test(m, num_permutation_samples = 2, plot = FALSE, verbose = FALSE))
  expect_no_warning(bartMachineArr(m, R = 2))
  expect_no_warning(invisible(capture.output(
    var_selection_by_permute(m, num_reps_for_avg = 2, num_permute_samples = 2, num_trees_for_permute = 5, plot = FALSE)
  )))
  # nothing was recorded as warned, so the user's own next build still warns
  expect_length(get("WARNED_IGNORED_FROM_2_0_0", envir = bartMachine:::bartMachine_globals), 0)
  expect_false(isTRUE(get0("INTERNAL_BUILD", envir = bartMachine:::bartMachine_globals, inherits = FALSE)))
  expect_length(warnings_of(cov_fit(d$X, d$y, use_xoshiro = TRUE)), 2L)
})

test_that("bartMachineCV's fold models use the generator of use_xoshiro, as the final model does", {
  forget_2_0_0_warnings()
  d <- cov_data(n = 60)
  folds <- rep(1:3, length.out = 60)
  cv_args <- list(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), folds_vec = folds,
                  num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 4, verbose = FALSE)
  kf_args <- list(d$X, d$y, k_folds = 3, folds_vec = folds, num_trees = 5, k = 2, nu = 3, q = 0.9,
                  num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 4)
  # one warning about use_xoshiro in all (the fold models and the final model do not add any)
  msgs <- warnings_of(cv_x <- do.call(bartMachineCV, c(cv_args, use_xoshiro = TRUE)))
  expect_equal(sum(grepl("use_xoshiro", msgs, fixed = TRUE)), 1L)
  expect_true(cv_x$use_xoshiro)
  rmse_x <- suppressWarnings(do.call(k_fold_cv, c(kf_args, use_xoshiro = TRUE)))$rmse
  rmse_mt <- do.call(k_fold_cv, kf_args)$rmse
  expect_false(identical(rmse_x, rmse_mt))
  expect_identical(unname(cv_x$cv_stats[1, "oos_error"]), rmse_x)
  cv_mt <- do.call(bartMachineCV, cv_args)
  expect_identical(unname(cv_mt$cv_stats[1, "oos_error"]), rmse_mt)
})

test_that("replace_missing_data_with_x_j_bar = TRUE warns that bartMachine >= 2.0 removes it, once per session, and still works", {
  forget_2_0_0_warnings()
  d <- cov_data()
  X <- d$X
  X[1:5, 1] <- NA
  expect_warning(m <- cov_fit(X, d$y, replace_missing_data_with_x_j_bar = TRUE),
                 "\"replace_missing_data_with_x_j_bar = TRUE\" is deprecated and will be removed in bartMachine >= 2.0", fixed = TRUE)
  expect_true(m$replace_missing_data_with_x_j_bar)
  expect_false(anyNA(m$X))
  expect_no_warning(cov_fit(X, d$y, replace_missing_data_with_x_j_bar = TRUE))
  # internal builds from the model do not warn again
  forget_2_0_0_warnings()
  expect_no_warning(bartMachine:::bart_machine_duplicate(m))
})

test_that("impute_missingness_with_rf_impute = TRUE warns that bartMachine >= 2.0 removes it, once per session, also from bartMachineCV", {
  skip_if_not_installed("randomForest")
  skip_if_not_installed("missForest")
  forget_2_0_0_warnings()
  d <- cov_data()
  X <- d$X
  X[1:5, 1] <- NA
  expect_warning(m <- cov_fit(X, d$y, use_missing_data = TRUE, impute_missingness_with_rf_impute = TRUE),
                 "\"impute_missingness_with_rf_impute = TRUE\" is deprecated and will be removed in bartMachine >= 2.0", fixed = TRUE)
  expect_true(paste0(colnames(X)[1], "_imp") %in% m$training_data_features)
  expect_length(predict(m, X[1:3, ]), 3)
  forget_2_0_0_warnings()
  msgs <- warnings_of(bartMachineCV(X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2,
                                    num_burn_in = 5, num_iterations_after_burn_in = 5, use_missing_data = TRUE,
                                    impute_missingness_with_rf_impute = TRUE, verbose = FALSE))
  expect_equal(sum(grepl("impute_missingness_with_rf_impute", msgs, fixed = TRUE)), 1L)
})

test_that("randomForest and missForest stay in Imports before bartMachine 2.0, called with ::", {
  desc <- utils::packageDescription("bartMachine")
  expect_true(grepl("randomForest", desc$Imports) && grepl("missForest", desc$Imports))
  #not attached to the namespace whole, so their exports (combine, margin, ...) cannot mask anything
  expect_false(any(c("randomForest", "missForest") %in% names(getNamespaceImports("bartMachine"))))
})
