# The arguments and options of bartMachine 1.x that only meant something to its Java engine are accepted and ignored, with a
# warning once per session; the arguments that were removed are errors.

forget_warnings <- function() {
  assign("WARNED_IGNORED_SETTINGS", character(0), envir = bartMachine:::bartMachine_globals)
}

test_that("settings at their defaults and those that still mean something do not warn", {
  forget_warnings()
  withr::local_options(bartMachine.use_gpu = TRUE)
  d <- cov_data()
  expect_no_warning(cov_fit(d$X, d$y, use_xoshiro = FALSE, debug_log = FALSE))
  expect_no_warning(cov_fit(d$X, d$y, mem_cache_for_speed = FALSE, flush_indices_to_save_RAM = TRUE, serialize = TRUE))
})

test_that("ignored settings warn once per session and change nothing", {
  d <- cov_data()
  plain <- cov_fit(d$X, d$y, seed = 1)
  for (setting in c("use_xoshiro", "debug_log")) {
    forget_warnings()
    args <- setNames(list(d$X, d$y, 1, TRUE), c("X", "y", "seed", setting))
    expect_warning(m <- do.call(cov_fit, args), paste0("\"", setting, " = TRUE\" is ignored since bartMachine 2.0.0"), fixed = TRUE)
    expect_identical(m$fit$forest, plain$fit$forest)
    expect_no_warning(do.call(cov_fit, args))
  }
  forget_warnings()
  withr::local_options(bartMachine.use_gpu = FALSE)
  expect_warning(cov_fit(d$X, d$y), "The option \"bartMachine.use_gpu\" is ignored", fixed = TRUE)
  expect_no_warning(cov_fit(d$X, d$y))
})

test_that("bartMachineCV warns about an ignored setting only once", {
  forget_warnings()
  d <- cov_data()
  msgs <- capture_warnings(bartMachineCV(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2,
                                         num_burn_in = 5, num_iterations_after_burn_in = 5, use_xoshiro = TRUE))
  expect_length(msgs, 1)
})

test_that("the arguments removed in 2.0.0 are errors", {
  d <- cov_data()
  expect_error(cov_fit(d$X, d$y, num_rand_samps_in_library = 1000), "unused argument")
  expect_error(cov_fit(d$X, d$y, replace_missing_data_with_x_j_bar = TRUE), "unused argument")
  expect_error(cov_fit(d$X, d$y, impute_missingness_with_rf_impute = TRUE), "unused argument")
})

test_that("a prior on sigma^2 that cannot be computed is an error that names nu and q", {
  d <- cov_data()
  expect_error(cov_fit(d$X, d$y, nu = 0.001, q = 0.999), "cannot compute the sigsq prior from nu = 0.001 and q = 0.999")
  # small but usable
  expect_s3_class(cov_fit(d$X, d$y, nu = 0.2), "bartMachine")
})
