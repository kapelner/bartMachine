library(withr)

test_files <- paste0("../grid_tests/", c(
  "test-exports-basic.R",
  "test-exports-diagnostics.R",
  "test-exports-model-selection.R"
))

# A nested test_file() has its own reporter, so the suite never sees its results: a failure in there is only printed.
# This repeats each failure, error and (with options(warn = 2), never expected) warning as a failure of the suite.
expect_nested_results <- function(results, test_file) {
  is_problem <- function(r) inherits(r, c("expectation_failure", "expectation_error", "expectation_warning"))
  num_passed <- 0
  for (test in results) {
    for (r in test$results) {
      if (is_problem(r)) {
        line <- if (is.null(r$srcref)) "" else paste0(":", r$srcref[1])
        name <- if (is.null(test$test) || is.na(test$test)) "code outside of test_that()" else test$test
        fail(sprintf("%s%s: \"%s\": %s", basename(test_file), line, name, conditionMessage(r)))
      } else if (inherits(r, "expectation_success")) {
        num_passed <- num_passed + 1
      }
    }
  }
  # a file that checks nothing must not pass
  expect_gt(num_passed, 0, label = paste("the number of passed checks in", basename(test_file)))
}

run_test_for_combo <- function(combo) {
  model_num_trees <- ifelse(
    is.null(combo$num_trees),
    BART_TESTS$model_num_trees,
    combo$num_trees
  )
  model_burn_in <- ifelse(
    is.null(combo$num_burn_in),
    BART_TESTS$model_burn_in,
    combo$num_burn_in
  )
  model_iter <- ifelse(
    is.null(combo$num_iter),
    BART_TESTS$model_iter,
    combo$num_iter
  )
  env_vars <- c(
    N_TEST = as.character(combo$n),
    P_TEST = as.character(combo$p),
    N_CLASS_TEST = as.character(combo$n),
    P_CLASS_TEST = as.character(combo$p),
    MODEL_NUM_TREES = as.character(model_num_trees),
    MODEL_BURN_IN = as.character(model_burn_in),
    MODEL_ITER = as.character(model_iter)
  )
  combo_label <- sprintf("n=%s p=%s trees=%s burn_in=%s iter=%s", combo$n, combo$p, model_num_trees, model_burn_in, model_iter)
  message("Running test grid for ", combo_label)
  with_envvar(env_vars, {
    for (test_file in test_files) {
      results <- testthat::test_file(test_file)
      test_that(paste0(basename(test_file), " passes with ", combo_label), {
        expect_nested_results(results, test_file)
      })
    }
  })
}

for (combo in BART_TESTS$np_grid) {
  run_test_for_combo(combo)
}
