# Arguments renamed in 2.1.0: the old names are accepted, with a warning once per session, until 4.0.0

forget_warnings <- function() {
  globals <- bartMachine:::bartMachine_globals
  if (exists("WARNED_OLD_NAMES", envir = globals, inherits = FALSE)) rm("WARNED_OLD_NAMES", envir = globals)
}

test_that("every old name is the old name of an argument that exists", {
  renamed <- bartMachine:::RENAMED_ARGUMENTS
  arguments <- unlist(lapply(getNamespaceExports("bartMachine"), function(f) {
    f <- getExportedValue("bartMachine", f)
    if (is.function(f)) names(formals(f))
  }))
  expect_true(all(renamed %in% arguments))
  # but for one, which bartXViz looks for in the list of bartMachine()'s arguments
  expect_identical(intersect(names(renamed), arguments), "num_iterations_after_burn_in")
})

test_that("old names do what the new ones do and warn once", {
  forget_warnings()
  on.exit(forget_warnings())
  d <- cov_data()
  fit <- function(...) bartMachine(d$X, d$y, num_trees = 5, num_burn_in = 10, seed = 1, verbose = FALSE, ...)
  expect_warning(old <- fit(num_iterations_after_burn_in = 20), "renamed in bartMachine 2.1.0 and will be an error in 4.0.0: use \"num_samples\"")
  expect_silent(fit(num_iterations_after_burn_in = 20))
  new <- fit(num_samples = 20)
  expect_identical(old$fit$forest, new$fit$forest)
  expect_error(fit(num_iterations_after_burn_in = 20, num_samples = 20), "not both")

  same <- function(old_call, new_call) expect_equal(suppressWarnings(old_call), new_call)
  same(calc_credible_intervals(new, d$X, ci_conf = 0.8), calc_credible_intervals(new, d$X, conf_level = 0.8))
  same(calc_prediction_intervals(new, d$X, pi_conf = 0.8, num_samples_per_data_point = 50),
       calc_prediction_intervals(new, d$X, conf_level = 0.8, num_draws_per_row = 50))
  same(bart_predict_for_test_data(new, Xtest = d$X, ytest = d$y), bart_predict_for_test_data(new, d$X, d$y))
  same(investigate_var_importance(new, num_replicates_for_avg = 2, num_trees_bottleneck = 3, plot = FALSE, verbose = FALSE)$avg_var_props,
       investigate_var_importance(new, num_replicates = 2, num_trees = 3, plot = FALSE, verbose = FALSE)$avg_var_props)
  same(var_selection_by_permute(new, num_reps_for_avg = 2, num_permute_samples = 3, num_trees_for_permute = 4, alpha = 0.25, plot = FALSE, verbose = FALSE),
       var_selection_by_permute(new, num_replicates = 2, num_permutations = 3, num_trees = 4, alpha = 0.25, plot = FALSE, verbose = FALSE))
  same(cov_importance_test(new, num_permutation_samples = 3, plot = FALSE, verbose = FALSE)$pval,
       cov_importance_test(new, num_permutations = 3, plot = FALSE, verbose = FALSE)$pval)
  same(as.numeric(rmse_by_num_trees(new, tree_list = c(2, 4), holdout_pctg = 0.4, num_replicates = 2, plot = FALSE, verbose = FALSE)),
       as.numeric(rmse_by_num_trees(new, num_trees = c(2, 4), holdout_share = 0.4, num_replicates = 2, plot = FALSE, verbose = FALSE)))
  same(pd_plot(new, 1, lower_ci = 0.1, upper_ci = 0.9, verbose = FALSE)[1:5], pd_plot(new, 1, conf_level = 0.8, verbose = FALSE)[1:5])
  # through "..." and in the wrapper
  quick <- list(d$X, d$y, num_burn_in = 5, seed = 1)
  same(do.call(k_fold_cv, c(quick, num_iterations_after_burn_in = 20)), do.call(k_fold_cv, c(quick, num_samples = 20)))
  same(do.call(bartMachineCV, c(quick, num_iterations_after_burn_in = 20, num_tree_cvs = 5, k_cvs = 2))$cv_stats,
       do.call(bartMachineCV, c(quick, num_samples = 20, num_trees_cvs = 5, k_cvs = 2))$cv_stats)
})

test_that("abbreviated old names work as R completed them before", {
  forget_warnings()
  on.exit(forget_warnings())
  d <- cov_data()
  # MachineShop calls build_bart_machine() like this
  expect_warning(m <- build_bart_machine(d$X, d$y, num_trees = 5, num_burn_in = 5, num_iter = 12, verbose = FALSE), "use \"num_samples\"")
  expect_equal(m$num_iterations_after_burn_in, 12)
  expect_equal(suppressWarnings(bartMachine(d$X, d$y, num_trees = 5, num_burn_in = 5, num_iter = 12, verbose = FALSE))$num_iterations_after_burn_in, 12)
  expect_error(var_selection_by_permute(m, num_xyz = 3), "unused argument (num_xyz)", fixed = TRUE)
})

test_that("arguments that do not exist, and extra ones without a name, are errors", {
  d <- cov_data()
  m <- cov_reg_model()
  expect_error(bartMachine(d$X, d$y, num_tres = 5), "unused argument (num_tres)", fixed = TRUE)
  expect_error(calc_credible_intervals(m, d$X, confidence = 0.9), "unused argument (confidence)", fixed = TRUE)
  expect_error(k_fold_cv(d$X, d$y, nonsense = 1), "unused argument (nonsense)", fixed = TRUE)
  expect_error(rmse_by_num_trees(m, c(5, 10)), "Write its name")
  expect_error(bartMachineCV(d$X, d$y, NULL, c(5, 10)), "Write its name")
})

test_that("bartMachineArr() and predict_bartMachineArr() are gone, and say what to use instead", {
	told = "was removed in 2.4.0: use num_chains in bartMachine() instead, for example num_chains = 10."
	expect_error(bartMachineArr(), paste("bartMachineArr()", told), fixed = TRUE)
	expect_error(bartMachineArr(no_such_model, R = stop("evaluated"), no_such_argument = 1), paste("bartMachineArr()", told), fixed = TRUE)
	expect_error(predict_bartMachineArr(no_such_array, no_such_argument = 1), paste("predict_bartMachineArr()", told), fixed = TRUE)
	expect_error(predict_bartMachineArr(), "predict() of that model gives the average", fixed = TRUE)
	#arrays that an earlier version saved
	for (old in c("bartMachineArr", "bartMarchineArr")) expect_error(predict(structure(list(), class = old), data.frame(x = 1)), "num_chains", fixed = TRUE)
})
