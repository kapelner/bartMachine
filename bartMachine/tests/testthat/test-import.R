# bart_machine_import() reads models written by bart_machine_export(), of this version and of bartMachine 1.4.5, whose
# exports and own predictions are in fixtures/bartMachine_1.4.5_exports.rds (see make_bartMachine_1.4.5_exports.R there).

test_that("models exported by bartMachine 1.4.5 predict and summarise as they did there", {
  fixtures <- readRDS(test_path("fixtures", "bartMachine_1.4.5_exports.rds"))
  for (name in names(fixtures)) {
    f <- fixtures[[name]]
    m <- bart_machine_import(f$exported)
    expect_s3_class(m, "bartMachine")
    expect_identical(get_var_counts_over_chain(m, "splits"), f$splits, info = name)
    expect_identical(get_var_counts_over_chain(m, "trees"), f$trees, info = name)
    expect_equal(bartMachine:::get_tree_depths(m), f$depths, info = name)
    if (m$pred_type == "regression") {
      expect_identical(get_sigsqs(m), f$sigsqs, info = name)
    }
    expect_true(any(grepl("training data size: n = 80", capture.output(summary(m)))), info = name)
    if (name == "rf_imputation") {
      expect_error(predict(m, data.frame(x1 = NA_real_, x2 = 1)), "rebuild the model")
      next
    }
    # the draws are the same to the last bit for regression; for classification pnorm's exp may differ in the last bit
    tolerance <- if (m$pred_type == "regression") 0 else 1e-13
    expect_equal(bart_machine_get_posterior(m, f$X_new)$y_hat_posterior_samples, f$posterior, tolerance = tolerance, info = name)
    expect_equal(predict(m, f$X_new, verbose = FALSE), f$prediction, tolerance = 1e-13, info = name)
    expect_equal(unname(calc_credible_intervals(m, f$X_new)), f$intervals, tolerance = 1e-13, info = name)
  }
})

test_that("exporting and importing a model keeps what the file holds", {
  d <- cov_data()
  m <- cov_fit(d$X, d$y, seed = 1, num_chains = 2)
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  bart_machine_export(m, path)
  im <- bart_machine_import(path)
  expect_identical(predict(im, d$X), predict(m, d$X))
  expect_identical(calc_prediction_intervals(im, d$X), calc_prediction_intervals(m, d$X)) # the same seed
  expect_identical(get_sigsqs(im), get_sigsqs(m))
  expect_identical(bartMachine:::get_sigsqs_by_chain(im), bartMachine:::get_sigsqs_by_chain(m))
  expect_identical(im$y_hat_train, m$y_hat_train)
  nodes <- extract_raw_node_data(im)[[1]]
  expect_identical(nodes$splitValue, extract_raw_node_data(m)[[1]]$splitValue)
  expect_true(is.na(nodes$n_eta))
  # it can be exported again
  bart_machine_export(im, path)
  expect_identical(bart_machine_import(path)$fit$forest, im$fit$forest)
})

test_that("functions that need the training data say so for an imported model", {
  d <- cov_data()
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  bart_machine_export(cov_fit(d$X, d$y), path)
  im <- bart_machine_import(path)
  expect_error(node_prediction_training_data_indices(im), "needs the training data")
  expect_error(get_projection_weights(im), "needs the training data")
  expect_error(var_selection_by_permute(im, plot = FALSE), "needs the training data")
  expect_error(cov_importance_test(im, plot = FALSE), "needs the training data")
  expect_error(investigate_var_importance(im, plot = FALSE), "needs the training data")
  expect_error(interaction_investigator(im, plot = FALSE), "needs the training data")
  expect_error(rmse_by_num_trees(im), "needs the training data")
  expect_error(bartMachineArr(im), "needs the training data")
  expect_error(pd_plot(im, 1), "needs the training data")
  expect_error(plot_y_vs_yhat(im), "needs the training data")
  expect_error(check_assumption_error_normality(im), "needs the training data")
  expect_error(bart_machine_convergence_diagnostics(im, verbose = FALSE), "needs the training data")
  expect_s3_class(bart_machine_convergence_diagnostics(im, num_rows = 0, verbose = FALSE), "bartMachine_convergence")
  expect_error(plot_convergence_diagnostics(im), "imported model")
  expect_error(get_sigsqs(im, after_burn_in = FALSE), "imported model")
})

test_that("files that are not valid exports are refused", {
  d <- cov_data()
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  exported <- bart_machine_export(cov_fit(d$X, d$y), path)
  expect_error(bart_machine_import(list(a = 1)), "not a file written by bart_machine_export")
  changed <- exported
  changed$format_version <- 99L
  expect_error(bart_machine_import(changed), "version 99")
  changed <- exported
  changed$format_version <- 2L # version 2 needs one of its optional components, "additions" or "multiclass"
  expect_error(bart_machine_import(changed), "neither")
  changed$additions <- list(fit = list())
  changed$multiclass <- list(method = "sequential")
  expect_error(bart_machine_import(changed), "both")
  changed <- exported
  changed$trees <- NULL
  expect_error(bart_machine_import(changed), "incomplete")
  split <- which(exported$trees$nodes$split_attribute >= 0)[1]
  for (bad in list(c("left_child", 10^6), c("left_child", 0), c("split_attribute", 99))) {
    changed <- exported
    changed$trees$nodes[split, bad[1]] <- as.integer(bad[2])
    changed$trees$nodes$right_child <- ifelse(changed$trees$nodes$split_attribute < 0, -1L, changed$trees$nodes$left_child + 1L)
    expect_error(bart_machine_import(changed), "damaged")
  }
  changed <- exported
  changed$unknown_component <- 1 # to be ignored
  expect_s3_class(bart_machine_import(changed), "bartMachine")
})
