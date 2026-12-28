# Prediction helpers, summaries, node utilities, preprocessing and package start-up messages.

# ---- predictions -----------------------------------------------------------------------------------------------

test_that("predict returns class labels, honouring a custom threshold", {
  mc <- cov_class_model()
  d <- cov_data(classification = TRUE)
  probs <- predict(mc, d$X, type = "prob", verbose = FALSE)
  labels <- predict(mc, d$X, type = "class", verbose = FALSE)
  expect_s3_class(labels, "factor")
  expect_equal(levels(labels), mc$y_levels)
  expect_equal(as.character(labels), ifelse(probs > 0.5, mc$y_levels[1], mc$y_levels[2]))

  all_target <- predict(mc, d$X, type = "class", prob_rule_class = 0, verbose = FALSE)
  expect_true(all(all_target == mc$y_levels[1]))
  none_target <- predict(mc, d$X, type = "class", prob_rule_class = 1, verbose = FALSE)
  expect_true(all(none_target == mc$y_levels[2]))
})

test_that("probability predictions announce the target level when verbose", {
  mc <- cov_class_model()
  d <- cov_data(classification = TRUE)
  out <- capture.output(invisible(predict(mc, d$X, type = "prob", verbose = TRUE)))
  expect_match(out, "is considered the target level")
})

test_that("predict rejects rows that are entirely missing", {
  m <- cov_reg_model()
  d <- cov_data()
  bad <- d$X[1:2, ]
  bad[] <- NA
  suppressWarnings(
    expect_error(predict(m, bad, verbose = FALSE), "new_data has no rows")
  )
})

test_that("rows with missing values are dropped with a warning when the model cannot handle them", {
  m <- cov_reg_model()
  d <- cov_data()
  X_new <- d$X[1:5, ]
  X_new[2, 1] <- NA
  expect_warning(pred <- predict(m, X_new, verbose = FALSE), "rows omitted due to missing data")
  expect_length(pred, 4)
})

test_that("bart_predict_for_test_data scores classification models", {
  mc <- cov_class_model()
  d <- cov_data(classification = TRUE)
  res <- bart_predict_for_test_data(mc, d$X, d$y, verbose = FALSE)
  expect_equal(dim(res$confusion_matrix), c(3, 3))
  expect_equal(sum(res$confusion_matrix[1:2, 1:2]), nrow(d$X))
  expect_length(res$p_hat, nrow(d$X))
  expect_equal(rownames(res$confusion_matrix)[3], "use errors")

  strict <- bart_predict_for_test_data(mc, d$X, d$y, prob_rule_class = 1, verbose = FALSE)
  expect_true(all(strict$y_hat == mc$y_levels[2]))
})

test_that("bart_predict_for_test_data checks the classification response", {
  mc <- cov_class_model()
  d <- cov_data(classification = TRUE)
  expect_error(bart_predict_for_test_data(mc, d$X, as.character(d$y), verbose = FALSE), "new_y must be a factor")
  extra <- factor(as.character(d$y), levels = c(levels(d$y), "maybe"))
  extra[1] <- "maybe"
  expect_error(bart_predict_for_test_data(mc, d$X, extra, verbose = FALSE), "levels the model was not trained on")
})

test_that("prediction intervals are not available for classification", {
  mc <- cov_class_model()
  d <- cov_data(classification = TRUE)
  expect_error(calc_prediction_intervals(mc, d$X[1:3, ]), "Prediction intervals are for regression")
})

test_that("a model without fitted trees fails with a helpful message", {
  m <- cov_reg_model()
  d <- cov_data()
  m["fit"] <- list(NULL)
  expect_error(predict(m, d$X, verbose = FALSE), "holds no fitted trees")
  expect_error(get_sigsqs(m, verbose = FALSE), "holds no fitted trees")
  # a model saved by bartMachine 1.x holds a reference to a Java object
  m$java_bart_machine <- "a Java reference"
  expect_error(predict(m, d$X, verbose = FALSE), "bart_machine_import")
  expect_error(summary(m), "bart_machine_import")
})

# ---- preprocessing -------------------------------------------------------------------------------------------

test_that("prediction fills in dummies for factor columns that are absent from new data", {
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b"), n, replace = TRUE)))
  y <- X$x1 + (X$f == "a") + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y)
  pred <- predict(m, data.frame(x1 = c(0.1, 0.9)), verbose = FALSE)
  expect_length(pred, 2)
  expect_true(all(is.finite(pred)))
})



test_that("dummify_data expands characters and factors", {
  df <- data.frame(x = c(1, 2, 3), ch = c("a", "b", "a"), stringsAsFactors = FALSE)
  out <- dummify_data(df)
  expect_true(all(c("ch_a", "ch_b") %in% names(out)))
  expect_equal(out$ch_a, c(1, 0, 1))
})

# ---- summaries ---------------------------------------------------------------------------------------------

test_that("summary describes missing-data and interaction-constrained models", {
  d <- cov_data()
  X <- d$X
  X[1:3, 1] <- NA
  m <- cov_fit(X, d$y, use_missing_data = TRUE, interaction_constraints = list(c(1, 2)))
  out <- capture.output(summary(m))
  expect_true(any(grepl("Missing data feature ON", out)))
  expect_true(any(grepl("covariate interactivity constraints = 1", out)))
})

test_that("summary reports long build times in minutes", {
  m <- cov_reg_model()
  m$time_to_build <- as.difftime(150, units = "secs")
  out <- capture.output(summary(m))
  expect_true(any(grepl("built in 2.5 mins", out)))
})

test_that("summary of a model without in-sample fits says so", {
  m <- cov_reg_model(run_in_sample = FALSE)
  out <- capture.output(summary(m))
  expect_true(any(grepl("no in-sample information available", out)))

  mc <- cov_class_model(run_in_sample = FALSE)
  out_c <- capture.output(summary(mc))
  expect_true(any(grepl("no in-sample information available", out_c)))
})

test_that("summary of a classification model prints its confusion matrix", {
  mc <- cov_class_model()
  out <- capture.output(res <- summary(mc))
  expect_true(any(grepl("for classification", out)))
  expect_true(any(grepl("confusion matrix", out)))
  expect_type(res, "list")                                   #the printed numbers (2.3.0; before, the model)
  expect_identical(res$confusion_matrix, mc$confusion_matrix)
  expect_identical(res$misclassification_error, mc$misclassification_error)
  expect_identical(res$pred_type, "classification")
  expect_silent(summary(mc, verbose = FALSE))
})

# ---- initialisation ----------------------------------------------------------------------------------------

test_that("set_bart_machine_num_cores reports the new setting", {
  old <- bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(old, verbose = FALSE), add = TRUE)
  out <- capture.output(set_bart_machine_num_cores(2, verbose = TRUE))
  expect_match(out, if (bart_machine_build_info()$openmp) "bartMachine now using 2 cores" else "compiled without OpenMP and uses one core")
  expect_equal(bart_machine_num_cores(), 2)
})

# ---- node utilities ----------------------------------------------------------------------------------------


test_that("extract_raw_node_data rejects out-of-range Gibbs samples", {
  m <- cov_reg_model()
  expect_error(extract_raw_node_data(m, g = m$num_iterations_after_burn_in + 1), "gibbs sample number")
  expect_error(extract_raw_node_data(m, g = 0))
  nodes <- extract_raw_node_data(m, g = m$num_iterations_after_burn_in)
  expect_length(nodes, m$num_trees)
})

# ---- start-up message ----------------------------------------------------------------------------------------

test_that(".onAttach says which version is loaded", {
  expect_message(bartMachine:::.onAttach(NULL, "bartMachine"), paste0("Welcome to bartMachine v", packageVersion("bartMachine")), fixed = TRUE)
})
