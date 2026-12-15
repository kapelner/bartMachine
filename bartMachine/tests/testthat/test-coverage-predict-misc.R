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
    expect_error(predict(m, bad, verbose = FALSE), "No rows to predict")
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
  expect_error(bart_predict_for_test_data(mc, d$X, as.character(d$y), verbose = FALSE), "ytest must be a factor")
  extra <- factor(as.character(d$y), levels = c(levels(d$y), "maybe"))
  extra[1] <- "maybe"
  expect_error(bart_predict_for_test_data(mc, d$X, extra, verbose = FALSE), "New factor level")
})

test_that("prediction intervals are not available for classification", {
  mc <- cov_class_model()
  d <- cov_data(classification = TRUE)
  expect_error(calc_prediction_intervals(mc, d$X[1:3, ]), "not possible for classification")
})

test_that("an unserialized model that lost its Java object fails with a helpful message", {
  m <- cov_reg_model()
  d <- cov_data()
  m$java_bart_machine <- rJava::.jnull("bartMachine/bartMachineRegressionMultThread")
  expect_error(predict(m, d$X, verbose = FALSE), "was not serialized")
  expect_error(get_sigsqs(m, verbose = FALSE), "was not serialized")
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

test_that("prediction on a model that imputes with rf uses the training data to impute", {
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(matrix(runif(n * 2), ncol = 2))
  X[1:5, 1] <- NA
  y <- ifelse(is.na(X[, 1]), 0.5, X[, 1]) + X[, 2] + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y, use_missing_data = TRUE, impute_missingness_with_rf_impute = TRUE)
  new <- data.frame(X1 = c(0.3, NA), X2 = c(0.4, 0.6))
  # the rf imputations for every predictor are appended, but only X1 had missingness in training
  pred <- suppressWarnings(predict(m, new, verbose = FALSE))
  expect_length(pred, 2)
  expect_true(all(is.finite(pred)))
})

test_that("is.missing flags NA and NaN", {
  expect_true(bartMachine:::is.missing(NA))
  expect_true(bartMachine:::is.missing(NaN))
  expect_false(bartMachine:::is.missing(1))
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
  expect_identical(res, mc)
  expect_silent(summary(mc, verbose = FALSE))
})

# ---- initialisation ----------------------------------------------------------------------------------------

test_that("set_bart_machine_num_cores reports the new setting", {
  old <- bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(old, verbose = FALSE), add = TRUE)
  out <- capture.output(set_bart_machine_num_cores(2, verbose = TRUE))
  expect_match(out, "bartMachine now using 2 cores")
  expect_equal(bart_machine_num_cores(), 2)
})

# ---- node utilities ----------------------------------------------------------------------------------------

test_that("node utilities need the training indices to have been kept", {
  m <- cov_reg_model() # flush_indices_to_save_RAM defaults to TRUE
  expect_error(node_prediction_training_data_indices(m), "flush_indices_to_save_RAM")
  expect_error(get_projection_weights(m), "flush_indices_to_save_RAM")
})

test_that("extract_raw_node_data rejects out-of-range Gibbs samples", {
  m <- cov_reg_model()
  expect_error(extract_raw_node_data(m, g = m$num_iterations_after_burn_in + 1), "gibbs sample number")
  expect_error(extract_raw_node_data(m, g = 0))
  nodes <- extract_raw_node_data(m, g = m$num_iterations_after_burn_in)
  expect_length(nodes, m$num_trees)
})

# ---- start-up messages ---------------------------------------------------------------------------------------

test_that("Java feature versions are parsed from every runtime string format", {
  parse <- bartMachine:::java_feature_version_from_runtime
  expect_equal(parse("1.8.0_402-b06"), 8L)
  expect_equal(parse("21.0.1+12-LTS"), 21L)
  expect_equal(parse("17"), 17L)
  expect_equal(parse("25-ea"), 25L)
  expect_true(is.na(parse("1.x")))
  expect_true(is.na(parse("unknown")))
  expect_true(is.na(parse("")))
  expect_true(is.na(parse(NA_character_)))
})

# .onAttach talks to the JVM through rJava's .jcall; swap in a stub so each start-up warning can be provoked
attach_with <- function(java_version = "21.0.1+12", agent_active = "true", java_parameters = NULL) {
  fake_jcall <- function(obj, returnSig = "V", method, ...) {
    if (identical(method, "maxMemory")) {
      return(32e9)
    }
    prop <- list(...)[[1]]
    if (identical(prop, "java.runtime.version")) {
      if (identical(java_version, "ERROR")) stop("no JVM") else java_version
    } else {
      agent_active
    }
  }
  testthat::local_mocked_bindings(.jcall = fake_jcall, .package = "bartMachine")
  withr::local_options(java.parameters = java_parameters)
  bartMachine:::.onAttach(NULL, "bartMachine")
}

vector_flag <- "--add-modules=jdk.incubator.vector"

test_that(".onAttach greets users with the memory available", {
  expect_message(attach_with(java_parameters = vector_flag), "Welcome to bartMachine")
})

test_that(".onAttach complains when the Java version is too old or unknown", {
  expect_message(attach_with(java_version = "17.0.2", java_parameters = vector_flag), "Java 21\\+ is required, but detected")
  expect_message(attach_with(java_version = "garbage", java_parameters = vector_flag), "Could not determine Java version")
  expect_message(attach_with(java_version = "ERROR", java_parameters = vector_flag), "Could not determine Java version")
})

test_that(".onAttach explains missing JVM options", {
  expect_message(attach_with(java_parameters = "-Xmx1g"), "did not set `options` correctly")
})

test_that(".onAttach diagnoses a GPU java agent that did not activate or lacks its dependency jars", {
  expect_message(
    attach_with(agent_active = "false", java_parameters = c(vector_flag, "-javaagent:/opt/bart_java.jar=a.jar")),
    "BartJarAgent did not activate"
  )
  expect_message(
    attach_with(agent_active = "true", java_parameters = c(vector_flag, "-javaagent:/opt/bart_java.jar")),
    "didn't pass dependency jars"
  )
})
