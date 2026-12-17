# bart_machine_export() writes a model to a neutral file (inst/export_format.md) that bartMachine >= 2.0 is to import.
# The format is validated with the base-R reference predictor (inst/export/reference_predictor.R), which reads only the
# exported file: it must reproduce predict(), bart_machine_get_posterior() and get_var_counts_over_chain() exactly.

export_reference <- function() {
  ref <- new.env()
  sys.source(system.file("export", "reference_predictor.R", package = "bartMachine"), envir = ref)
  ref
}

export_to_file <- function(bart_machine) {
  file <- tempfile(fileext = ".rds")
  withr::defer(unlink(file), envir = parent.frame())
  bart_machine_export(bart_machine, file)
  file
}

# the elements of a nested list that are not plain R data (Java references, environments, functions, S4 objects, ...)
non_plain_elements <- function(x, path = "") {
  if (is.list(x) && !is.object(x) || is.data.frame(x)) {
    return(unlist(lapply(seq_along(x), function(i) non_plain_elements(x[[i]], paste0(path, "$", names(x)[i])))))
  }
  plain <- (is.atomic(x) || is.null(x)) && !isS4(x) &&
    all(class(x) %in% c("numeric", "integer", "character", "logical", "factor", "NULL", "matrix", "array"))
  if (plain) character(0) else path
}

# checks that the reference predictor gives exactly the model's posterior draws and predictions on new_data
expect_export_reproduces <- function(bart_machine, new_data, mean_chunks = NULL) {
  ref <- export_reference()
  file <- export_to_file(bart_machine)
  exported <- readRDS(file)
  expect_identical(exported$format_version, 1L)
  expect_length(non_plain_elements(exported), 0)
  if (is.null(mean_chunks)) {
    mean_chunks <- if (isFALSE(bart_machine$chains_follow_cores)) bart_machine$num_chains else bart_machine_num_cores()
  }
  # predict() warns about new-data features unknown to the model (e.g. unseen factor levels); the reference ignores them too
  model_says <- function(expr) suppressWarnings(expr)
  post <- model_says(bart_machine_get_posterior(bart_machine, new_data, verbose = FALSE))
  post_ref <- ref$bart_export_posterior(file, new_data)
  expect_identical(unname(post_ref$X), unname(post$X))
  if (bart_machine$pred_type == "regression") {
    expect_identical(post_ref$y_hat_posterior_samples, post$y_hat_posterior_samples)
    expect_identical(ref$bart_export_predict(file, new_data, mean_chunks = mean_chunks), model_says(predict(bart_machine, new_data)))
    expect_identical(exported$samples$sigsq, get_sigsqs(bart_machine))
  } else {
    # R's pnorm and the engine's Cody algorithm agree to the last bit or two
    expect_equal(post_ref$y_hat_posterior_samples, post$y_hat_posterior_samples, tolerance = 1e-14)
    expect_equal(ref$bart_export_predict(file, new_data, mean_chunks = mean_chunks),
                 model_says(predict(bart_machine, new_data, type = "prob", verbose = FALSE)), tolerance = 1e-14)
    expect_identical(ref$bart_export_predict(file, new_data, type = "class", mean_chunks = mean_chunks),
                     model_says(predict(bart_machine, new_data, type = "class", verbose = FALSE)))
    expect_true(all(is.na(exported$samples$sigsq)))
  }
  expect_equal(post_ref$y_hat, post$y_hat, tolerance = 1e-14)
  expect_identical(unname(ref$bart_export_var_counts(file)), unname(get_var_counts_over_chain(bart_machine)))
  expect_identical(unname(ref$bart_export_var_counts(file, "trees")), unname(get_var_counts_over_chain(bart_machine, "trees")))
  invisible(exported)
}

export_data <- function(n = 120, seed = BART_TESTS$seed) {
  set.seed(seed)
  X <- data.frame(x1 = runif(n), x2 = runif(n), colour = factor(sample(c("red", "green", "blue"), n, TRUE)),
                  x4 = rnorm(n), size = sample(c("S", "M", "L"), n, TRUE), stringsAsFactors = FALSE)
  y <- 10 * sin(pi * X$x1 * X$x2) + 3 * (X$colour == "red") + X$x4 + (X$size == "L") + rnorm(n)
  list(X = X, y = y, y_class = factor(ifelse(y > median(y), "hi", "lo")))
}

export_fit <- function(X, y, ...) {
  bartMachine(X, y, num_trees = 15, num_burn_in = 30, num_iterations_after_burn_in = 61, verbose = FALSE, seed = 3, ...)
}

test_that("a regression model with several chains and factors is reproduced exactly from the exported file", {
  d <- export_data()
  m <- with_num_cores(2, export_fit(d$X, d$y, num_chains = 3))
  # new data: training rows, unseen factor levels, a missing training column and the columns in another order
  X_new <- d$X[1:30, ]
  X_new$colour[1:3] <- NA
  X_new$colour <- factor(as.character(X_new$colour), levels = c("blue", "red", "green", "purple"))
  X_new$colour[4] <- "purple"
  X_new$size[5] <- "XL"
  X_new <- na.omit(X_new)
  exported <- with_num_cores(2, expect_export_reproduces(m, X_new))
  with_num_cores(2, expect_export_reproduces(m, d$X))
  expect_identical(nrow(exported$samples), 61L)
  expect_identical(exported$samples$chain, rep(1:3, each = 21)[1:61])
  expect_identical(exported$features$model_matrix$name, m$training_data_features_with_missing_features)
  expect_identical(exported$features$model_matrix$kind[exported$features$model_matrix$source == "colour"], rep("dummy", 3))
  expect_identical(exported$features$factor_levels$size, c("L", "M", "S"))
  expect_identical(exported$response$y_min, min(d$y))
  expect_identical(exported$in_sample$y_hat_train, m$y_hat_train)
  expect_identical(exported$settings$seed, 3)
  # a new-data column absent from the training data is ignored, as by predict() (which warns about it)
  X_extra <- cbind(d$X[1:10, ], extra = 1)
  ref <- export_reference()
  file <- export_to_file(m)
  expect_warning(pred_extra <- predict(m, X_extra), "not found in the original training data")
  expect_identical(with_num_cores(2, ref$bart_export_predict(file, X_extra)), pred_extra)
})

test_that("classification models are reproduced from the exported file", {
  d <- export_data()
  m <- with_num_cores(2, export_fit(d$X, d$y_class, num_chains = 2))
  exported <- with_num_cores(2, expect_export_reproduces(m, d$X[1:40, ]))
  expect_identical(exported$response$y_levels, levels(d$y_class))
  expect_true(is.na(exported$response$y_min))
  expect_identical(exported$in_sample$confusion_matrix, m$confusion_matrix)
  # 0/1 responses: the model puts level "1" first, so does the file
  m01 <- with_num_cores(2, export_fit(d$X, factor(as.integer(d$y_class == "hi")), num_chains = 2))
  exported01 <- with_num_cores(2, expect_export_reproduces(m01, d$X[1:20, ]))
  expect_identical(exported01$response$y_levels, c("1", "0"))
})

test_that("one chain per core (num_chains not set): the means use the number of cores as chunks, as predict() does", {
  d <- export_data()
  m <- with_num_cores(2, export_fit(d$X, d$y))
  expect_true(m$chains_follow_cores)
  with_num_cores(2, expect_export_reproduces(m, d$X[1:25, ], mean_chunks = 2))
  with_num_cores(1, expect_export_reproduces(m, d$X[1:25, ], mean_chunks = 1))
})

test_that("models with missing data are reproduced, with and without missingness dummies", {
  d <- export_data()
  X <- d$X
  set.seed(4)
  X$x1[sample(nrow(X), 20)] <- NA
  X$colour[sample(nrow(X), 15)] <- NA
  X_new <- X[1:40, ]
  X_new$x2[1:5] <- NA # missing where the training data had none
  X_new$size[6:8] <- NA
  for (dummies in c(FALSE, TRUE)) {
    m <- with_num_cores(2, export_fit(X, d$y, num_chains = 2, use_missing_data = TRUE,
                                      use_missing_data_dummies_as_covars = dummies))
    exported <- with_num_cores(2, expect_export_reproduces(m, X_new))
    expect_true(exported$missing_data$use_missing_data)
    expect_identical(any(exported$features$model_matrix$kind == "missing_dummy"), dummies)
    expect_true(any(is.na(exported$trees$nodes$missing_right[exported$trees$nodes$split_attribute < 0])))
    expect_false(anyNA(exported$trees$nodes$missing_right[exported$trees$nodes$split_attribute >= 0]))
  }
  mc <- with_num_cores(2, export_fit(X, d$y_class, num_chains = 2, use_missing_data = TRUE,
                                     use_missing_data_dummies_as_covars = TRUE))
  with_num_cores(2, expect_export_reproduces(mc, X_new))
})

test_that("models that replace missing data by averages, or drop rows with missing data, are reproduced", {
  d <- export_data()
  X <- d$X[, c("x1", "x2", "colour", "x4")]
  set.seed(5)
  X$x1[sample(nrow(X), 10)] <- NA
  X$colour[sample(nrow(X), 10)] <- NA
  m <- with_num_cores(2, export_fit(X, d$y, num_chains = 2, replace_missing_data_with_x_j_bar = TRUE))
  exported <- with_num_cores(2, expect_export_reproduces(m, X[1:40, ]))
  expect_identical(exported$missing_data$x_j_bar$colour, names(which.max(table(m$X$colour))))
  # without missing-data handling, rows with missing values are dropped (with a warning) by both
  m_plain <- with_num_cores(2, export_fit(d$X, d$y, num_chains = 2))
  X_new <- d$X[1:20, ]
  X_new$x4[2] <- NA
  ref <- export_reference()
  file <- export_to_file(m_plain)
  expect_warning(pred <- predict(m_plain, X_new), "rows omitted")
  expect_warning(pred_ref <- ref$bart_export_predict(file, X_new), "rows omitted")
  expect_identical(pred_ref, pred)
})

test_that("models with dispersed starting trees are reproduced", {
  d <- export_data()
  m <- with_num_cores(2, export_fit(d$X, d$y, num_chains = 2, dispersed_starts = TRUE))
  exported <- with_num_cores(2, expect_export_reproduces(m, d$X[1:30, ]))
  expect_true(exported$settings$dispersed_starts)
})

test_that("models saved by earlier releases are exported and reproduced", {
  skip_on_cran()
  ref <- export_reference()
  # 1.4.4 (loads directly) and 1.4.3 / 1.3.6 (converted by the lenient loader, with a message)
  for (version in c("1.4.4", "1.4.3", "1.3.6")) {
    fixture <- readRDS(test_path("fixtures", paste0("bartMachine_", version, "_serialized.rds")))
    for (model in c("bm_reg", "bm_cls")) {
      bm <- fixture[[model]]
      file <- tempfile(fileext = ".rds")
      suppressMessages(bart_machine_export(bm, file))
      post <- suppressMessages(bart_machine_get_posterior(bm, fixture$X_new, verbose = FALSE))
      post_ref <- ref$bart_export_posterior(file, fixture$X_new)
      pred_ref <- ref$bart_export_predict(file, fixture$X_new, mean_chunks = 2) #saved with one chain per core on 2 cores
      if (model == "bm_reg") {
        expect_identical(post_ref$y_hat_posterior_samples, post$y_hat_posterior_samples)
        # the predictions the release itself made when it saved the model
        expect_equal(pred_ref, fixture$pred_reg, tolerance = 1e-10)
      } else {
        expect_equal(post_ref$y_hat_posterior_samples, post$y_hat_posterior_samples, tolerance = 1e-14)
        # (releases before 1.4.5 computed the normal cdf differently, in the 8th decimal for 1.3.x, so compare with this one)
        expect_equal(pred_ref, suppressMessages(predict(bm, fixture$X_new, type = "prob", verbose = FALSE)), tolerance = 1e-14)
        expect_equal(pred_ref, fixture$prob_cls, tolerance = 1e-6)
      }
      unlink(file)
    }
  }
})

test_that("a model that imputes with rfImpute is exported with a warning, and the reference predictor refuses new data", {
  skip_if_not_installed("randomForest")
  skip_if_not_installed("missForest")
  d <- export_data(n = 60)
  X <- d$X[, c("x1", "x2", "x4")]
  X$x1[1:6] <- NA
  m <- with_num_cores(2, export_fit(X, d$y, num_chains = 2, use_missing_data = TRUE, impute_missingness_with_rf_impute = TRUE))
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  expect_warning(exported <- bart_machine_export(m, file), "impute_missingness_with_rf_impute")
  expect_true(exported$missing_data$impute_missingness_with_rf_impute)
  expect_true(any(exported$features$model_matrix$kind == "rf_imputation"))
  expect_error(export_reference()$bart_export_predict(file, X[1:5, ]), "missForest")
  # what does not need new data still works
  expect_identical(unname(export_reference()$bart_export_var_counts(file)), unname(get_var_counts_over_chain(m)))
})
