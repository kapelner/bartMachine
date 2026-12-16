# Builder-level behaviour that the happy-path tests never reach: progress messages, argument
# validation errors, and the less common ways of supplying data (Xy, factors, characters, p > n, ...).

test_that("verbose regression builds narrate each stage", {
  d <- cov_data()
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp) # debug_log may write a log file to the working directory
  out <- capture.output(
    m <- build_bart_machine(
      d$X, d$y,
      num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10,
      cov_prior_vec = rep(1, ncol(d$X)),
      sig_sq_est = 1,
      debug_log = TRUE,
      serialize = TRUE,
      verbose = TRUE
    )
  )
  expect_s3_class(m, "bartMachine")
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "bartMachine initializing with 5 trees")
  expect_match(txt, "bartMachine vars checked")
  expect_match(txt, "printing out the log file will slow down")
  expect_match(txt, "using previous sigsq estimated")
  expect_match(txt, "training data finalized")
  expect_match(txt, "Now building bartMachine for regression")
  expect_match(txt, "Covariate importance prior ON")
  expect_match(txt, "evaluating in sample data")
  expect_match(txt, "serializing in order to be saved")
})

test_that("verbose classification builds name the target level", {
  d <- cov_data(classification = TRUE)
  out <- capture.output(
    m <- build_bart_machine(
      d$X, d$y,
      num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10,
      verbose = TRUE
    )
  )
  expect_equal(m$pred_type, "classification")
  expect_match(paste(out, collapse = "\n"), "is considered the target level")
})

test_that("verbose builds describe the missing-data options and rf imputation", {
  skip_if_not_installed("randomForest")
  skip_if_not_installed("missForest")
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(40 * 2), ncol = 2))
  X[1:5, 1] <- NA
  y <- X[, 2] + rnorm(40, sd = 0.1)
  out <- capture.output(
    m <- build_bart_machine(
      X, y,
      num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10,
      use_missing_data = TRUE,
      use_missing_data_dummies_as_covars = TRUE,
      impute_missingness_with_rf_impute = TRUE,
      verbose = TRUE
    )
  )
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "after rf imputations")
  expect_match(txt, "Missing data feature ON")
  expect_match(txt, "Missingness used as covariates")
  expect_match(txt, "Missing values imputed via rfImpute")
  # original columns + rf imputation of the column with missingness + its missingness dummy
  expect_true(any(grepl("^M_", m$training_data_features_with_missing_features)))
  expect_true(any(grepl("_imp$", m$training_data_features_with_missing_features)))
})

test_that("verbose builds report mean imputation", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(matrix(runif(40 * 2), ncol = 2))
  X[1:5, 1] <- NA
  y <- X[, 2] + rnorm(40, sd = 0.1)
  out <- capture.output(
    build_bart_machine(
      X, y,
      num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10,
      replace_missing_data_with_x_j_bar = TRUE,
      verbose = TRUE
    )
  )
  expect_match(paste(out, collapse = "\n"), "Imputed missing data using attribute averages")
})

test_that("integer responses run regression and say so when verbose", {
  d <- cov_data()
  y_int <- as.integer(round(10 * d$y))
  out <- capture.output(
    m <- build_bart_machine(
      d$X, y_int,
      num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10,
      verbose = TRUE
    )
  )
  expect_equal(m$pred_type, "regression")
  expect_match(paste(out, collapse = "\n"), "response y is integer")
})

test_that("0/1 factor responses put the positive class first", {
  d <- cov_data(classification = TRUE)
  y01 <- factor(ifelse(d$y == "yes", 1, 0))
  m <- cov_fit(d$X, y01)
  expect_equal(m$pred_type, "classification")
  expect_equal(m$y_levels, c("1", "0"))
})

test_that("tree illustrations and p > n are announced when verbose", {
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp) # the illustrations are written as PNGs to the working directory
  set.seed(BART_TESTS$seed)
  n <- 8
  X <- data.frame(matrix(runif(n * 9), ncol = 9))
  y <- X[, 1] + rnorm(n, sd = 0.1)
  out <- capture.output(
    m <- build_bart_machine(
      X, y,
      num_trees = 2, num_burn_in = 2, num_iterations_after_burn_in = 2,
      print_tree_illustrations = TRUE,
      verbose = TRUE
    )
  )
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "printing tree illustrations is excruciatingly slow")
  expect_match(txt, "cannot use MSE of linear model for s_sq_y if p > n")
  expect_equal(m$s_sq_y, "var")
})

test_that("Xy input is split into predictors and response, naming blank columns", {
  d <- cov_data()
  Xy <- data.frame(d$X, y = d$y)
  names(Xy)[1] <- ""
  m <- cov_fit(NULL, NULL, Xy = Xy)
  expect_s3_class(m, "bartMachine")
  expect_equal(m$training_data_features[1], "V1")
  expect_equal(m$n, nrow(d$X))
})

test_that("build_bart_machine rejects inconsistent data specifications", {
  d <- cov_data()
  Xy <- data.frame(d$X, y = d$y)
  expect_error(build_bart_machine(verbose = FALSE), "need to give bartMachine a training set")
  expect_error(build_bart_machine(X = d$X, verbose = FALSE), "need to give bartMachine a training set")
  expect_error(build_bart_machine(X = d$X, y = d$y, Xy = Xy, verbose = FALSE), "cannot specify both")
  expect_error(
    build_bart_machine(d$X, d$y, use_missing_data_dummies_as_covars = TRUE,
                       replace_missing_data_with_x_j_bar = TRUE, verbose = FALSE),
    "cannot impute by averages"
  )
})

test_that("build_bart_machine rejects unusable responses and empty or mismatched data", {
  d <- cov_data()
  expect_error(build_bart_machine(d$X, as.character(d$y), verbose = FALSE), "must be either numeric")
  expect_error(
    build_bart_machine(d$X, factor(sample(c("a", "b", "c"), nrow(d$X), replace = TRUE)), verbose = FALSE),
    "must be either numeric"
  )
  expect_error(build_bart_machine(d$X[, 0, drop = FALSE], d$y, verbose = FALSE), "at least one attribute")
  expect_error(
    build_bart_machine(d$X[0, , drop = FALSE], numeric(0), verbose = FALSE),
    "at least one observation"
  )
  expect_error(build_bart_machine(d$X, d$y[-1], verbose = FALSE), "number of responses must be equal")
  y_na <- d$y
  y_na[3] <- NA
  expect_error(build_bart_machine(d$X, y_na, verbose = FALSE), "missing data in your response")
})

test_that("missing predictors need an explicit strategy", {
  d <- cov_data()
  X <- d$X
  X[2, 1] <- NA
  expect_error(build_bart_machine(X, d$y, verbose = FALSE), "observations with missing data")

  # every row has a hole, so the naive lm used for the sigsq prior has nothing to fit on
  X2 <- d$X
  X2[1:20, 1] <- NA
  X2[21:40, 2] <- NA
  expect_error(
    build_bart_machine(X2, d$y, use_missing_data = TRUE,
                       impute_missingness_with_x_j_bar_for_lm = FALSE, verbose = FALSE),
    "not have enough full records"
  )
})

test_that("rf imputation with nothing to impute warns", {
  skip_if_not_installed("randomForest")
  skip_if_not_installed("missForest")
  d <- cov_data()
  expect_warning(
    m <- cov_fit(d$X, d$y, impute_missingness_with_rf_impute = TRUE),
    "No missing entries in the training data to impute"
  )
  expect_s3_class(m, "bartMachine")
})

test_that("covariate prior vectors of the wrong length are repaired with a warning", {
  d <- cov_data()
  expect_warning(
    m_short <- cov_fit(d$X, d$y, cov_prior_vec = c(1, 1)),
    "lengthened with 1's"
  )
  expect_length(m_short$cov_prior_vec, ncol(d$X))
  expect_warning(
    m_long <- cov_fit(d$X, d$y, cov_prior_vec = rep(1, 5)),
    "was shortened"
  )
  expect_length(m_long$cov_prior_vec, ncol(d$X))
})

test_that("interaction constraints are validated", {
  d <- cov_data()
  expect_error(cov_fit(d$X, d$y, interaction_constraints = list()), "cannot be empty")
  expect_error(
    cov_fit(d$X, d$y, interaction_constraints = list(c("X1", "not_a_column"))),
    "not one of the column names"
  )
  expect_error(cov_fit(d$X, d$y, interaction_constraints = list(c(1, 99))), "numeric but not one of")
  expect_error(cov_fit(d$X, d$y, interaction_constraints = list(c(1, 1.5))), "numeric but not one of")
  expect_error(cov_fit(d$X, d$y, interaction_constraints = list(list(TRUE, 2))), "unsupported type")
})

test_that("interaction constraints accept factor-valued names", {
  d <- cov_data()
  m <- cov_fit(d$X, d$y, interaction_constraints = list(list(factor("X1"), "X2")))
  expect_s3_class(m, "bartMachine")
  expect_equal(m$interaction_constraints[[1]], c(0L, 1L))
})

test_that("unknown covariates to permute are rejected", {
  d <- cov_data()
  expect_error(
    build_bart_machine(d$X, d$y, covariates_to_permute = "nope", verbose = FALSE),
    "not found in design matrix"
  )
})

test_that("factor and character predictors are dummified with matched priors", {
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(
    x1 = runif(n),
    f = factor(sample(c("a", "b", "c"), n, replace = TRUE)),
    stringsAsFactors = FALSE
  )
  X$ch <- sample(c("u", "v"), n, replace = TRUE)
  y <- X$x1 + (X$f == "a") + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y)
  expect_true(all(c("f_a", "f_b", "f_c") %in% m$training_data_features))
  expect_true(all(c("ch_u", "ch_v") %in% m$training_data_features))
  # dummy columns share their factor's prior mass
  expect_equal(unname(m$cov_prior_vec[grepl("^f_", m$training_data_features)]), rep(1 / 3, 3))
  expect_equal(unname(m$cov_prior_vec[grepl("^ch_", m$training_data_features)]), rep(1 / 2, 2))

  # prediction with unseen levels and a dropped factor must still line up with the training dummies
  new <- data.frame(x1 = c(0.2, 0.8), f = factor(c("a", "z")), ch = c("u", "w"))
  expect_warning(
    pred <- predict(m, new, verbose = FALSE),
    "not found in the original training data"
  )
  expect_length(pred, 2)
})

test_that("bart_machine_duplicate keeps the model settings but swaps data", {
  m <- cov_reg_model()
  dup <- bartMachine:::bart_machine_duplicate(m, num_trees = 7)
  expect_equal(dup$num_trees, 7)
  expect_equal(dup$n, m$n)
  expect_false(dup$run_in_sample)
})

test_that("mean imputation uses the modal level for factors and drops all-missing columns", {
  impute <- bartMachine:::imputeMatrixByXbarjContinuousOrModalForBinary
  X <- data.frame(
    a = c(1, NA, 3),
    f = factor(c("x", "x", NA), levels = c("x", "y")),
    z = c(NA_real_, NA_real_, NA_real_)
  )
  out <- impute(X, X)
  expect_equal(out$a, c(1, 2, 3))
  expect_equal(as.character(out$f), c("x", "x", "x"))
  expect_false("z" %in% names(out))
})

test_that("build_bart_machine_cv validates its inputs", {
  d <- cov_data()
  dc <- cov_data(classification = TRUE)
  quick <- list(num_burn_in = 5, num_iterations_after_burn_in = 10, verbose = FALSE)
  call_cv <- function(...) do.call(build_bart_machine_cv, c(list(...), quick))

  expect_error(call_cv(), "need to give bartMachine a training set")
  expect_error(call_cv(X = d$X), "need to give bartMachine a training set")
  expect_error(
    call_cv(X = d$X, y = d$y, Xy = data.frame(d$X, y = d$y)),
    "cannot specify both"
  )
  expect_error(
    call_cv(X = d$X, y = d$y, num_tree_cvs = 5, k_cvs = 2, folds_vec = c(1, 2, rep(1:2, 19))),
    "folds_vec must be"
  )
  expect_error(call_cv(X = d$X, y = as.character(d$y), num_tree_cvs = 5, k_cvs = 2), "must be either numeric")
  expect_error(
    call_cv(X = dc$X, y = dc$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9))),
    "must be set to NULL"
  )
  expect_error(
    call_cv(X = d$X, y = d$y, num_tree_cvs = 5, k_cvs = 2, k_folds = 500),
    "number of folds must be at least 2"
  )
})

test_that("build_bart_machine_cv works for classification, Xy input and preset folds", {
  dc <- cov_data(classification = TRUE)
  folds <- rep(1:2, length.out = nrow(dc$X))
  out <- capture.output(
    m <- build_bart_machine_cv(
      Xy = data.frame(dc$X, y = dc$y),
      num_tree_cvs = c(5, 8), k_cvs = 2, folds_vec = folds,
      num_burn_in = 5, num_iterations_after_burn_in = 10,
      verbose = TRUE
    )
  )
  expect_equal(m$pred_type, "classification")
  expect_equal(m$folds, folds)
  expect_equal(nrow(m$cv_stats), 2)
  expect_match(paste(out, collapse = "\n"), "bartMachine CV win")
})

test_that("k_fold_cv returns the Brier score and log loss of the out-of-fold probabilities", {
  dc <- cov_data(classification = TRUE)
  folds <- rep(1:2, length.out = nrow(dc$X))
  set.seed(1)
  res <- k_fold_cv(dc$X, dc$y, folds_vec = folds, num_trees = 5,
    num_burn_in = 5, num_iterations_after_burn_in = 10, verbose = FALSE)
  first <- as.numeric(dc$y == levels(dc$y)[1])
  p <- pmin(pmax(res$phat, 1e-15), 1 - 1e-15)
  expect_equal(res$brier_score, mean((res$phat - first)^2))
  expect_equal(res$log_loss, -mean(first * log(p) + (1 - first) * log(1 - p)))
  expect_true(res$brier_score >= 0 && res$brier_score <= 1)
})

test_that("k_fold_cv refuses the prior's k without k_folds (R would match it to k_folds)", {
  dc <- cov_data(classification = TRUE)
  folds <- rep(1:2, length.out = nrow(dc$X))
  expect_error(k_fold_cv(dc$X, dc$y, k = 3), "without \"k_folds\"")
  expect_error(k_fold_cv(dc$X, dc$y, folds_vec = folds, k = 3), "without \"k_folds\"")
  # named k_folds: k reaches the model as the prior's k
  res <- k_fold_cv(dc$X, dc$y, k_folds = 2, folds_vec = folds, k = 3, num_trees = 5,
    num_burn_in = 5, num_iterations_after_burn_in = 10, verbose = FALSE)
  expect_true(is.numeric(res$brier_score))
})

test_that("k_fold_cv scores 0/1 responses against the level p_hat is the probability of", {
  # for 0/1 factors build_bart_machine puts "1" first, so p_hat is P(y = "1") although levels(y)[1] is "0"
  set.seed(3)
  n <- 200
  X <- data.frame(x1 = runif(n), x2 = runif(n))
  y <- factor(as.integer(X$x1 > 0.5), levels = 0:1)
  folds <- rep(1:2, length.out = n)
  res <- k_fold_cv(X, y, folds_vec = folds, num_trees = 20,
    num_burn_in = 50, num_iterations_after_burn_in = 100, seed = 1, verbose = FALSE)
  is_one <- as.numeric(y == "1")
  expect_gt(cor(res$phat, is_one), 0.5)
  expect_equal(res$brier_score, mean((res$phat - is_one)^2))
  expect_lt(res$brier_score, 0.25)  # better than always predicting 0.5; the reversed score would be far above it
  expect_lt(res$log_loss, log(2))
})

test_that("build_bart_machine_cv chooses classification settings by loss_function", {
  dc <- cov_data(classification = TRUE)
  folds <- rep(1:2, length.out = nrow(dc$X))
  fit_cv <- function(loss) {
    set.seed(2)
    build_bart_machine_cv(dc$X, dc$y, num_tree_cvs = c(5, 8), k_cvs = 2, folds_vec = folds,
      loss_function = loss, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 2, verbose = FALSE)
  }
  for (loss in c("Brier", "Log", "misclassification")) {
    m <- fit_cv(loss)
    expect_equal(m$cv_loss_function, loss)
    expect_equal(m$num_trees, unname(m$cv_stats[1, "num_trees"]))
    expect_true(all(diff(m$cv_stats[, "oos_error"]) >= 0))
  }
  expect_equal(fit_cv("Brier")$cv_loss_function, bartMachineCV(dc$X, dc$y, num_tree_cvs = 5, k_cvs = 2,
    folds_vec = folds, num_burn_in = 5, num_iterations_after_burn_in = 10)$cv_loss_function)
  expect_error(fit_cv("brier"), "loss_function")
  expect_error(bartMachineCV(dc$X, dc$y, loss_function = "AUC"), "loss_function")
})

test_that("build_bart_machine_cv reports rmse as the loss for regression", {
  d <- cov_data()
  m <- build_bart_machine_cv(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, k_folds = 2,
    num_burn_in = 5, num_iterations_after_burn_in = 10, verbose = FALSE)
  expect_equal(m$cv_loss_function, "rmse")
})

test_that("build_bart_machine_cv searches nu/q jointly for regression and logs it", {
  d <- cov_data()
  out <- capture.output(
    m <- build_bart_machine_cv(
      d$X, d$y,
      num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9), c(10, 0.75)),
      k_folds = 2,
      num_burn_in = 5, num_iterations_after_burn_in = 10,
      verbose = TRUE
    )
  )
  expect_equal(nrow(m$cv_stats), 2)
  expect_match(paste(out, collapse = "\n"), "nu, q:")
})

test_that("the default k grid of bartMachineCV is c(2, 3, 5) for regression and c(0.5, 1, 2) for classification", {
  grid_ks <- function(d, ...) {
    folds <- rep(1:2, length.out = nrow(d$X))
    m <- bartMachineCV(d$X, d$y, num_tree_cvs = 5, folds_vec = folds, num_burn_in = 5,
      num_iterations_after_burn_in = 10, seed = 2, verbose = FALSE, ...)
    sort(unique(unname(m$cv_stats[, "k"])))
  }
  expect_equal(grid_ks(cov_data()), c(2, 3, 5))
  expect_equal(grid_ks(cov_data(classification = TRUE)), c(0.5, 1, 2))
  #a grid the user gives is used as given, for either response type
  expect_equal(grid_ks(cov_data(classification = TRUE), k_cvs = c(3, 5)), c(3, 5))
  expect_equal(grid_ks(cov_data(), k_cvs = 1), 1)
  expect_error(grid_ks(cov_data(), k_cvs = -1), "k_cvs")
})
