# Builder-level behaviour that the happy-path tests never reach: progress messages, argument
# validation errors, and the less common ways of supplying data (Xy, factors, characters, p > n, ...).

test_that("verbose regression builds narrate each stage", {
  d <- cov_data()
  out <- capture.output(
    m <- build_bart_machine(
      d$X, d$y,
      num_trees = 5, num_burn_in = 5, num_samples = 10,
      cov_prior_vec = rep(1, ncol(d$X)),
      sig_sq_est = 1,
      verbose = TRUE
    )
  )
  expect_s3_class(m, "bartMachine")
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "bartMachine initializing with 5 trees")
  expect_match(txt, "bartMachine vars checked")
  expect_match(txt, "using previous sigsq estimated")
  expect_match(txt, "Now building bartMachine for regression")
  expect_match(txt, "Covariate importance prior ON")
  expect_match(txt, "evaluating in sample data")
})

test_that("verbose classification builds name the target level", {
  d <- cov_data(classification = TRUE)
  out <- capture.output(
    m <- build_bart_machine(
      d$X, d$y,
      num_trees = 5, num_burn_in = 5, num_samples = 10,
      verbose = TRUE
    )
  )
  expect_equal(m$pred_type, "classification")
  expect_match(paste(out, collapse = "\n"), "is considered the target level")
})

test_that("integer responses run regression and say so when verbose", {
  d <- cov_data()
  y_int <- as.integer(round(10 * d$y))
  out <- capture.output(
    m <- build_bart_machine(
      d$X, y_int,
      num_trees = 5, num_burn_in = 5, num_samples = 10,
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
      num_trees = 2, num_burn_in = 2, num_samples = 2,
      print_tree_illustrations = TRUE,
      verbose = TRUE
    )
  )
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "printing the illustrations of the trees of 2 posterior samples")
  expect_match(txt, "cannot use MSE of linear model for s_sq_y if p > n")
  expect_equal(m$s_sq_y, "var")
  expect_setequal(list.files(tmp), c("BART_sample_00001.png", "BART_sample_00002.png"))
  expect_gt(min(file.size(list.files(tmp, full.names = TRUE))), 500)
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
})

test_that("build_bart_machine rejects unusable responses and empty or mismatched data", {
  d <- cov_data()
  expect_error(build_bart_machine(d$X, as.character(d$y), verbose = FALSE), "must be either numeric")
  #a factor with three levels is a multiclass model since 2.3.0 (test-multiclass.R)
  three <- build_bart_machine(d$X, factor(rep(c("a", "b", "c"), length.out = nrow(d$X))), num_trees = 5, num_burn_in = 5,
    num_samples = 10, verbose = FALSE)
  expect_equal(three$pred_type, "multiclass")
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
                       impute_for_lm = FALSE, verbose = FALSE),
    "not have enough full records"
  )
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

test_that("the settings of models built from a model are its own, with another number of trees or chains", {
  m <- cov_reg_model(thin = 3L, num_cuts = 30L, dispersed_starts = TRUE, change_any_node = TRUE)
  settings <- bartMachine:::refit_settings(m, num_trees = 7)
  expect_identical(settings$num_trees, 7L)
  same <- setdiff(names(settings), "num_trees")
  expect_identical(settings[same], m$engine_settings[same])
  expect_identical(settings[c("thin", "num_cuts", "dispersed_starts", "change_any_node")],
                   list(thin = 3L, num_cuts = 30L, dispersed_starts = TRUE, change_any_node = TRUE))
})

test_that("the estimate of sigma^2 imputes column means and drops predictors without values, as lm would see them", {
  set.seed(1)
  X <- cbind(runif(30), rnorm(30), NA_real_)
  X[3:7, 1] <- NA
  y <- rnorm(30) + X[, 2]
  ours <- bartMachine:::bart_prior_variance_cpp(X, y, list(s_sq_y = "mse", impute = TRUE), 2)
  x1 <- ifelse(is.na(X[, 1]), mean(X[, 1], na.rm = TRUE), X[, 1])
  expect_equal(ours, var(residuals(lm(y ~ x1 + X[, 2]))) / diff(range(y))^2)
  expect_error(bartMachine:::bart_prior_variance_cpp(X, y, list(s_sq_y = "mse", impute = FALSE), 1), "enough full records")
})

test_that("build_bart_machine_cv validates its inputs", {
  d <- cov_data()
  dc <- cov_data(classification = TRUE)
  quick <- list(num_burn_in = 5, num_samples = 10, verbose = FALSE)
  call_cv <- function(...) do.call(build_bart_machine_cv, c(list(...), quick))

  expect_error(call_cv(), "need to give bartMachine a training set")
  expect_error(call_cv(X = d$X), "need to give bartMachine a training set")
  expect_error(
    call_cv(X = d$X, y = d$y, Xy = data.frame(d$X, y = d$y)),
    "cannot specify both"
  )
  expect_error(
    call_cv(X = d$X, y = d$y, num_trees_cvs = 5, k_cvs = 2, folds_vec = c(1, 2, rep(1:2, 19))),
    "folds_vec must be"
  )
  expect_error(call_cv(X = d$X, y = as.character(d$y), num_trees_cvs = 5, k_cvs = 2), "numeric response or a factor with two levels")
  expect_error(
    call_cv(X = dc$X, y = dc$y, num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9))),
    "must be set to NULL"
  )
  expect_error(
    call_cv(X = d$X, y = d$y, num_trees_cvs = 5, k_cvs = 2, k_folds = 500),
    "number of folds must be at least 2"
  )
})

test_that("build_bart_machine_cv works for classification, Xy input and preset folds", {
  dc <- cov_data(classification = TRUE)
  folds <- rep(1:2, length.out = nrow(dc$X))
  out <- capture.output(
    m <- build_bart_machine_cv(
      Xy = data.frame(dc$X, y = dc$y),
      num_trees_cvs = c(5, 8), k_cvs = 2, folds_vec = folds,
      num_burn_in = 5, num_samples = 10,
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
    num_burn_in = 5, num_samples = 10, verbose = FALSE)
  first <- as.numeric(dc$y == levels(dc$y)[1])
  p <- pmin(pmax(res$phat, 1e-15), 1 - 1e-15)
  expect_equal(res$brier_score, mean((res$phat - first)^2))
  expect_equal(res$log_loss, -mean(first * log(p) + (1 - first) * log(1 - p)))
  expect_true(res$brier_score >= 0 && res$brier_score <= 1)
})

test_that("k_fold_cv takes k as the prior's k, not as the start of k_folds", {
  dc <- cov_data(classification = TRUE)
  folds <- rep(1:2, length.out = nrow(dc$X))
  quick <- function(...) k_fold_cv(dc$X, dc$y, ..., num_trees = 5, num_burn_in = 5, num_samples = 10, seed = 1)
  expect_identical(length(unique(quick(k = 3)$folds)), 5L)
  expect_false(identical(quick(k = 3, folds_vec = folds)$phat, quick(folds_vec = folds)$phat))
  expect_error(k_fold_cv(dc$X, dc$y, 10), "Write its name")
  # named k_folds: k reaches the model as the prior's k
  res <- k_fold_cv(dc$X, dc$y, k_folds = 2, folds_vec = folds, k = 3, num_trees = 5,
    num_burn_in = 5, num_samples = 10, verbose = FALSE)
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
    num_burn_in = 50, num_samples = 100, seed = 1, verbose = FALSE)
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
    build_bart_machine_cv(dc$X, dc$y, num_trees_cvs = c(5, 8), k_cvs = 2, folds_vec = folds,
      loss_function = loss, num_burn_in = 5, num_samples = 10, seed = 2, verbose = FALSE)
  }
  for (loss in c("Brier", "Log", "misclassification")) {
    m <- fit_cv(loss)
    expect_equal(m$cv_loss_function, loss)
    expect_equal(m$num_trees, unname(m$cv_stats[1, "num_trees"]))
    expect_true(all(diff(m$cv_stats[, "oos_error"]) >= 0))
  }
  expect_equal(fit_cv("Brier")$cv_loss_function, bartMachineCV(dc$X, dc$y, num_trees_cvs = 5, k_cvs = 2,
    folds_vec = folds, num_burn_in = 5, num_samples = 10)$cv_loss_function)
  expect_error(fit_cv("brier"), "loss_function")
  expect_error(bartMachineCV(dc$X, dc$y, loss_function = "AUC"), "loss_function")
})

test_that("build_bart_machine_cv reports rmse as the loss for regression", {
  d <- cov_data()
  m <- build_bart_machine_cv(d$X, d$y, num_trees_cvs = 5, k_cvs = 2, k_folds = 2,
    num_burn_in = 5, num_samples = 10, verbose = FALSE)
  expect_equal(m$cv_loss_function, "rmse")
})

test_that("build_bart_machine_cv searches nu/q jointly for regression and logs it", {
  d <- cov_data()
  out <- capture.output(
    m <- build_bart_machine_cv(
      d$X, d$y,
      num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9), c(10, 0.75)),
      k_folds = 2,
      num_burn_in = 5, num_samples = 10,
      verbose = TRUE
    )
  )
  expect_equal(nrow(m$cv_stats), 2)
  expect_match(paste(out, collapse = "\n"), "nu, q:")
})

test_that("the default k grid of bartMachineCV is c(2, 3, 5) for regression and c(0.5, 1, 2) for classification with a fixed k", {
  grid_ks <- function(d, ...) {
    folds <- rep(1:2, length.out = nrow(d$X))
    m <- bartMachineCV(d$X, d$y, num_trees_cvs = 5, folds_vec = folds, num_burn_in = 5,
      num_samples = 10, seed = 2, verbose = FALSE, ...)
    sort(unique(unname(m$cv_stats[, "k"])))
  }
  expect_equal(grid_ks(cov_data()), c(2, 3, 5))
  expect_equal(grid_ks(cov_data(classification = TRUE), sample_k = FALSE), c(0.5, 1, 2))
  expect_equal(grid_ks(cov_data(classification = TRUE)), 2) #k is sampled by default for classification (2.3.0)
  #a grid the user gives is used as given, for either response type
  expect_equal(grid_ks(cov_data(classification = TRUE), k_cvs = c(3, 5)), c(3, 5))
  expect_equal(grid_ks(cov_data(), k_cvs = 1), 1)
  expect_error(grid_ks(cov_data(), k_cvs = -1), "k_cvs")
})
