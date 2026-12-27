# Regression tests for bugs found while writing the coverage tests.

quick_sel <- list(num_replicates = 1, num_permutations = 5, num_trees = 5, num_trees_final = 5, alpha = 0.2)
sel_methods <- c("important_vars_local_names", "important_vars_global_max_names", "important_vars_global_se_names")

test_that("var_selection_by_permute_cv accepts preset folds (n was undefined)", {
  m <- cov_reg_model()
  folds <- rep(1:2, length.out = m$n)
  res <- do.call(var_selection_by_permute_cv, c(list(m, folds_vec = folds, verbose = FALSE), quick_sel))
  expect_true(res$best_method %in% sel_methods)
  expect_type(res$important_vars_cv, "character")
})

test_that("var_selection_by_permute_cv works for classification models", {
  mc <- cov_class_model()
  res <- do.call(var_selection_by_permute_cv, c(list(mc, k_folds = 2, verbose = FALSE), quick_sel))
  expect_true(res$best_method %in% sel_methods)
  expect_true(all(res$important_vars_cv %in% mc$training_data_features))

  # preset folds on a classification model exercise both fixes together
  res_folds <- do.call(var_selection_by_permute_cv,
                       c(list(mc, folds_vec = rep(1:2, length.out = mc$n), verbose = FALSE), quick_sel))
  expect_true(res_folds$best_method %in% sel_methods)
})

test_that("the simultaneous band ignores columns with zero permutation sd", {
  set.seed(BART_TESTS$seed)
  permuted <- matrix(abs(rnorm(200)), nrow = 50)
  select <- function(m) bartMachine:::bart_select_variables_cpp(rbind(colMeans(m), m), 0.1)
  expect_equal(select(cbind(permuted, 0))$global_se_constant, select(permuted)$global_se_constant)
  nothing <- select(matrix(0, nrow = 10, ncol = 3))
  expect_true(is.finite(nothing$global_se_constant))
  expect_length(c(nothing$local, nothing$global_max, nothing$global_se), 0)
})

test_that("var_selection_by_permute copes with a constant covariate and never selects it", {
  d <- cov_data()
  X <- d$X
  X$const <- 1
  m <- cov_fit(X, d$y)
  res <- var_selection_by_permute(m, num_replicates = 1, num_permutations = 5, num_trees = 5, alpha = 0.2,
                                  plot = FALSE, verbose = FALSE)
  expect_equal(unname(res$var_true_props_avg["const"]), 0)
  expect_false("const" %in% res$important_vars_local_names)
  expect_false("const" %in% res$important_vars_global_max_names)
  expect_false("const" %in% res$important_vars_global_se_names)
})

test_that("node_prediction_training_data_indices accepts a data frame of new data", {
  m <- cov_reg_model(flush_indices_to_save_RAM = FALSE)
  d <- cov_data()
  new <- d$X[1:3, ]
  idx_new <- node_prediction_training_data_indices(m, new)
  expect_true(is.array(idx_new))
  expect_equal(dim(idx_new)[1], 3)
  idx_train <- node_prediction_training_data_indices(m)
  expect_equal(dim(idx_new)[-1], dim(idx_train)[-1])
})

test_that("node indices and projection weights preprocess factor predictors in new data", {
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
  y <- X$x1 + (X$f == "a") + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y, flush_indices_to_save_RAM = FALSE)
  new <- X[1:4, ]

  idx <- node_prediction_training_data_indices(m, new)
  expect_equal(dim(idx)[1], 4)

  w <- get_projection_weights(m, new)
  expect_equal(dim(w), c(4, n))
  # each row is a set of weights over the training responses
  expect_equal(unname(rowSums(w)), rep(1, 4), tolerance = 1e-6)
  expect_true(all(w >= 0))
  expect_equal(dim(get_projection_weights(m, new, regression_kludge = TRUE)), c(4, n))
})

test_that("building a second model does not change the first model's prediction intervals", {
  # the interval draws used to come from a JVM-wide table of normal draws, which a new model replaced, and from the
  # R thread's generator, which a new seeded model reseeded; they now come from the model's own generator
  set.seed(BART_TESTS$seed)
  n <- 80
  X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  y <- X$x1 + rnorm(n)
  fit_a <- function() {
    set.seed(BART_TESTS$seed)
    bartMachine(X, y, num_trees = 10, num_burn_in = 20, num_samples = 50,
                seed = BART_TESTS$seed, verbose = FALSE)
  }
  a <- fit_a()
  expected <- list(calc_prediction_intervals(a, X[1:5, ]), calc_prediction_intervals(a, X[1:5, ]))

  a <- fit_a()
  first <- calc_prediction_intervals(a, X[1:5, ])
  b <- bartMachine(X, 100 * rnorm(n), num_trees = 10, num_burn_in = 20, num_samples = 50,
                   seed = BART_TESTS$seed, verbose = FALSE)
  invisible(calc_prediction_intervals(b, X[1:5, ]))
  second <- calc_prediction_intervals(a, X[1:5, ])
  expect_identical(list(first, second), expected)
})

test_that("k_fold_cv with a seed is reproducible (its fold builds run on a thread pool)", {
  # the fold builds run on a thread pool, whose threads used to be seeded randomly
  set.seed(BART_TESTS$seed)
  n <- 60
  X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  y <- X$x1 + rnorm(n)
  cv <- function() {
    set.seed(BART_TESTS$seed)
    k_fold_cv(X, y, k_folds = 3, num_trees = 10, num_burn_in = 20, num_samples = 50,
              seed = BART_TESTS$seed, verbose = FALSE)$y_hat
  }
  expect_identical(cv(), cv())
})

test_that("k_fold_cv's template model is not Gibbs sampled, and the next model is", {
  set.seed(BART_TESTS$seed)
  n <- 90
  X <- data.frame(x1 = runif(n), x2 = rnorm(n))
  X$x1[sample(n, 9)] <- NA
  y <- 3 * X$x2 + rnorm(n)
  settings <- list(X = X, y = y, num_trees = 10, num_burn_in = 20, num_samples = 50, seed = 5L,
                   use_missing_data = TRUE, num_chains = 2L, dispersed_starts = TRUE, run_in_sample = FALSE, verbose = FALSE)
  sampled <- do.call(build_bart_machine, settings)
  unsampled <- do.call(bartMachine:::build_bart_machine_without_gibbs_sampling, settings)
  expect_null(unsampled$fit)
  expect_identical(unsampled$model_matrix_training_data, sampled$model_matrix_training_data)
  expect_identical(unsampled$engine_settings, sampled$engine_settings)
  # also after a failed setup
  expect_error(bartMachine:::build_bart_machine_without_gibbs_sampling(X, y, verbose = FALSE)) #missing data not allowed
  b <- build_bart_machine(X[!is.na(X$x1), ], y[!is.na(X$x1)], num_trees = 5, num_burn_in = 5,
                          num_samples = 10, verbose = FALSE)
  expect_length(b$y_hat_train, sum(!is.na(X$x1)))
})

test_that("a fold model of k_fold_cv is the model that build_bart_machine builds of the fold's rows", {
  # the same prior on sigma^2 (by default from an OLS fit to the fold's rows), the same default weights of a factor's dummies
  # and the same sampler: its predictions agree with those of a model of these rows up to Monte Carlo error
  set.seed(BART_TESTS$seed)
  n <- 240
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b", "c"), n, replace = TRUE)), x3 = rnorm(n))
  y <- 5 * X$x1 + 3 * (X$f == "b") + 2 * X$x3 + rnorm(n)
  folds <- rep(1:2, length.out = n)
  for (setting in list(list(), list(s_sq_y = "var"), list(sig_sq_est = 1))) {
    args <- c(list(num_trees = 20, num_burn_in = 200, num_samples = 1000, seed = 1), setting)
    cv <- do.call(k_fold_cv, c(list(X, y, folds_vec = folds), args))
    reference <- do.call(build_bart_machine, c(list(X[folds == 2, ], y[folds == 2], verbose = FALSE), args))
    p <- predict(reference, X[folds == 1, ])
    expect_gt(cor(cv$y_hat[folds == 1], p), 0.99)
    expect_lt(abs(sd(cv$y_hat[folds == 1] - y[folds == 1]) / sd(p - y[folds == 1]) - 1), 0.1)
  }
  # a given sig_sq_est (on the scale of y) is used by the model, not only stored (it was ignored before 1.4.5)
  expect_equal(reference$engine_settings$sample_var_y, 1 / diff(range(y[folds == 2]))^2)
  expect_identical(bartMachine:::prior_variance_settings(reference)$sig_sq_est, 1)
  # the engine's fold models have the model's weights: a factor counts as one predictor
  template <- bartMachine:::cross_validate_grid(X, y, folds, NULL, list(num_trees = 5, num_burn_in = 5, num_samples = 5), FALSE)$template
  expect_equal(template$engine_settings$cov_split_prior, c(1, 1, 1 / 3, 1 / 3, 1 / 3))
})

test_that("the estimate of sigma^2 behind its prior is that of R's lm", {
  set.seed(BART_TESTS$seed)
  n <- 100
  X <- data.frame(x1 = runif(n), x2 = rnorm(n), x3 = runif(n), f = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
  X$x4 <- 2 * X$x1 - X$x3 #aliased: lm drops it
  y <- 3 * X$x1 + X$x2^2 + rnorm(n)
  y_trans <- (y - min(y)) / diff(range(y)) - 0.5
  for (missing in c("none", "omit", "impute")) {
    Xc <- X
    if (missing != "none") {
      Xc$x2[sample(n, 10)] <- NA
      Xc$x3[sample(n, 8)] <- NA
    }
    b <- bartMachine(Xc, y, num_trees = 5, num_burn_in = 5, num_samples = 5, verbose = FALSE,
                     use_missing_data = missing != "none", impute_for_lm = missing == "impute")
    if (missing == "impute") {
      for (j in c("x2", "x3")) Xc[[j]][is.na(Xc[[j]])] <- mean(Xc[[j]], na.rm = TRUE)
    }
    expect_equal(b$engine_settings$sample_var_y, var(residuals(lm(y_trans ~ ., Xc))), tolerance = 1e-12)
  }
})

test_that("a seeded model does not depend on R's generator (no tables of draws are made in R)", {
  # before 1.4.5 the tables of normal and chi-squared draws were drawn in R, so a seeded model also depended on
  # set.seed(); every draw is now made in Java from generators derived from the seed
  set.seed(BART_TESTS$seed)
  n <- 80
  X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  y <- X$x1 + rnorm(n)
  fit <- function(r_seed) {
    set.seed(r_seed)
    m <- bartMachine(X, y, num_trees = 10, num_burn_in = 20, num_samples = 50,
                     seed = BART_TESTS$seed, verbose = FALSE)
    list(sigsqs = get_sigsqs(m), pi = calc_prediction_intervals(m, X[1:5, ]))
  }
  expect_identical(fit(1), fit(2))
})

