# Regression tests for bugs found while writing the coverage tests.

quick_sel <- list(num_reps_for_avg = 1, num_permute_samples = 5, num_trees_for_permute = 5, num_trees_pred_cv = 5)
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

test_that("bisectK ignores columns with zero permutation sd", {
  set.seed(BART_TESTS$seed)
  permute_mat <- matrix(rnorm(200), nrow = 50)
  args <- list(tol = 0.01, coverage = 0.95, x_left = 1, x_right = 20, countLimit = 100)
  k_plain <- do.call(bartMachine:::bisectK, c(args, list(
    permute_mat = permute_mat, perm_mean = colMeans(permute_mat), perm_se = matrixStats::colSds(permute_mat)
  )))

  with_zero <- cbind(permute_mat, 0)
  k_zero <- do.call(bartMachine:::bisectK, c(args, list(
    permute_mat = with_zero, perm_mean = colMeans(with_zero), perm_se = matrixStats::colSds(with_zero)
  )))
  expect_false(is.na(k_zero))
  expect_equal(k_zero, k_plain)

  all_zero <- matrix(0, nrow = 10, ncol = 3)
  k_all <- do.call(bartMachine:::bisectK, c(args, list(
    permute_mat = all_zero, perm_mean = colMeans(all_zero), perm_se = rep(0, 3)
  )))
  expect_true(is.finite(k_all))
})

test_that("var_selection_by_permute copes with a constant covariate and never selects it", {
  d <- cov_data()
  X <- d$X
  X$const <- 1
  m <- cov_fit(X, d$y)
  res <- var_selection_by_permute(m, num_reps_for_avg = 1, num_permute_samples = 5, num_trees_for_permute = 5,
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
    bartMachine(X, y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
                seed = BART_TESTS$seed, verbose = FALSE)
  }
  a <- fit_a()
  expected <- list(calc_prediction_intervals(a, X[1:5, ]), calc_prediction_intervals(a, X[1:5, ]))

  a <- fit_a()
  first <- calc_prediction_intervals(a, X[1:5, ])
  b <- bartMachine(X, 100 * rnorm(n), num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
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
    k_fold_cv(X, y, k_folds = 3, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
              seed = BART_TESTS$seed, verbose = FALSE)$y_hat
  }
  expect_identical(cv(), cv())
})

test_that("k_fold_cv fold models draw sigma^2 with df = nu + n_fold, not nu + n", {
  # the fold models used to draw sigma^2 from the parent model's table of chi-squared draws, drawn with df = nu + n for
  # the full n, so a fold model's sigma^2 posterior was far too small (about 0.5 of the reference below). Every model 
  # now draws sigma^2 directly with its own shape. A fold model is built (as runKFoldCV builds it,
  # by the private buildPermuteBartMachine) on half the records and its sigma^2 draws are compared with those of a
  # model built by build_bart_machine on the same records (s_sq_y = "var", as the fold models estimate the prior)
  set.seed(BART_TESTS$seed)
  n <- 200
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = rnorm(n))
  y <- 10 * sin(pi * X$x1 * X$x2) + 5 * X$x3 + rnorm(n)
  idx <- 1 : (n / 2)
  template <- build_bart_machine(X, y, num_trees = 20, num_burn_in = 200, num_iterations_after_burn_in = 500,
                                 seed = BART_TESTS$seed, run_in_sample = FALSE, verbose = FALSE)
  jb <- template$java_bart_machine
  methods <- rJava::.jcall(rJava::.jcall(jb, "Ljava/lang/Class;", "getClass"), "[Ljava/lang/reflect/Method;", "getDeclaredMethods")
  build_fold <- Filter(function(m) rJava::.jcall(m, "S", "getName") == "buildPermuteBartMachine", methods)[[1]]
  rJava::.jcall(build_fold, "V", "setAccessible", TRUE)
  fold_data <- rJava::.jnew("java/util/ArrayList")
  for (i in idx) {
    rJava::.jcall(fold_data, "Z", "add", rJava::.jcast(rJava::.jarray(c(as.numeric(X[i, ]), y[i])), "java/lang/Object"))
  }
  fold_sigsqs <- function() {
    build_args <- list(rJava::.jcast(fold_data, "java/lang/Object"), rJava::.jnew("java/lang/Integer", 20L),
                       rJava::.jnew("java/lang/Integer", 200L), rJava::.jnew("java/lang/Integer", 700L),
                       rJava::.jnew("java/lang/Integer", 7L))
    fold_model <- rJava::.jcall(build_fold, "Ljava/lang/Object;", "invoke", rJava::.jcast(jb, "java/lang/Object"),
                         rJava::.jarray(build_args, "java/lang/Object"))
    rJava::.jcall(rJava::.jcast(fold_model, "bartMachine/bartMachineRegressionMultThread"), "[D", "getGibbsSamplesSigsqs")
  }
  reference <- build_bart_machine(X[idx, ], y[idx], num_trees = 20, num_burn_in = 200,
                                  num_iterations_after_burn_in = 500, s_sq_y = "var",
                                  seed = BART_TESTS$seed, run_in_sample = FALSE, verbose = FALSE)
  ref_mean <- mean(get_sigsqs(reference))
  # as runKFoldCV builds its fold models
  ratio_fixed <- mean(fold_sigsqs()) / ref_mean
  expect_gt(ratio_fixed, 0.75)
  expect_lt(ratio_fixed, 1.33)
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
    m <- bartMachine(X, y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
                     seed = BART_TESTS$seed, verbose = FALSE)
    list(sigsqs = get_sigsqs(m), pi = calc_prediction_intervals(m, X[1:5, ]))
  }
  expect_identical(fit(1), fit(2))
})

test_that("num_rand_samps_in_library is deprecated: ignored, with a warning only when it is set", {
  set.seed(BART_TESTS$seed)
  n <- 60
  X <- data.frame(x1 = rnorm(n), x2 = rnorm(n))
  y <- X$x1 + rnorm(n)
  fit <- function(...) bartMachine(X, y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
                                   seed = BART_TESTS$seed, verbose = FALSE, ...)
  expect_no_warning(m_default <- fit())
  expect_warning(m_set <- fit(num_rand_samps_in_library = 50), "deprecated", fixed = TRUE)
  expect_identical(get_sigsqs(m_set), get_sigsqs(m_default))
  expect_warning(build_bart_machine(X, y, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 5,
                                    num_rand_samps_in_library = 50, verbose = FALSE), "deprecated", fixed = TRUE)
  # bartMachineCV passes it on to many builds but warns once
  warnings_cv <- character(0)
  withCallingHandlers(
    bartMachineCV(X, y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2,
                  num_burn_in = 5, num_iterations_after_burn_in = 5, num_rand_samps_in_library = 50),
    warning = function(w) {
      warnings_cv <<- c(warnings_cv, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_equal(sum(grepl("num_rand_samps_in_library", warnings_cv, fixed = TRUE)), 1L)
})
