# Fixes found while rerunning the vignette on 1.4.5.

test_that("calc_credible_intervals() and calc_prediction_intervals() name their columns as before 1.4", {
  d <- cov_data()
  m <- cov_fit(d$X, d$y, seed = 1)
  ci <- calc_credible_intervals(m, d$X[1:3, ])
  pi <- calc_prediction_intervals(m, d$X[1:3, ])
  expect_identical(colnames(ci), c("ci_lower_bd", "ci_upper_bd"))
  expect_identical(colnames(pi), c("pi_lower_bd", "pi_upper_bd"))
  expect_equal(dim(ci), c(3L, 2L))
  expect_true(all(ci[, "ci_lower_bd"] <= ci[, "ci_upper_bd"]))
  expect_true(all(pi[, "pi_lower_bd"] <= pi[, "pi_upper_bd"]))

  dc <- cov_data(classification = TRUE)
  mc <- cov_fit(dc$X, dc$y, seed = 1)
  expect_identical(colnames(calc_credible_intervals(mc, dc$X[1:3, ])), c("ci_lower_bd", "ci_upper_bd"))
})

test_that("var_selection_by_permute_cv() works on a model with missingness dummies as covariates", {
  d <- cov_data(n = 60, p = 3)
  d$X[c(2, 7, 11, 19, 30, 41), 1] <- NA
  d$X[c(5, 13, 22), 2] <- NA
  m <- cov_fit(d$X, d$y, use_missing_data = TRUE, use_missing_data_dummies_as_covars = TRUE, seed = 1)
  expect_true(all(c("M_X1", "M_X2") %in% colnames(m$model_matrix_training_data)))
  # used to fail with "duplicated name 'M_X1' in data frame using '.'": the fold models were built from the model
  # matrix, which already holds the dummies, and the dummies were added again
  set.seed(1)
  res <- var_selection_by_permute_cv(m, k_folds = 2, num_reps_for_avg = 1, num_permute_samples = 3,
    num_trees_for_permute = 5, num_trees_pred_cv = 5, verbose = FALSE)
  expect_named(res, c("best_method", "important_vars_cv"))
  expect_true(all(res$important_vars_cv %in% colnames(m$model_matrix_training_data)))
})

test_that("interaction constraints are enforced with mem_cache_for_speed = FALSE", {
  d <- cov_data(n = 80, p = 4)
  for (mem_cache in c(TRUE, FALSE)) {
    # additive model: no predictor may interact with another, so a split's children only split on the same predictor
    m <- cov_fit(d$X, d$y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
      interaction_constraints = as.list(1:4), mem_cache_for_speed = mem_cache, seed = 1)
    counts <- rJava::.jcall(m$java_bart_machine, "[[I", "getInteractionCounts", simplify = TRUE)
    expect_true(sum(diag(counts)) > 0, info = paste("mem_cache_for_speed =", mem_cache))
    expect_equal(sum(counts) - sum(diag(counts)), 0, info = paste("mem_cache_for_speed =", mem_cache))
  }
  # without constraints, predictors do interact (so the check above is not vacuous)
  m <- cov_fit(d$X, d$y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
    mem_cache_for_speed = FALSE, seed = 1)
  counts <- rJava::.jcall(m$java_bart_machine, "[[I", "getInteractionCounts", simplify = TRUE)
  expect_true(sum(counts) - sum(diag(counts)) > 0)
})

test_that("the QQ-plot of check_bart_error_assumptions() draws its reference line as qqline() does", {
  d <- cov_data(n = 60)
  m <- cov_fit(d$X, d$y, seed = 1)
  plots <- NULL
  withr::with_pdf(tempfile(fileext = ".pdf"), plots <- check_bart_error_assumptions(m, verbose = FALSE))
  line <- plots$qq_plot$layers[[2]]$data
  es <- m$residuals
  q_y <- quantile(es, c(0.25, 0.75), names = FALSE)
  slope <- diff(q_y) / diff(qnorm(c(0.25, 0.75)))
  expect_equal(line$slope, slope)
  expect_equal(line$intercept, q_y[1] - slope * qnorm(0.25))
  # the residuals are on the scale of y, far from standard normal, so the old line y = x was wrong
  expect_false(isTRUE(all.equal(line$slope, 1)))
})

test_that("linearity_test() works with factor predictors", {
  d <- cov_data(n = 60, p = 3)
  d$X$f <- factor(sample(c("a", "b", "c"), 60, replace = TRUE))
  d$X$one_level <- factor(rep("only", 60)) #lm cannot use a factor with one level
  set.seed(1)
  # used to fail: lm(y ~ as.matrix(X)) made a character matrix of a data frame with a factor
  res <- linearity_test(X = d$X, y = d$y, num_permutation_samples = 3, plot = FALSE, verbose = FALSE,
    num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 1)
  expect_true(is.numeric(res$pval) && res$pval >= 0 && res$pval <= 1)
})

test_that("bartMachineArr() has class bartMachineArr and builds exactly R models", {
  d <- cov_data()
  m <- cov_fit(d$X, d$y, seed = 1)
  arr1 <- bartMachineArr(m, R = 1)
  expect_s3_class(arr1, "bartMachineArr")
  expect_length(arr1, 1) # used to have 3 models: the loop ran over 2:1
  expect_identical(arr1[[1]], m)
  arr3 <- bartMachineArr(m, R = 3)
  expect_length(arr3, 3)
  expect_true(all(vapply(arr3, inherits, logical(1), "bartMachine")))
  expect_length(predict_bartMachineArr(arr3, d$X[1:4, ]), 4)
  # an array saved by an earlier release has the misspelled class and still predicts
  old <- unclass(arr3); class(old) <- "bartMarchineArr"
  expect_equal(predict_bartMachineArr(old, d$X[1:4, ]), predict_bartMachineArr(arr3, d$X[1:4, ]))
  expect_error(predict_bartMachineArr(list(m), d$X[1:4, ]))
})

test_that("predict() matches prob_rule_class and verbose only by full name, so other packages' arguments pass through", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(x1 = runif(80), x2 = runif(80))
  y <- X$x1 + rnorm(80, sd = 0.1)
  m <- bartMachine(X, y, num_trees = 5, num_burn_in = 10, num_iterations_after_burn_in = 20, seed = 1, verbose = FALSE)
  # vivid passes prob = TRUE; before 1.4.5 it partially matched prob_rule_class and failed its check
  expect_identical(predict(m, X[1:5, ], prob = TRUE), predict(m, X[1:5, ]))
  yc <- factor(ifelse(X$x1 > 0.5, "a", "b"))
  mc <- bartMachine(X, yc, num_trees = 5, num_burn_in = 10, num_iterations_after_burn_in = 20, seed = 1, verbose = FALSE)
  expect_identical(predict(mc, X[1:5, ], type = "class", prob_rule_class = 0.3, verbose = FALSE),
                   predict(mc, X[1:5, ], type = "class", prob_rule_class = 0.3, verbose = FALSE, prob = TRUE))
  expect_silent(predict(mc, X[1:5, ], verbose = FALSE))
})
