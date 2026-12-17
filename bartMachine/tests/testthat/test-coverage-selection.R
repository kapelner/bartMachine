# Cross-validation, variable selection and the permutation F-like tests: classification branches,
# input validation, verbose output and the plots they build.

quick_sel <- list(num_replicates = 1, num_permutations = 5, num_trees = 5)

# ---- k_fold_cv ---------------------------------------------------------------------------------------

test_that("k_fold_cv validates the response, folds and fold count", {
  d <- cov_data()
  expect_error(k_fold_cv(d$X, as.character(d$y), k_folds = 2), "must be either numeric")
  expect_error(
    k_fold_cv(d$X, d$y, folds_vec = rep(c(1, 2), length.out = nrow(d$X))),
    "folds_vec must be"
  )
  expect_error(k_fold_cv(d$X, d$y, k_folds = 500), "number of folds must be at least 2")
})

test_that("k_fold_cv supports leave-one-out and preset folds for regression", {
  d <- cov_data(n = 15)
  loo <- k_fold_cv(d$X, d$y, k_folds = Inf, num_trees = 5, num_burn_in = 5,
                   num_samples = 10)
  expect_length(loo$y_hat, 15)
  expect_equal(sort(unique(loo$folds)), 1:15)

  folds <- rep(1:3L, length.out = 15)
  preset <- k_fold_cv(d$X, d$y, folds_vec = folds, num_trees = 5, num_burn_in = 5,
                      num_samples = 10)
  expect_equal(preset$folds, folds)
  expect_true(is.finite(preset$rmse))
})

test_that("k_fold_cv runs classification and reports a confusion matrix", {
  d <- cov_data(classification = TRUE)
  out <- capture.output(
    cv <- k_fold_cv(d$X, d$y, k_folds = 2, num_trees = 5, num_burn_in = 5,
                    num_samples = 10, verbose = TRUE)
  )
  expect_match(paste(out, collapse = ""), "\\.")
  expect_equal(dim(cv$confusion_matrix), c(3, 3))
  expect_equal(sum(cv$confusion_matrix[1:2, 1:2]), nrow(d$X))
  expect_gte(cv$misclassification_error, 0)
  expect_lte(cv$misclassification_error, 1)
  expect_length(cv$phat, nrow(d$X))
})

# ---- var_selection_by_permute --------------------------------------------------------------------------

test_that("var_selection_by_permute handles classification models", {
  mc <- cov_class_model()
  out <- capture.output(
    vs <- do.call(var_selection_by_permute, c(list(mc, plot = FALSE, verbose = TRUE), quick_sel))
  )
  txt <- paste(out, collapse = "")
  expect_match(txt, "\\.\\.\\.")
  expect_equal(dim(vs$permute_mat), c(5, mc$p))
  expect_setequal(names(vs$var_true_props_avg), mc$training_data_features)
})

test_that("var_selection_by_permute builds (and prints) its two diagnostic plots", {
  # many pure-noise columns and tiny forests: some inclusion proportions come out 0 and get omitted with a warning
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(matrix(runif(n * 12), ncol = 12))
  y <- 3 * X[, 1] + 2 * X[, 2] + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y, num_trees = 3)

  res <- suppressWarnings(
    do.call(var_selection_by_permute, c(list(m, plot = TRUE, verbose = FALSE, num_var_plot = 4), quick_sel))
  )
  expect_true(is.list(res))
  expect_equal(ncol(res$permute_mat), m$p)

  with_plot_device({
    res_v <- suppressWarnings(
      do.call(var_selection_by_permute, c(list(m, plot = TRUE, verbose = TRUE), quick_sel))
    )
  })
  expect_true(all(c("important_vars_local_names", "important_vars_global_se_col_nums") %in% names(res_v)))
})

test_that("var_selection_by_permute plots a classification model too", {
  mc <- cov_class_model()
  with_plot_device({
    res <- suppressWarnings(
      do.call(var_selection_by_permute, c(list(mc, plot = TRUE, verbose = FALSE), quick_sel))
    )
  })
  expect_true(is.numeric(res$var_true_props_avg))
})

test_that("the constant of the simultaneous band is inside its bracket and has the coverage asked for", {
  set.seed(BART_TESTS$seed)
  permuted <- matrix(abs(rnorm(800)), nrow = 200)
  s <- bartMachine:::bart_select_variables_cpp(rbind(colMeans(permuted), permuted), 0.05)
  expect_gt(s$global_se_constant, 1)
  expect_lt(s$global_se_constant, 20)
  standardized <- scale(permuted)
  expect_equal(mean(apply(standardized, 1, max) <= s$global_se_constant), 0.95, tolerance = 0.02)
  expect_equal(s$permuted_se, matrixStats::colSds(permuted))
  expect_equal(s$local_cutoff, unname(apply(permuted, 2, quantile, 0.95)))
  expect_equal(s$global_max_cutoff, unname(quantile(apply(permuted, 1, max), 0.95)))
})

# ---- var_selection_by_permute_cv ---------------------------------------------------------------------

test_that("var_selection_by_permute_cv validates folds", {
  m <- cov_reg_model()
  expect_error(var_selection_by_permute_cv(m, k_folds = 2, folds_vec = rep(c(1, 2), length.out = m$n),
                                           verbose = FALSE), "folds_vec must be")
  expect_error(var_selection_by_permute_cv(m, k_folds = 500, verbose = FALSE),
               "number of folds must be at least 2")
})

test_that("var_selection_by_permute_cv narrates its progress when verbose", {
  m <- cov_reg_model()
  out <- capture.output(
    cv <- do.call(var_selection_by_permute_cv, c(
      list(m, k_folds = 2, num_trees_final = 5, verbose = TRUE), quick_sel
    ))
  )
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "in 2 folds")
  expect_match(txt, "final")
  expect_true(cv$best_method %in% c("important_vars_local_names", "important_vars_global_max_names",
                                    "important_vars_global_se_names"))
})

# ---- cov_importance_test / linearity_test -----------------------------------------------------------------

test_that("cov_importance_test titles itself by covariate names and counts", {
  d <- cov_data(p = 5)
  m <- cov_fit(d$X, d$y)

  by_name <- capture.output(
    res_name <- cov_importance_test(m, covariates = "X1", num_permutations = 4, plot = FALSE, verbose = TRUE)
  )
  expect_match(by_name[1], "importance of covariate\\(s\\): X1")
  expect_match(paste(by_name, collapse = "\n"), "p_val")

  many <- capture.output(
    res_many <- cov_importance_test(m, covariates = 1:4, num_permutations = 4, plot = FALSE, verbose = TRUE)
  )
  expect_match(many[1], "importance of 4 covariates")

  omnibus <- capture.output(
    cov_importance_test(m, num_permutations = 4, plot = FALSE, verbose = TRUE)
  )
  expect_match(omnibus[1], "omnibus test")
  expect_true(res_name$pval >= 0 && res_name$pval <= 1)
  expect_length(res_many$permutation_samples_of_error, 4)
})

test_that("cov_importance_test returns its histogram as an attribute", {
  m <- cov_reg_model()
  res <- cov_importance_test(m, covariates = 1, num_permutations = 10, plot = TRUE, verbose = FALSE)
  expect_s3_class(attr(res, "plot"), "ggplot")

  with_plot_device({
    out <- capture.output(
      res_v <- cov_importance_test(m, covariates = 1, num_permutations = 10, plot = TRUE, verbose = TRUE)
    )
  })
  expect_s3_class(attr(res_v, "plot"), "ggplot")
})

test_that("cov_importance_test works for classification models, with and without plots", {
  mc <- cov_class_model()
  out <- capture.output(
    res <- cov_importance_test(mc, covariates = 1, num_permutations = 3, plot = FALSE, verbose = TRUE)
  )
  expect_match(paste(out, collapse = ""), "\\.\\.\\.")
  expect_length(res$permutation_samples_of_error, 3)

  res_name <- cov_importance_test(mc, covariates = "X1", num_permutations = 3, plot = TRUE, verbose = FALSE)
  expect_s3_class(attr(res_name, "plot"), "ggplot")

  res_omni <- cov_importance_test(mc, num_permutations = 3, plot = FALSE, verbose = FALSE)
  expect_true(res_omni$pval >= 0 && res_omni$pval <= 1)
})

test_that("cov_importance_test breaks long verbose runs onto new lines", {
  mc <- cov_class_model(num_trees = 3, num_burn_in = 2, num_samples = 2)
  out <- capture.output(
    cov_importance_test(mc, covariates = 1, num_permutations = 50, plot = FALSE, verbose = TRUE)
  )
  # one dot per permutation, with a line break after the 50th
  dot_lines <- out[grepl("^\\.+$", out)]
  expect_equal(sum(nchar(dot_lines)), 50)
})

test_that("cov_importance_test permutes a whole factor when given its name", {
  set.seed(BART_TESTS$seed)
  n <- 40
  X <- data.frame(x1 = runif(n), f = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
  y <- X$x1 + (X$f == "a") + rnorm(n, sd = 0.1)
  m <- cov_fit(X, y)
  # "f" is not a dummy column of the design matrix, so the Java fast path is skipped
  res <- cov_importance_test(m, covariates = "f", num_permutations = 3, plot = FALSE, verbose = FALSE)
  expect_length(res$permutation_samples_of_error, 3)
})

test_that("linearity_test accepts a user-supplied linear model and checks its inputs", {
  d <- cov_data()
  lin <- lm(y ~ ., data = cbind(d$X, y = d$y))
  res <- linearity_test(
    lin_mod = lin, X = d$X, y = d$y,
    num_permutations = 3, plot = FALSE,
    num_trees = 5, num_burn_in = 5, num_samples = 10, verbose = FALSE
  )
  expect_true(res$pval >= 0 && res$pval <= 1)
  expect_error(linearity_test(num_permutations = 3, plot = FALSE, verbose = FALSE),
               "both X and y must be provided")
  expect_error(linearity_test(X = d$X, num_permutations = 3, plot = FALSE, verbose = FALSE),
               "both X and y must be provided")
})
