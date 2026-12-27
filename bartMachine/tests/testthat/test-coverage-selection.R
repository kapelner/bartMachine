# Cross-validation, variable selection and the permutation F-like tests: classification branches,
# input validation, verbose output and the plots they build.

quick_sel <- list(num_replicates = 1, num_permutations = 5, num_trees = 5, alpha = 0.2)

# ---- k_fold_cv ---------------------------------------------------------------------------------------

test_that("k_fold_cv validates the response, folds and fold count", {
  d <- cov_data()
  expect_error(k_fold_cv(d$X, as.character(d$y), k_folds = 2), "y must be numeric or a factor")
  expect_error(
    k_fold_cv(d$X, d$y, folds_vec = rep(c(1, 2), length.out = nrow(d$X))),
    "folds_vec must give the fold of each row"
  )
  expect_error(k_fold_cv(d$X, d$y, k_folds = 500), "k_folds must be at least 2")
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

# The cutoffs on matrices of made-up proportions: row 1 holds those of the data, the others those of permuted responses
select_from <- function(props, alpha = 0.05) bartMachine:::bart_select_variables_cpp(props, alpha)

test_that("a predictor is selected if few enough null proportions are at least as large, counting the observed one", {
  set.seed(BART_TESTS$seed)
  # (1 + b) / (B + 1) <= alpha, with b of the B null values at least as large. The shares with a rounding error on either side of a
  # whole number (0.07 * 100 > 7, 0.29 * 100 < 29) are among the cases
  for (case in list(c(100, 0.05, 4), c(99, 0.05, 4), c(19, 0.05, 0), c(40, 0.05, 1), c(99, 0.07, 6), c(99, 0.29, 28), c(19, 0.1, 1), c(9, 0.1, 0))) {
    B <- case[1]; alpha <- case[2]; largest_b <- case[3]
    null <- sample(B) / (B + 1)
    for (b in 0:(largest_b + 2)) {
      # between the b-th and the next largest null value, or equal to the b-th: ties count against the predictor
      for (observed in c((B + 0.5 - b) / (B + 1), if (b > 0) (B + 1 - b) / (B + 1))) {
        s <- select_from(cbind(c(observed, null)), alpha)
        label <- sprintf("B = %d, alpha = %g, b = %d", B, alpha, b)
        expect_identical(length(s$local) == 1, b <= largest_b, label = label)
        expect_identical(length(s$global_max) == 1, b <= largest_b, label = label)
        expect_identical(length(s$global_se) == 1, b <= largest_b && observed > mean(null), label = label)
      }
    }
  }
})

test_that("the cutoffs are order statistics of the null values", {
  set.seed(BART_TESTS$seed)
  permuted <- matrix(abs(rnorm(800)), nrow = 200)
  s <- select_from(rbind(colMeans(permuted), permuted))
  # alpha (B + 1) = 10.05: at most 9 null values are as large as a selected one, so the 10th largest is the cutoff
  tenth_largest <- function(v) sort(v, decreasing = TRUE)[10]
  expect_identical(s$local_cutoff, apply(permuted, 2, tenth_largest))
  expect_identical(s$global_max_cutoff, tenth_largest(apply(permuted, 1, max)))
  # each row standardized by the others, with a floor for the standard deviations
  all_rows <- rbind(colMeans(permuted), permuted)
  expect_equal(s$se_floor, mean(apply(all_rows, 2, sd)))
  z <- t(vapply(seq_len(nrow(all_rows)), function(i) { others <- all_rows[-i, ]; (all_rows[i, ] - colMeans(others)) / pmax(apply(others, 2, sd), s$se_floor) }, numeric(4)))
  expect_equal(s$global_se_constant, tenth_largest(apply(z[-1, ], 1, max)))
  expect_equal(s$permuted_mean, colMeans(permuted))
  expect_equal(s$permuted_se, matrixStats::colSds(permuted))
})

test_that("the rules select useless predictors at most at the rate alpha", {
  # Under the null hypothesis each of the B + 1 rows is equally likely to be the one of the data. So each row of a matrix plays the data once:
  # the share of the rows for which a rule selects is its exact error rate, given the values
  set.seed(BART_TESTS$seed)
  alpha <- 0.05
  error_rates <- function(props) {
    chosen <- lapply(seq_len(nrow(props)), function(i) select_from(rbind(props[i, ], props[-i, , drop = FALSE]), alpha))
    c(local = max(tabulate(unlist(lapply(chosen, `[[`, "local")) + 1, ncol(props))) / nrow(props),
      global_max = mean(lengths(lapply(chosen, `[[`, "global_max")) > 0), global_se = mean(lengths(lapply(chosen, `[[`, "global_se")) > 0))
  }
  for (B in c(19, 40, 99, 100)) for (kind in c("continuous", "ties", "equal", "rare")) {
    rates <- replicate(5, {
      splits <- matrix(rexp((B + 1) * 6), ncol = 6)
      if (kind == "ties") splits <- matrix(rpois((B + 1) * 6, 3) + 1, ncol = 6)
      if (kind == "equal") splits[] <- 1
      if (kind == "rare") splits[, 3:6] <- rpois((B + 1) * 4, 0.02) # predictors that almost no model splits on
      error_rates(if (kind == "ties") splits / 50 else splits / rowSums(splits))
    })
    expect_lte(max(rates["local", ]), alpha, label = paste("local rule,", kind, "values, B =", B))
    expect_lte(max(rates["global_max", ]), alpha, label = paste("global max rule,", kind, "values, B =", B))
    expect_lte(max(rates["global_se", ]), alpha, label = paste("global SE rule,", kind, "values, B =", B))
    if (kind == "continuous") {  # and no lower than it needs to be
      expect_equal(unname(rates["global_se", ]), rep(floor(alpha * (B + 1) + 1e-8) / (B + 1), 5))
      expect_equal(unname(rates["global_max", ]), rep(floor(alpha * (B + 1) + 1e-8) / (B + 1), 5))
    }
  }
})

test_that("with too few permutations for alpha nothing is selected, and the cutoffs say so", {
  props <- rbind(c(0.9, 0.1, 0), cbind((1:18) / 100, (18:1) / 100, 0))  # 1 / (18 + 1) > 0.05
  s <- select_from(props)
  expect_length(c(s$local, s$global_max, s$global_se), 0)
  expect_identical(c(s$local_cutoff, s$global_max_cutoff, s$global_se_constant), rep(Inf, 5))
  # also a predictor that no permuted model splits on
  expect_length(unlist(select_from(rbind(0.5, matrix(0, 18, 1)))[c("local", "global_max", "global_se")]), 0)
  # alpha = 1 and 0
  expect_setequal(select_from(props, 1)$local, 0:1)
  expect_length(select_from(props, 0)$local, 0)
})

test_that("var_selection_by_permute and its cross-validation warn about too few permutations, and still plot", {
  m <- cov_reg_model()
  few <- list(m, num_replicates = 1, num_permutations = 5, num_trees = 5)
  warnings <- testthat::capture_warnings(with_plot_device({
    res <- do.call(var_selection_by_permute, c(few, verbose = TRUE))
  }))
  expect_match(warnings, "no variable can be selected with num_permutations = 5 and alpha = 0.05: use at least 19", all = FALSE)
  expect_true(all(grepl("no variable can be selected|omitted from plots", warnings)))
  expect_length(unlist(res[1:6]), 0)
  # once, though the cross-validation calls the selection at its end
  warnings <- testthat::capture_warnings(cv <- do.call(var_selection_by_permute_cv, c(few, k_folds = 2, num_trees_final = 5, verbose = FALSE)))
  expect_length(warnings, 1)
  expect_match(warnings, "no variable can be selected")
  expect_length(cv$important_vars_cv, 0)
})

# ---- var_selection_by_permute_cv ---------------------------------------------------------------------

test_that("var_selection_by_permute_cv validates folds", {
  m <- cov_reg_model()
  expect_error(var_selection_by_permute_cv(m, k_folds = 2, folds_vec = rep(c(1, 2), length.out = m$n),
                                           verbose = FALSE), "folds_vec must give the fold of each row")
  expect_error(var_selection_by_permute_cv(m, k_folds = 500, verbose = FALSE),
               "k_folds must be at least 2")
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
               "Give lin_mod, or both X and y")
  expect_error(linearity_test(X = d$X, num_permutations = 3, plot = FALSE, verbose = FALSE),
               "Give lin_mod, or both X and y")
})

test_that("the global SE rule finds a useful predictor although others are almost never split on", {
  set.seed(BART_TESTS$seed)
  permuted <- cbind(matrix(rnorm(400, 0.2, 0.02), 100), matrix(0, 100, 20))
  permuted[cbind(1:20, 5:24)] <- 0.01 # each of these has one split in one permuted model
  s <- select_from(rbind(c(0.2, 0.3, rep(0.2, 2), rep(0, 20)), permuted))
  expect_identical(s$global_se, 1L)
  # a rarely used predictor is selected by its own scale, where the global max rule cannot find it
  s <- select_from(rbind(c(rep(0.2, 4), 0.15, rep(0, 19)), permuted))
  expect_identical(s$global_se, 4L)
  expect_length(s$global_max, 0)
})
