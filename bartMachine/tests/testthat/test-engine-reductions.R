# Sums and means in the R layer are done by the engine (bart_reduce_cpp: plain double sums in index order, the same bits on every
# platform; R's sum, mean, rowMeans and colMeans add in long double). They agree with R's to rounding.

test_that("the engine's sums and means agree with R's to 1e-12 relative, keep names and skip NA on request", {
  set.seed(1)
  x <- matrix(rnorm(200 * 7, mean = 3, sd = 10), 200, 7, dimnames = list(paste0("r", 1 : 200), paste0("c", 1 : 7)))
  expect_equal(bartMachine:::engine_row_means(x), rowMeans(x), tolerance = 1e-12)
  expect_equal(bartMachine:::engine_col_means(x), colMeans(x), tolerance = 1e-12)
  expect_equal(bartMachine:::engine_col_sums(x), colSums(x), tolerance = 1e-12)
  expect_equal(bartMachine:::engine_mean(x[, 1]), mean(x[, 1]), tolerance = 1e-12)
  expect_equal(bartMachine:::engine_sum(x[, 2]), sum(x[, 2]), tolerance = 1e-12)
  expect_identical(names(bartMachine:::engine_col_means(x)), colnames(x))
  x[c(3, 50), 2] <- NA
  x[7, 5] <- NaN
  expect_equal(bartMachine:::engine_col_means(x, na_rm = TRUE), colMeans(x, na.rm = TRUE), tolerance = 1e-12)
  expect_equal(bartMachine:::engine_mean(x[, 2], na_rm = TRUE), mean(x[, 2], na.rm = TRUE), tolerance = 1e-12)
  expect_true(is.na(bartMachine:::engine_col_means(x)[2]))
  expect_true(is.nan(bartMachine:::engine_mean(c(NA_real_, NA_real_), na_rm = TRUE)))
  #integers (tree depths, numbers of nodes) are exact
  counts <- matrix(sample(0 : 20, 60, replace = TRUE), 10)
  expect_identical(bartMachine:::engine_row_means(counts) * 6, as.numeric(rowSums(counts)))
  #a plain double sum in index order, not a long double one
  v <- c(1, 1e-16, 1e-16, -1)
  expect_identical(bartMachine:::engine_sum(v), ((1 + 1e-16) + 1e-16) - 1)
})

test_that("results computed with the engine's reductions agree with R's to 1e-12", {
  set.seed(2)
  n <- 120
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  y <- 3 * X$x1 + X$x2 + rnorm(n, sd = 0.3)
  m <- bartMachine(X, y, num_trees = 10, num_burn_in = 20, num_samples = 50, seed = 4, num_chains = 1, verbose = FALSE)
  pd <- pd_plot(m, j = "x1", verbose = FALSE)
  expect_equal(pd$bart_avg_predictions_by_quantile, rowMeans(pd$bart_avg_predictions_by_quantile_by_gibbs), tolerance = 1e-12)
  expect_equal(bartMachine:::sigsq_est(m), mean(bartMachine:::get_sigsqs_after_burn_in(m)), tolerance = 1e-12)
  imp <- investigate_var_importance(m, num_replicates = 2, num_trees = 10, plot = FALSE, verbose = FALSE)
  expect_equal(sum(imp$avg_var_props), 1, tolerance = 1e-12)
  yc <- factor(ifelse(y > median(y), "hi", "lo"))
  mc <- bartMachine(X, yc, num_trees = 10, num_burn_in = 20, num_samples = 50, seed = 4, num_chains = 1, verbose = FALSE)
  expect_equal(mc$misclassification_error, round(mean(as.character(mc$y_hat_train) != as.character(yc)), 3), tolerance = 1e-12)
  yo <- cut(y, quantile(y, c(0, 1 / 3, 2 / 3, 1)), include.lowest = TRUE, labels = c("low", "mid", "high"), ordered_result = TRUE)
  mo <- bartMachine(X, yo, num_trees = 10, num_burn_in = 20, num_samples = 50, seed = 4, num_chains = 1, verbose = FALSE)
  expect_equal(mo$pred_type, "ordinal")
  expect_equal(mo$misclassification_error, mean(as.character(mo$y_hat_train) != as.character(yo)), tolerance = 1e-12)
})
