# sample_k_cvs and sparse_cvs: bartMachineCV cross-validates whether k is drawn and whether the split probabilities are sparse. Neither
# is by default, so the default fit is the one from before they existed.

cv_flags_data <- function(n = 90) {
  set.seed(21)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n), x4 = runif(n))
  list(X = X, y = 3 * X$x1 - 2 * X$x2 + rnorm(n, sd = 0.5), folds = rep(1:3, length.out = n))
}

cv_flags <- function(d, ..., y = d$y, k_cvs = c(2, 5)) {
  args <- list(d$X, y, num_trees_cvs = 20, k_cvs = k_cvs, folds_vec = d$folds, num_burn_in = 50, num_samples = 100, seed = 5,
    num_chains = 1, verbose = FALSE, ...)
  if (is.numeric(y)) args$nu_q_cvs <- list(c(3, 0.9))
  do.call(bartMachineCV, args)
}
settings <- c("k", "nu", "q", "num_trees", "oos_error")
rows_of_all <- function(cv) {
  m <- cv$cv_stats[, settings, drop = FALSE]
  m[order(m[, "k"]), , drop = FALSE]
}
rows_of <- function(cv, column, value) {
  m <- cv$cv_stats[cv$cv_stats[, column] == value, settings, drop = FALSE]
  m[order(m[, "k"]), , drop = FALSE]
}

test_that("without them, or with NULL, nothing changes and there are no new columns", {
  d <- cv_flags_data()
  default <- cv_flags(d)
  null <- cv_flags(d, sample_k_cvs = NULL, sparse_cvs = NULL)
  expect_identical(default$cv_stats, null$cv_stats)
  expect_identical(predict(default, d$X), predict(null, d$X))
  expect_identical(colnames(default$cv_stats), c("k", "nu", "q", "num_trees", "oos_error", "% diff with lowest", "alpha"))
})

test_that("one value is the argument of bartMachine, and giving both is an error", {
  d <- cv_flags_data()
  expect_identical(cv_flags(d, sparse_cvs = FALSE)$cv_stats, cv_flags(d, sparse = FALSE)$cv_stats)
  expect_identical(cv_flags(d, sample_k_cvs = TRUE, k_cvs = NULL)$cv_stats, cv_flags(d, sample_k = TRUE, k_cvs = NULL)$cv_stats)
  expect_error(cv_flags(d, sparse = TRUE, sparse_cvs = c(TRUE, FALSE)), "not both")
  expect_error(cv_flags(d, sample_k = TRUE, sample_k_cvs = c(TRUE, FALSE)), "not both")
})

test_that("sparse_cvs is crossed with the grid and gives the errors of each value alone", {
  d <- cv_flags_data()
  cv <- cv_flags(d, sparse_cvs = c(TRUE, FALSE))
  expect_equal(nrow(cv$cv_stats), 4)
  expect_identical(colnames(cv$cv_stats)[8], "sparse")
  expect_identical(rows_of(cv, "sparse", 1), rows_of_all(cv_flags(d, sparse = TRUE)))
  expect_identical(rows_of(cv, "sparse", 0), rows_of_all(cv_flags(d, sparse = FALSE)))
  expect_true(all(diff(cv$cv_stats[, "oos_error"]) >= 0))
  expect_identical(cv$sparse, unname(cv$cv_stats[1, "sparse"]) == 1)
  # the final model is the one with the winning setting
  best <- cv$cv_stats[1, ]
  alone <- bartMachine(d$X, d$y, num_trees = 20, k = best[["k"]], nu = 3, q = 0.9, sparse = best[["sparse"]] == 1, num_burn_in = 50,
    num_samples = 100, seed = 5, num_chains = 1, verbose = FALSE)
  expect_identical(predict(cv, d$X), predict(alone, d$X))
})

test_that("a drawn k is one more setting, whatever the grid of k", {
  d <- cv_flags_data()
  cv <- cv_flags(d, sample_k_cvs = c(FALSE, TRUE))
  expect_equal(nrow(cv$cv_stats), 3)
  expect_identical(colnames(cv$cv_stats)[8], "sample_k")
  expect_identical(rows_of(cv, "sample_k", 0), rows_of_all(cv_flags(d, sample_k = FALSE)))
  expect_identical(rows_of(cv, "sample_k", 1), rows_of_all(cv_flags(d, sample_k = TRUE, k_cvs = 2)))
  expect_identical(isTRUE(cv$sample_k), unname(cv$cv_stats[1, "sample_k"]) == 1)
  # the default grids of k, with the drawn one: 3 + 1
  expect_equal(nrow(cv_flags(d, sample_k_cvs = c(FALSE, TRUE), k_cvs = NULL)$cv_stats), 4)
  yc <- factor(ifelse(d$y > median(d$y), "a", "b"))
  two <- cv_flags(d, y = yc, sample_k_cvs = c(FALSE, TRUE), k_cvs = NULL)
  expect_setequal(two$cv_stats[two$cv_stats[, "sample_k"] == 0, "k"], c(0.5, 1, 2))
  expect_equal(sum(two$cv_stats[, "sample_k"]), 1)
})

test_that("both together, with num_cuts_cvs, a search and what is printed", {
  d <- cv_flags_data()
  cv <- cv_flags(d, sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE), num_cuts_cvs = list(NULL, 20))
  expect_equal(nrow(cv$cv_stats), 12)
  expect_identical(colnames(cv$cv_stats)[8:10], c("num_cuts", "sample_k", "sparse"))
  s <- cv_flags(d, sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE), search = "random", search_budget = 2)
  # where k is drawn nothing is left to vary here, so there is one trial instead of two
  expect_equal(unname(c(table(s$cv_trials$sample_k, s$cv_trials$sparse))), c(2L, 1L, 2L, 1L))
  expect_true(all(s$cv_trials$k[s$cv_trials$sample_k] == 2))
  said <- capture.output(bartMachineCV(d$X, d$y, num_trees_cvs = 20, k_cvs = 5, nu_q_cvs = list(c(3, 0.9)), folds_vec = d$folds, num_burn_in = 20,
    num_samples = 40, seed = 5, num_chains = 1, sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE), verbose = TRUE))
  expect_equal(sum(grepl("CV try: k: 5 .* sample_k: FALSE sparse: (TRUE|FALSE)", said)), 2)
  expect_equal(sum(grepl("CV try: k: 2 .* sample_k: TRUE sparse: (TRUE|FALSE)", said)), 2)
  expect_equal(sum(grepl("CV win: .* sample_k: ", said)), 1)
})

test_that("ordinal models take them, multiclass models do not, and they are validated", {
  d <- cv_flags_data()
  cut3 <- cut(d$y, quantile(d$y, 0:3 / 3), include.lowest = TRUE, labels = c("low", "mid", "high"))
  o <- cv_flags(d, y = factor(cut3, ordered = TRUE), sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE), k_cvs = 2)
  expect_equal(nrow(o$cv_stats), 4)
  expect_error(cv_flags(d, y = factor(cut3, ordered = TRUE), sample_k_cvs = c(FALSE, TRUE), k_cvs = NULL, ordinal_link = "cloglog"), "no effect")
  expect_error(cv_flags(d, y = cut3, sparse_cvs = c(TRUE, FALSE)), "not available for multiclass")
  expect_error(cv_flags(d, y = cut3, sample_k_cvs = c(TRUE, FALSE)), "not available for multiclass")
  for (bad in list(c(TRUE, TRUE), NA, 1, "TRUE", logical(0))) {
    expect_error(cv_flags(d, sparse_cvs = bad))
    expect_error(cv_flags(d, sample_k_cvs = bad))
  }
})
