# num_cuts_cvs: bartMachineCV cross-validates num_cuts, the split point grid. The default, list(NULL), is the nodes'
# distinct values alone, so the default fit is the one from before num_cuts_cvs existed.

cv_cuts_data <- function(n = 90) {
  set.seed(12)
  # x1 heavy-tailed, as on the data sets where the grid helps
  X <- data.frame(x1 = exp(rnorm(n, sd = 1.5)), x2 = runif(n), x3 = runif(n))
  list(X = X, y = 3 * log(X$x1) + 5 * X$x2 + rnorm(n), folds = rep(1:3, length.out = n))
}

cv_cuts_args <- function(d, ...) {
  c(list(d$X, d$y, num_trees_cvs = 20, k_cvs = 2, nu_q_cvs = list(c(3, 0.9), c(10, 0.75)), folds_vec = d$folds,
         num_burn_in = 100, num_samples = 200, seed = 5, num_chains = 1, verbose = FALSE),
    list(...))
}

test_that("the default num_cuts_cvs gives the fit of not giving it", {
  d <- cv_cuts_data()
  default <- do.call(bartMachineCV, cv_cuts_args(d))
  explicit <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = list(NULL)))
  null <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = NULL))
  expect_identical(default$cv_stats, explicit$cv_stats)
  expect_identical(default$cv_stats, null$cv_stats)
  expect_identical(predict(default, d$X), predict(explicit, d$X))
  expect_null(default$num_cuts)
  # no num_cuts column unless num_cuts is cross-validated or set
  expect_identical(colnames(default$cv_stats),
                   c("k", "nu", "q", "num_trees", "oos_error", "% diff with lowest", "alpha"))
})

test_that("a num_cuts given through ... is used by every model, and giving it with num_cuts_cvs is an error", {
  d <- cv_cuts_data()
  via_dots <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts = 30))
  via_list <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = list(30)))
  via_vector <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = 30))
  expect_identical(via_dots$cv_stats, via_list$cv_stats)
  expect_identical(via_dots$cv_stats, via_vector$cv_stats)
  expect_identical(predict(via_dots, d$X), predict(via_list, d$X))
  expect_equal(via_dots$num_cuts, 30L)
  expect_true(all(via_dots$cv_stats[, "num_cuts"] == 30))
  expect_error(do.call(bartMachineCV, cv_cuts_args(d, num_cuts = 30, num_cuts_cvs = list(NULL, 30))), "not both")
})

test_that("a grid over num_cuts is cross-validated and the winner's num_cuts is used by the final model", {
  d <- cv_cuts_data()
  cv <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = list(NULL, 30)))
  expect_equal(nrow(cv$cv_stats), 4)
  expect_identical(colnames(cv$cv_stats)[8], "num_cuts")
  cuts <- cv$cv_stats[, "num_cuts"]
  expect_equal(sum(is.na(cuts)), 2)
  expect_equal(sum(cuts == 30, na.rm = TRUE), 2)
  expect_true(all(diff(cv$cv_stats[, "oos_error"]) >= 0))
  winner <- unname(cv$cv_stats[1, "num_cuts"])
  if (is.na(winner)) expect_null(cv$num_cuts) else expect_equal(cv$num_cuts, as.integer(winner))
  # each value's errors are those of a grid run with that num_cuts alone: the same folds and seed
  alone <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = list(30)))
  ours <- cv$cv_stats[!is.na(cv$cv_stats[, "num_cuts"]), c("k", "nu", "q", "num_trees", "oos_error"), drop = FALSE]
  theirs <- alone$cv_stats[, c("k", "nu", "q", "num_trees", "oos_error"), drop = FALSE]
  expect_identical(ours[order(ours[, "nu"]), ], theirs[order(theirs[, "nu"]), ])
})

test_that("a grid over num_cuts works for classification and with a search", {
  d <- cv_cuts_data()
  yc <- factor(ifelse(d$y > median(d$y), "a", "b"))
  cv <- bartMachineCV(d$X, yc, num_trees_cvs = 20, k_cvs = 2, num_cuts_cvs = list(NULL, 30), folds_vec = d$folds,
                      num_burn_in = 100, num_samples = 200, seed = 5, num_chains = 1, verbose = FALSE)
  expect_equal(nrow(cv$cv_stats), 2)
  s <- do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = list(NULL, 30), search = "random", search_budget = 2))
  expect_true("num_cuts" %in% names(s$cv_trials))
  expect_setequal(unique(s$cv_trials$num_cuts), c(NA, 30))
  winner <- unname(s$cv_stats[1, "num_cuts"])
  if (is.na(winner)) expect_null(s$num_cuts) else expect_equal(s$num_cuts, as.integer(winner))
})

test_that("num_cuts_cvs is validated", {
  d <- cv_cuts_data(n = 30)
  for (bad in list(list(0), list(NULL, NULL), list(30, 30), list(1.5), list("30"), list(), c(10, NA))) {
    expect_error(do.call(bartMachineCV, cv_cuts_args(d, num_cuts_cvs = bad)))
  }
})
