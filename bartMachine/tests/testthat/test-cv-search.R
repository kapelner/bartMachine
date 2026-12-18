# bartMachineCV(search = "random", "halving" or "bayesopt"): the engine's search is tested in cpp_tests/test_search.cpp, here what R makes of it

search_data <- function(n = 120, classes = FALSE) {
  set.seed(4)
  X <- data.frame(x1 = runif(n), x2 = runif(n), g = factor(sample(c("a", "b"), n, TRUE)))
  y <- 3 * X$x1 + (X$g == "a") + rnorm(n, 0, 0.3)
  list(X = X, y = if (classes) factor(ifelse(y > median(y), "yes", "no"), levels = c("yes", "no")) else y)
}
quick_cv <- function(d, ...) {
  bartMachineCV(d$X, d$y, num_trees_cvs = c(5, 20), k_folds = 3, num_burn_in = 45, num_samples = 180, seed = 3, verbose = FALSE, ...)
}
SEARCHES <- c("random", "halving", "bayesopt")

test_that("the searches stay in the ranges, keep every trial, and refit the best setting", {
  for (classes in c(FALSE, TRUE)) {
    d <- search_data(classes = classes)
    for (search in SEARCHES) {
      m <- quick_cv(d, search = search, search_budget = 6, sample_k = FALSE) #a fixed k, so that classification searches k too
      trials <- m$cv_trials
      expect_s3_class(trials, "data.frame")
      expect_named(trials, c("k", "nu", "q", "alpha", "num_trees", "share", "oos_error", "round"))
      ks <- if (classes) c(0.5, 2) else c(2, 5)
      expect_true(all(trials$k >= ks[1] & trials$k <= ks[2] & trials$num_trees >= 5 & trials$num_trees <= 20))
      expect_true(all(trials$num_trees == round(trials$num_trees)))
      if (classes) expect_length(unique(trials$nu), 1) else expect_true(all(trials$nu >= 3 & trials$nu <= 10 & trials$q >= 0.75 & trials$q <= 0.99))
      expect_true(all(trials$alpha == 0.95))
      expect_equal(if (search == "halving") c(table(trials$share)) else nrow(trials), if (search == "halving") c(18, 6, 2) else 6, ignore_attr = TRUE)
      # the winner has full chains, the smallest error among those, and is the model returned
      full <- trials[trials$share == 1, ]
      best <- full[which.min(full$oos_error), ]
      expect_identical(unname(m$cv_stats[1, "oos_error"]), best$oos_error)
      expect_equal(unlist(m[c("k", "num_trees", "alpha")]), unlist(best[c("k", "num_trees", "alpha")]))
      if (!classes) expect_equal(c(m$nu, m$q), c(best$nu, best$q))
      # every setting once in cv_stats, those with full chains first
      expect_equal(nrow(m$cv_stats), nrow(unique(trials[c("k", "nu", "q", "num_trees", "alpha")])))
      expect_setequal(m$cv_stats[seq_len(nrow(full)), "oos_error"], full$oos_error)
      expect_identical(colnames(m$cv_stats), c("k", "nu", "q", "num_trees", "oos_error", "% diff with lowest", "alpha"))
    }
  }
})

test_that("a trial of full length has the error that k_fold_cv gives for its setting", {
  d <- search_data()
  m <- quick_cv(d, search = "random", search_budget = 3)
  for (i in 1:3) {
    s <- m$cv_trials[i, ]
    cv <- k_fold_cv(d$X, d$y, k_folds = 3, folds_vec = m$folds, k = s$k, nu = s$nu, q = s$q, num_trees = s$num_trees, num_burn_in = 45, num_samples = 180, seed = 3)
    expect_identical(cv$rmse, s$oos_error)
  }
  d <- search_data(classes = TRUE)
  for (loss in c("Brier", "Log", "misclassification")) {
    m <- quick_cv(d, search = "random", search_budget = 2, loss_function = loss)
    s <- m$cv_trials[1, ]
    cv <- k_fold_cv(d$X, d$y, k_folds = 3, folds_vec = m$folds, k = s$k, num_trees = s$num_trees, num_burn_in = 45, num_samples = 180, seed = 3)
    expect_equal(s$oos_error, switch(loss, Brier = cv$brier_score, Log = cv$log_loss, misclassification = mean(cv$y_hat != d$y)))
  }
})

test_that("searches are reproducible with a seed, on any number of cores, and differ between seeds", {
  d <- search_data()
  cores <- bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
  for (search in SEARCHES) {
    set_bart_machine_num_cores(1, verbose = FALSE)
    one <- quick_cv(d, search = search, search_budget = 6)$cv_trials
    set_bart_machine_num_cores(3, verbose = FALSE)
    expect_identical(quick_cv(d, search = search, search_budget = 6)$cv_trials, one)
  }
  fit <- function() bartMachineCV(d$X, d$y, k_folds = 3, num_burn_in = 10, num_samples = 20, search = "random", search_budget = 2, verbose = FALSE)$cv_trials$k
  set.seed(1); first <- fit()
  set.seed(1); expect_identical(fit(), first)
  expect_false(identical(fit(), first))
})

test_that("the budget defaults to the size of the grid, alpha can be searched, and one point needs no search", {
  d <- search_data()
  m <- quick_cv(d, k_cvs = c(1, 3), nu_q_cvs = list(c(3, 0.9)), alpha_cvs = c(0.5, 0.95), search = "random")
  expect_equal(nrow(m$cv_trials), 8) # 2 x 2 x 1 x 2
  expect_true(all(m$cv_trials$nu == 3 & m$cv_trials$q == 0.9))
  expect_gt(length(unique(m$cv_trials$alpha)), 4)
  one <- bartMachineCV(d$X, d$y, num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 3, num_burn_in = 10, num_samples = 20, seed = 1,
                       search = "bayesopt", search_budget = 9, verbose = FALSE)
  expect_equal(nrow(one$cv_trials), 1)
})

test_that("the grid is as before and wrong arguments are errors", {
  d <- search_data()
  expect_null(quick_cv(d, k_cvs = 2)$cv_trials)
  expect_error(quick_cv(d, search_budget = 5), "search_budget")
  expect_error(quick_cv(d, search = "annealing"), "search")
  expect_error(quick_cv(d, search = "random", search_budget = 0), "search_budget")
  expect_output(bartMachineCV(d$X, d$y, num_trees_cvs = 5, k_folds = 2, num_burn_in = 5, num_samples = 10, search = "random", search_budget = 2, verbose = TRUE),
                "searches \\(random\\) with the work of 2 settings")
})

test_that("cv_chain_share shortens the chains of the comparison only", {
  for (classes in c(FALSE, TRUE)) {
    d <- search_data(classes = classes)
    m <- bartMachineCV(d$X, d$y, num_trees_cvs = 5, k_cvs = c(1, 2), nu_q_cvs = if (classes) NULL else list(c(3, 0.9)), k_folds = 3, num_burn_in = 60, num_samples = 300, num_chains = 2,
                       seed = 3, verbose = FALSE, cv_chain_share = 1 / 3)
    expect_equal(c(m$num_burn_in, m$num_iterations_after_burn_in), c(60, 300))
    short <- k_fold_cv(d$X, d$y, k_folds = 3, folds_vec = m$folds, k = m$k, num_trees = 5, num_burn_in = 20, num_samples = 100, num_chains = 2, seed = 3)
    expect_identical(unname(m$cv_stats[1, "oos_error"]), if (classes) short$brier_score else short$rmse)
    trials <- bartMachineCV(d$X, d$y, num_trees_cvs = 5, k_cvs = c(1, 2), nu_q_cvs = if (classes) NULL else list(c(3, 0.9)), k_folds = 3, num_burn_in = 60, num_samples = 300, num_chains = 2,
                            seed = 3, verbose = FALSE, cv_chain_share = 1 / 3, search = "random", search_budget = 2)$cv_trials
    short <- k_fold_cv(d$X, d$y, k_folds = 3, folds_vec = m$folds, k = trials$k[1], num_trees = 5, num_burn_in = 20, num_samples = 100, num_chains = 2, seed = 3)
    expect_identical(trials$oos_error[1], if (classes) short$brier_score else short$rmse)
  }
  d <- search_data()
  expect_error(quick_cv(d, cv_chain_share = 0), "cv_chain_share")
  expect_error(quick_cv(d, cv_chain_share = 1.5), "cv_chain_share")
})

test_that("share_models = FALSE builds models for every setting, as k_fold_cv does", {
  set.seed(4)
  X <- data.frame(a = runif(60), b = runif(60))
  y <- 3 * X$a + rnorm(60, sd = 0.4)
  folds <- rep(1:3, 20)
  pairs <- list(c(3, 0.9), c(10, 0.75))
  #fixed split weights: with these draws of sigma^2 the reweighting is used (with sparse = TRUE its weights are too uneven here)
  cv <- function(...) bartMachineCV(X, y, num_trees_cvs = 10, k_cvs = 2, nu_q_cvs = pairs, folds_vec = folds, num_burn_in = 50, num_samples = 200, seed = 6, verbose = FALSE, sparse = FALSE, ...)
  apart <- cv(share_models = FALSE)$cv_stats
  for (pair in pairs) {
    own <- k_fold_cv(X, y, folds_vec = folds, num_trees = 10, k = 2, nu = pair[1], q = pair[2], num_burn_in = 50, num_samples = 200, seed = 6, verbose = FALSE, sparse = FALSE)$rmse
    expect_equal(apart[apart[, "nu"] == pair[1], "oos_error"], own, ignore_attr = TRUE)
  }
  shared <- cv()$cv_stats
  expect_equal(sum(shared[, "oos_error"] %in% apart[, "oos_error"]), 1) #the one that the model was built with
  expect_equal(sort(shared[, "oos_error"]), sort(apart[, "oos_error"]), tolerance = 0.1)
  expect_error(cv(share_models = NA), "share_models")
})
