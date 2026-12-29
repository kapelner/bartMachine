# loss_function = "log_density" (the mean out-of-fold log predictive density) of k_fold_cv and bartMachineCV, and heteroskedastic_cvs. Neither
# is used by default, so the default fit is the one from before they existed.

ld_data <- function(n = 90) {
  set.seed(22)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  list(X = X, y = 5 + 3 * X$x1 - 2 * X$x2 + rnorm(n, sd = 0.1 + X$x1), folds = rep(1:3, length.out = n))
}
ld_pairs <- list(c(3, 0.9), c(10, 0.75))
ld_small <- list(num_burn_in = 50, num_samples = 200, seed = 5, verbose = FALSE)
ld_cv <- function(d, ..., y = d$y, k_cvs = c(2, 5), nu_q_cvs = ld_pairs) {
  do.call(bartMachineCV, c(list(d$X, y, num_trees_cvs = 10, k_cvs = k_cvs, nu_q_cvs = nu_q_cvs, folds_vec = d$folds, num_chains = 1), ld_small, list(...)))
}
ld_fold <- function(d, ..., y = d$y) do.call(k_fold_cv, c(list(d$X, y, folds_vec = d$folds, num_trees = 10), ld_small, list(...)))
ld_model <- function(d, ..., y = d$y) do.call(bartMachine, c(list(d$X, y, num_trees = 10, num_chains = 1), ld_small, list(...)))
ld_columns <- c("k", "nu", "q", "num_trees", "oos_error", "% diff with lowest", "alpha")

test_that("k_fold_cv gives the numbers of log_predictive_density", {
  d <- ld_data()
  for (options in list(list(), list(heteroskedastic = TRUE), list(sample_k = TRUE), list(heteroskedastic = TRUE, sample_k = TRUE, num_variance_trees = 10))) {
    r <- do.call(ld_fold, c(list(d, loss_function = "log_density"), options))
    s <- log_predictive_density(do.call(ld_model, c(list(d), options)), folds_vec = d$folds, seed = 5)
    expect_identical(r$pointwise_log_density, attr(s, "pointwise"))
    expect_identical(r$log_density, s$mean)
    expect_identical(names(r), c("y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq", "log_density", "pointwise_log_density", "folds"))
  }
  # the folds drawn from the seed are the same too, and the number of threads makes no difference
  cores <- bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
  drawn <- lapply(1:2, function(threads) {
    set_bart_machine_num_cores(threads, verbose = FALSE)
    do.call(k_fold_cv, c(list(d$X, d$y, k_folds = 4, num_trees = 10, loss_function = "log_density", heteroskedastic = TRUE), ld_small))
  })
  expect_identical(drawn[[1]], drawn[[2]])
  s <- log_predictive_density(ld_model(d, heteroskedastic = TRUE), k_folds = 4, seed = 5)
  expect_identical(drawn[[1]]$pointwise_log_density, attr(s, "pointwise"))
})

test_that("without it k_fold_cv is as before, and it has no other losses", {
  d <- ld_data()
  expect_identical(ld_fold(d), ld_fold(d, loss_function = "rmse"))
  expect_false("log_density" %in% names(ld_fold(d)))
  expect_error(ld_fold(d, loss_function = "Brier"))
  two <- factor(d$y > 5)
  expect_error(ld_fold(d, y = two, loss_function = "log_density"), "for regression")
  expect_error(ld_fold(d, quantile = 0.5, loss_function = "log_density"), "does not support quantile")
  expect_error(ld_fold(d, y = two, heteroskedastic = TRUE), "numeric response")
  expect_error(ld_fold(d, heteroskedastic = TRUE, linear_covariates = "x1"), "Cross-validation does not support models with linear_covariates")
  expect_error(ld_fold(d, nonparametric_errors = TRUE), "Cross-validation does not support")
})

test_that("a model of log(y) is judged by the density of y", {
  d <- ld_data()
  r <- ld_fold(d, response_transform = "log", loss_function = "log_density")
  plain <- ld_fold(d, response_transform = "log")
  expect_identical(r[names(plain)], plain)
  # by hand for one fold: the density of log(y) times 1 / y
  out <- d$folds == 2
  m <- do.call(bartMachine, c(list(d$X[!out, ], d$y[!out], num_trees = 10, num_chains = 1, response_transform = "log"), ld_small))
  s <- log_predictive_density(m, new_data = d$X[out, ], new_y = d$y[out])
  expect_equal(r$pointwise_log_density[out], attr(s, "pointwise"))
  # bartMachineCV fits the folds in the engine, with the seeds of log_predictive_density()
  cv <- ld_cv(d, response_transform = "log", loss_function = "log_density", k_cvs = 2, nu_q_cvs = ld_pairs[1])
  s <- log_predictive_density(ld_model(d, response_transform = "log"), folds_vec = d$folds, seed = 5)
  expect_equal(cv$cv_stats[1, "oos_error"], -s$mean, ignore_attr = TRUE)
  expect_error(ld_cv(d, response_transform = "log", heteroskedastic_cvs = c(FALSE, TRUE), k_cvs = 2, nu_q_cvs = ld_pairs[1]), NA)
})

test_that("bartMachineCV minimizes the negated log density", {
  d <- ld_data()
  cv <- ld_cv(d, loss_function = "log_density", share_models = FALSE)
  expect_identical(cv$cv_loss_function, "log_density")
  expect_identical(colnames(cv$cv_stats), ld_columns)
  expect_true(all(diff(cv$cv_stats[, "oos_error"]) >= 0))
  for (i in 1:4) {
    s <- cv$cv_stats[i, ]
    alone <- ld_fold(d, k = s[["k"]], nu = s[["nu"]], q = s[["q"]], loss_function = "log_density")
    expect_identical(s[["oos_error"]], -alone$log_density)
  }
  gain <- cv$cv_stats[, "oos_error"] - cv$cv_stats[1, "oos_error"]
  expect_equal(cv$cv_stats[, "% diff with lowest"], 100 * (exp(gain) - 1))
  # in other units the order and the percentages stay, though every loss moves by log(1000)
  scaled <- ld_cv(d, y = 1000 * d$y, loss_function = "log_density", share_models = FALSE)
  expect_equal(scaled$cv_stats[, "oos_error"], cv$cv_stats[, "oos_error"] + log(1000), tolerance = 1e-6)
  expect_equal(scaled$cv_stats[, "% diff with lowest"], cv$cv_stats[, "% diff with lowest"], tolerance = 1e-4)
  # models shared by pairs of nu and q are close to models of their own
  shared <- ld_cv(d, loss_function = "log_density")
  key <- function(m) order(m[, "k"], m[, "nu"])
  expect_equal(shared$cv_stats[key(shared$cv_stats), "oos_error"], cv$cv_stats[key(cv$cv_stats), "oos_error"], tolerance = 0.05)
  # the losses of classification mean nothing for a regression, as before
  expect_identical(ld_cv(d)$cv_stats, ld_cv(d, loss_function = "rmse")$cv_stats)
  expect_identical(ld_cv(d)$cv_stats, ld_cv(d, loss_function = "Brier")$cv_stats)
  expect_identical(ld_cv(d)$cv_loss_function, "rmse")
})

test_that("the searches minimize it, also where it is negative", {
  d <- ld_data()
  for (scale in c(1, 1e-3)) {
    for (search in c("random", "halving", "bayesopt")) {
      cv <- ld_cv(d, y = scale * d$y, loss_function = "log_density", search = search, search_budget = 9, share_models = FALSE)
      if (scale < 1) expect_true(all(cv$cv_trials$oos_error < 0))
      full <- cv$cv_trials[cv$cv_trials$share == 1, ]
      best <- full[which.min(full$oos_error), ]
      expect_identical(cv$cv_stats[[1, "oos_error"]], best$oos_error)
      alone <- ld_fold(d, y = scale * d$y, k = best$k, nu = best$nu, q = best$q, loss_function = "log_density")
      expect_identical(best$oos_error, -alone$log_density)
      if (search == "bayesopt") expect_gt(max(cv$cv_trials$round), 1)
    }
  }
})

test_that("heteroskedastic_cvs compares both kinds of models", {
  d <- ld_data()
  cv <- ld_cv(d, heteroskedastic_cvs = c(FALSE, TRUE), share_models = FALSE)
  expect_identical(cv$cv_loss_function, "log_density")
  expect_identical(colnames(cv$cv_stats), c(ld_columns, "heteroskedastic"))
  # nu and q have no effect on a heteroskedastic model, so one pair of them is tried: 4 + 2
  expect_equal(unname(c(table(cv$cv_stats[, "heteroskedastic"]))), c(4L, 2L))
  either <- cv$cv_stats[, "heteroskedastic"] == 1
  settings <- c("k", "nu", "q", "oos_error")
  both <- function(m) m[order(m[, "k"], m[, "nu"]), settings, drop = FALSE]
  homo <- ld_cv(d, loss_function = "log_density", share_models = FALSE)
  hetero <- ld_cv(d, heteroskedastic = TRUE, loss_function = "log_density")
  expect_identical(both(cv$cv_stats[!either, ]), both(homo$cv_stats))
  expect_identical(both(cv$cv_stats[either, ]), both(hetero$cv_stats))
  # one value is the argument of bartMachine
  expect_identical(ld_cv(d, heteroskedastic_cvs = TRUE, loss_function = "log_density")$cv_stats, hetero$cv_stats)
  expect_identical(ld_cv(d, heteroskedastic_cvs = FALSE)$cv_stats, ld_cv(d)$cv_stats)
  expect_identical(ld_cv(d, heteroskedastic_cvs = FALSE)$cv_loss_function, "rmse")
  # the model that is returned is of the kind that won, with the settings that won
  for (m in list(cv, homo, hetero)) {
    best <- m$cv_stats[1, ]
    won <- if ("heteroskedastic" %in% names(best)) best[["heteroskedastic"]] == 1 else identical(m, hetero)
    expect_identical(isTRUE(m$additions$heteroskedastic), won)
    alone <- ld_model(d, k = best[["k"]], nu = best[["nu"]], q = best[["q"]], heteroskedastic = won)
    expect_identical(predict(m, d$X), predict(alone, d$X))
    expect_identical(calc_prediction_intervals(m, d$X[1:5, ]), calc_prediction_intervals(alone, d$X[1:5, ]))
  }
  expect_true(isTRUE(hetero$additions$heteroskedastic))
  # the RMSE can be asked for
  by_rmse <- ld_cv(d, heteroskedastic_cvs = c(TRUE, FALSE), loss_function = "rmse")
  expect_identical(by_rmse$cv_loss_function, "rmse")
  s <- by_rmse$cv_stats[by_rmse$cv_stats[, "heteroskedastic"] == 1, ][1, ]
  expect_identical(s[["oos_error"]], ld_fold(d, k = s[["k"]], heteroskedastic = TRUE)$rmse)
})

test_that("it goes with the other comparisons, a search and what is printed", {
  d <- ld_data()
  cv <- ld_cv(d, heteroskedastic_cvs = c(FALSE, TRUE), sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE), nu_q_cvs = ld_pairs)
  # per value of sparse: 2 k x 2 pairs, 2 k heteroskedastic, 2 pairs with a drawn k, and one with both
  expect_equal(nrow(cv$cv_stats), 2 * (4 + 2 + 2 + 1))
  expect_identical(colnames(cv$cv_stats)[8:10], c("sample_k", "sparse", "heteroskedastic"))
  s <- ld_cv(d, heteroskedastic_cvs = c(FALSE, TRUE), search = "random", search_budget = 3)
  expect_equal(unname(c(table(s$cv_trials$heteroskedastic))), c(3L, 3L))
  expect_true(all(s$cv_trials$nu[s$cv_trials$heteroskedastic] == 3))
  said <- capture.output(do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = 5, k_cvs = 5, nu_q_cvs = ld_pairs, folds_vec = d$folds, num_chains = 1,
    heteroskedastic_cvs = c(FALSE, TRUE)), modifyList(ld_small, list(verbose = TRUE)))))
  expect_equal(sum(grepl("CV try: k: 5 .* heteroskedastic: FALSE", said)), 2)
  expect_equal(sum(grepl("CV try: k: 5 nu, q: 3, 0.9 m: 5 heteroskedastic: TRUE", said)), 1)
  expect_equal(sum(grepl("CV win: .* heteroskedastic: ", said)), 1)
})

test_that("what is not defined is an error", {
  d <- ld_data()
  two <- factor(d$y > 5)
  three <- cut(d$y, quantile(d$y, 0:3 / 3), include.lowest = TRUE, labels = c("low", "mid", "high"))
  for (y in list(two, three, factor(three, ordered = TRUE))) {
    expect_error(ld_cv(d, y = y, nu_q_cvs = NULL, loss_function = "log_density"), "for regression: the log loss")
    expect_error(ld_cv(d, y = y, nu_q_cvs = NULL, loss_function = "rmse"), "for regression")
    expect_error(ld_cv(d, y = y, nu_q_cvs = NULL, heteroskedastic_cvs = c(FALSE, TRUE)), "for regression")
  }
  expect_error(ld_cv(d, heteroskedastic = TRUE, heteroskedastic_cvs = c(TRUE, FALSE)), "not both")
  expect_error(ld_cv(d, linear_covariates = "x1", loss_function = "log_density"), "Cross-validation does not support")
  for (bad in list(c(TRUE, TRUE), NA, 1, "TRUE", logical(0))) {
    expect_error(ld_cv(d, heteroskedastic_cvs = bad))
  }
})
