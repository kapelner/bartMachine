# variance_prior_sd, the prior standard deviation of log s^2(x) of heteroskedastic models. With the default 1.5 the models are those from before it existed.

vp_data <- function(n = 120) {
  set.seed(31)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  list(X = X, y = 5 + 3 * X$x1 + rnorm(n, sd = 0.1 + 1.5 * X$x2), folds = rep(1:3, length.out = n))
}
vp_small <- list(num_trees = 10, num_variance_trees = 10, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 5, verbose = FALSE)
vp_fit <- function(d, ..., y = d$y, heteroskedastic = TRUE) do.call(bartMachine, c(list(d$X, y, heteroskedastic = heteroskedastic), vp_small, list(...)))

test_that("the default is 1.5, and a smaller value keeps the noise nearer to a constant", {
  d <- vp_data()
  default <- vp_fit(d)
  same <- vp_fit(d, variance_prior_sd = 1.5)
  expect_identical(same$fit$second_forest$value, default$fit$second_forest$value)
  expect_identical(predict(same, d$X), predict(default, d$X))
  spread <- vapply(c(0.05, 0.5, 1.5), function(sd) diff(range(log(bart_machine_get_sd_posterior(vp_fit(d, variance_prior_sd = sd), d$X)$sd_hat))), 0)
  expect_true(all(diff(spread) > 0))
  expect_lt(spread[1], 0.3)
})

test_that("the prior of log s^2(x) has that standard deviation for any number of trees", {
  # each of the m leaves that x is in has exp(leaf) ~ InvGamma(m / d^2 + 1/2, m / d^2) (src/bart_augment.cpp)
  for (d in c(0.3, 0.75, 1.5, 3)) {
    for (m in c(ceiling(2 * d^2), 20, 50, 200)) {
      c0 <- m / d^2
      expect_equal(sqrt(m * trigamma(c0 + 0.5)), d, tolerance = 0.02)
      expect_lt(abs(m * (log(c0) - digamma(c0 + 0.5))), 0.1 * d)
    }
  }
})

test_that("it is checked, and only for heteroskedastic models", {
  d <- vp_data()
  for (bad in list(0, -1, 0.005, 11, Inf, NA_real_, c(1, 2), "1", NULL)) {
    expect_error(vp_fit(d, variance_prior_sd = bad), "variance_prior_sd")
  }
  expect_error(vp_fit(d, heteroskedastic = FALSE, variance_prior_sd = 0.5), "needs heteroskedastic = TRUE")
  expect_error(vp_fit(d, y = factor(d$y > 6), heteroskedastic = FALSE, variance_prior_sd = 0.5), "needs heteroskedastic = TRUE")
  expect_error(vp_fit(d, heteroskedastic = FALSE, variance_prior_sd = 1.5), NA)
  expect_error(k_fold_cv(d$X, d$y, num_trees = 5, variance_prior_sd = 0.5), "needs heteroskedastic = TRUE")
  expect_error(bartMachineCV(d$X, d$y, num_trees_cvs = 5, k_cvs = 2, variance_prior_sd = 0.5, verbose = FALSE), "needs heteroskedastic = TRUE")
})

test_that("the model, its summary and its files keep it", {
  d <- vp_data()
  default <- vp_fit(d)
  other <- vp_fit(d, variance_prior_sd = 0.5)
  expect_identical(default$additions$variance_prior_sd, 1.5)
  expect_identical(other$additions$variance_prior_sd, 0.5)
  line <- "Prior of the noise: standard deviation of log s^2(x) = 0.5"
  expect_output(result <- summary(other), line, fixed = TRUE)
  expect_identical(result$variance_prior_sd, 0.5)
  expect_false(any(grepl("Prior of the noise", capture.output(result <- summary(default)))))
  expect_null(result$variance_prior_sd)
  for (model in list(default, other)) {
    sd <- model$additions$variance_prior_sd
    file <- tempfile(fileext = ".bart")
    bart_machine_save(model, file)
    loaded <- bart_machine_load(file)
    expect_identical(loaded$additions$variance_prior_sd, sd)
    expect_identical(bart_machine_get_sd_posterior(loaded, d$X[1:5, ]), bart_machine_get_sd_posterior(model, d$X[1:5, ]))
    again <- tempfile(fileext = ".bart")
    bart_machine_save(loaded, again)
    expect_identical(unname(tools::md5sum(again)), unname(tools::md5sum(file)))
    exported <- tempfile(fileext = ".rds")
    bart_machine_export(model, exported)
    expect_identical(bart_machine_import(exported)$additions$variance_prior_sd, sd)
  }
  expect_output(summary(loaded), line, fixed = TRUE)
  # a model of log(y) too
  of_log <- vp_fit(d, y = exp(d$y / 4), response_transform = "log", variance_prior_sd = 0.5)
  bart_machine_save(of_log, file)
  expect_identical(bart_machine_load(file)$additions$variance_prior_sd, 0.5)
})

test_that("cross-validation and the refits pass it on", {
  d <- vp_data()
  settings <- vp_small[names(vp_small) != "num_trees"]
  fold <- function(sd) do.call(k_fold_cv, c(list(d$X, d$y, folds_vec = d$folds, num_trees = 10, heteroskedastic = TRUE, variance_prior_sd = sd, loss_function = "log_density"), settings))
  narrow <- fold(0.3)
  expect_false(identical(narrow$log_density, fold(1.5)$log_density))
  s <- log_predictive_density(vp_fit(d, variance_prior_sd = 0.3), folds_vec = d$folds, seed = 5)
  expect_identical(narrow$pointwise_log_density, attr(s, "pointwise"))
  cv <- function(...) do.call(bartMachineCV, c(list(d$X, d$y, num_trees_cvs = 10, k_cvs = c(2, 5), nu_q_cvs = list(c(3, 0.9)), folds_vec = d$folds, variance_prior_sd = 0.3), settings, list(...)))
  both <- cv(heteroskedastic_cvs = c(FALSE, TRUE))
  stats <- both$cv_stats
  at <- stats[, "heteroskedastic"] == 1 & stats[, "k"] == 2
  expect_identical(unname(stats[at, "oos_error"]), -narrow$log_density)
  all_vary <- cv(heteroskedastic = TRUE)
  expect_identical(all_vary$additions$variance_prior_sd, 0.3)
  expect_equal(nrow(all_vary$cv_stats), 2)
  # the search of the engine, and a chosen model with a constant variance, which has no such prior
  random <- cv(heteroskedastic = TRUE, search = "random", search_budget = 2, loss_function = "log_density")
  expect_identical(random$additions$variance_prior_sd, 0.3)
  constant <- do.call(bartMachineCV, c(list(d$X, 3 * d$X$x1 + rnorm(120, sd = 0.5), num_trees_cvs = 10, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), folds_vec = d$folds, variance_prior_sd = 3,
    heteroskedastic_cvs = c(FALSE, TRUE)), settings))
  expect_error(predict(constant, d$X), NA)
})
