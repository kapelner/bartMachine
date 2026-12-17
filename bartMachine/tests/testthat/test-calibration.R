# Fast statistical calibration checks (tier 1 of 2; the larger scheduled study lives in calibration/ at the
# repository root and runs from .github/workflows/calibration-study.yml).
#
# Three simulated Friedman #1 datasets with a known truth. Each check pools the 3 x 500 held-out points and
# uses a bound far looser than its binomial tolerance: points in one dataset share a posterior, so they are
# not independent draws, and these tests must never flake. They exist to catch gross breakage, such as the
# prediction intervals of issue #63 collapsing onto the credible intervals, not small miscalibration.
#
# Values observed when the bounds were set (seeds 1-5): RMSE vs f 1.07-1.21 (lm: 2.3-2.5), PI coverage of y
# 0.92-0.96, CI coverage of f 0.90-0.91, Brier 0.16-0.19 (constant predictor: 0.25).

friedman_f <- function(X) {
  10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
}

calibration_fits <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    set_bart_machine_num_cores(1, verbose = FALSE)
    cache <<- lapply(1:3, function(s) {
      set.seed(s)
      n <- 250; n_test <- 500; p <- 10
      X <- data.frame(matrix(runif(n * p), n))
      X_test <- data.frame(matrix(runif(n_test * p), n_test))
      f_test <- friedman_f(X_test)
      y <- friedman_f(X) + rnorm(n)
      y_test <- f_test + rnorm(n_test)
      reg <- bartMachine(X, y, num_trees = 50, num_burn_in = 250, num_iterations_after_burn_in = 1000,
        seed = s, verbose = FALSE)

      # Classification truth: P(y = 1 | x) is a logistic function of the Friedman surface
      p_true <- function(f) plogis(2 * (f - 14) / 5)
      y_class <- factor(rbinom(n, 1, p_true(friedman_f(X))), levels = 0:1)
      y_class_test <- rbinom(n_test, 1, p_true(f_test))
      cls <- bartMachine(X, y_class, num_trees = 50, num_burn_in = 250, num_iterations_after_burn_in = 1000,
        seed = s, verbose = FALSE)
      p_hat_first <- predict(cls, X_test, type = "prob", verbose = FALSE)  # probability of the first level, y_levels[1]
      p_hat <- if (cls$y_levels[1] == "1") p_hat_first else 1 - p_hat_first

      list(
        f_test = f_test,
        y_test = y_test,
        pred = predict(reg, X_test),
        lm_pred = predict(lm(y ~ ., data = cbind(X, y = y)), X_test),
        ci = calc_credible_intervals(reg, X_test),
        pi = calc_prediction_intervals(reg, X_test),
        ci_4_chains = calc_credible_intervals(bartMachine(X, y, num_trees = 50, num_burn_in = 250,
          num_iterations_after_burn_in = 1000, num_chains = 4, seed = s, verbose = FALSE), X_test),
        sigma = mean(sqrt(get_sigsqs(reg))),
        p_true_test = p_true(f_test),
        y_class_test = y_class_test,
        p_hat = p_hat,
        p_train = mean(y_class == "1")
      )
    })
    cache
  }
})

pooled <- function(fun) unlist(lapply(calibration_fits(), fun))

test_that("regression point predictions are accurate on Friedman #1", {
  skip_on_cran()
  for (fit in calibration_fits()) {
    rmse <- sqrt(mean((fit$pred - fit$f_test)^2))
    rmse_lm <- sqrt(mean((fit$lm_pred - fit$f_test)^2))
    expect_lt(rmse, 1.8)
    expect_lt(rmse, 0.7 * rmse_lm)
  }
})

test_that("95% prediction intervals cover held-out y about 95% of the time", {
  skip_on_cran()
  covered <- pooled(function(fit) fit$y_test >= fit$pi[, 1] & fit$y_test <= fit$pi[, 2])
  expect_gt(mean(covered), 0.88)
  expect_lt(mean(covered), 0.99)
})

test_that("prediction intervals are centred on the prediction and wider than credible intervals", {
  skip_on_cran()
  for (fit in calibration_fits()) {
    expect_lt(abs(mean(rowMeans(fit$pi) - fit$pred)), 0.25 * fit$sigma)
    # A 95% PI holds the noise alone, so it is at least ~3.9 sigma wide; under issue #63 it collapsed to the CI.
    pi_width <- fit$pi[, 2] - fit$pi[, 1]
    ci_width <- fit$ci[, 2] - fit$ci[, 1]
    expect_gt(mean(pi_width), 3 * fit$sigma)
    expect_gt(mean(pi_width), mean(ci_width) + fit$sigma)
  }
})

test_that("95% credible intervals cover the true f(x) most of the time", {
  skip_on_cran()
  # One chain of 50 trees under-covers f (about 0.90 here, less for larger n), so this bound is the loosest.
  covered <- pooled(function(fit) fit$f_test >= fit$ci[, 1] & fit$f_test <= fit$ci[, 2])
  expect_gt(mean(covered), 0.75)
})

test_that("95% credible intervals from 4 chains cover the true f(x) about 95% of the time", {
  skip_on_cran()
  # Over 40 such datasets the coverage was 0.961 on average and 0.926 at the lowest. The fits are seeded, with the
  # number of chains fixed, so this does not vary between runs or with the number of cores.
  covered <- pooled(function(fit) fit$f_test >= fit$ci_4_chains[, 1] & fit$f_test <= fit$ci_4_chains[, 2])
  expect_gt(mean(covered), 0.92)
  expect_lt(mean(covered), 0.995)
})

test_that("classification probabilities are accurate and calibrated", {
  skip_on_cran()
  for (fit in calibration_fits()) {
    brier <- mean((fit$p_hat - fit$y_class_test)^2)
    brier_constant <- mean((fit$p_train - fit$y_class_test)^2)
    expect_lt(brier, 0.85 * brier_constant)

    p <- pmin(pmax(fit$p_hat, 1e-6), 1 - 1e-6)
    log_loss <- -mean(fit$y_class_test * log(p) + (1 - fit$y_class_test) * log(1 - p))
    log_loss_constant <- -mean(fit$y_class_test * log(fit$p_train) + (1 - fit$y_class_test) * log(1 - fit$p_train))
    expect_lt(log_loss, log_loss_constant)

    expect_lt(mean(abs(fit$p_hat - fit$p_true_test)), 0.2)
  }
  # Expected calibration error over the pooled points, 10 equal-width bins
  p_hat <- pooled(function(fit) fit$p_hat)
  y <- pooled(function(fit) fit$y_class_test)
  bins <- cut(p_hat, seq(0, 1, by = 0.1), include.lowest = TRUE)
  ece <- sum(tapply(seq_along(y), bins, function(i) length(i) * abs(mean(y[i]) - mean(p_hat[i]))), na.rm = TRUE) / length(y)
  expect_lt(ece, 0.1)
})
