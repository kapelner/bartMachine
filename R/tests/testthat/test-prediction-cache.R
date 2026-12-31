# predict(), the interval functions and bart_machine_get_posterior() on the same data share the prepared data and
# one evaluation of the posterior. A cache hit must give exactly what a computation from scratch gives.

cache_data <- function(classification = FALSE, n = 60) {
  set.seed(BART_TESTS$seed)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
  y <- 3 * X$x1 + 2 * X$x2 + (X$x3 == "b") + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  list(X = X, y = y)
}

cache_fit <- function(classification = FALSE) {
  d <- cache_data(classification)
  bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 20, num_samples = 50,
              seed = BART_TESTS$seed, verbose = FALSE)
}

new_rows <- function() {
  set.seed(5)
  data.frame(x1 = runif(9), x2 = runif(9), x3 = factor(sample(c("a", "b", "c"), 9, replace = TRUE)))
}

pred_cache <- function() bartMachine:::.bartMachine_pred_cache
cached_entries <- function(m) if (identical(pred_cache()$model_id, m$fit$id)) length(pred_cache()$draws) else 0

# every prediction quantity, computed from scratch: both caches are cleared before each call
from_scratch <- function(m, X, classification = FALSE) {
  fresh <- function(expr) {
    bartMachine:::clear_prediction_cache()
    expr
  }
  out <- list(
    mean = fresh(predict(m, X, verbose = FALSE)),
    posterior = fresh(bart_machine_get_posterior(m, X)$y_hat_posterior_samples),
    credible = fresh(calc_credible_intervals(m, X))
  )
  if (classification) {
    out$class <- fresh(predict(m, X, type = "class", verbose = FALSE))
  } else {
    out$prediction <- fresh(calc_prediction_intervals(m, X))
  }
  out
}

# the same quantities with the caches in use: the first call fills them and the others hit
with_cache <- function(m, X, classification = FALSE) {
  bartMachine:::clear_prediction_cache()
  out <- list(mean = predict(m, X, verbose = FALSE))
  expect_equal(cached_entries(m) > 0, classification) #for regression the mean needs no draws
  out$posterior <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
  expect_gt(cached_entries(m), 0)
  out$credible <- calc_credible_intervals(m, X)
  if (classification) {
    out$class <- predict(m, X, type = "class", verbose = FALSE)
  } else {
    out$prediction <- calc_prediction_intervals(m, X)
  }
  out
}

test_that("cache hits give exactly what a fresh model computes from scratch (regression)", {
  X <- new_rows()
  cached <- with_cache(cache_fit(), X)
  scratch <- from_scratch(cache_fit(), X) #a second model built the same way
  expect_identical(cached, scratch)
  expect_equal(dim(cached$posterior), c(nrow(X), 50))
})

test_that("cache hits give exactly what a fresh model computes from scratch (classification)", {
  X <- new_rows()
  cached <- with_cache(cache_fit(TRUE), X, classification = TRUE)
  scratch <- from_scratch(cache_fit(TRUE), X, classification = TRUE)
  expect_identical(cached, scratch)
  expect_true(all(cached$posterior >= 0 & cached$posterior <= 1))
})

test_that("an equal copy of the data hits the cache and a modified data frame does not", {
  m <- cache_fit()
  X <- new_rows()
  credible <- from_scratch(m, X)$credible
  y_hat <- predict(m, X, verbose = FALSE)
  prepared_before <- pred_cache()$processed_data

  # an equal copy (a different object with the same values) is the same data: same prepared array, same posterior
  X_copy <- data.frame(x1 = X$x1 + 0, x2 = X$x2, x3 = X$x3)
  expect_identical(calc_credible_intervals(m, X_copy), credible)
  expect_identical(pred_cache()$processed_data, prepared_before)

  # modifying the data frame in place must not reuse the posterior of the old values
  predict(m, X, verbose = FALSE)
  X[1, "x1"] <- 1 - X[1, "x1"]
  X$x3[2] <- setdiff(c("a", "b", "c"), as.character(X$x3[2]))[1]
  y_hat_modified <- predict(m, X, verbose = FALSE)
  expect_false(identical(pred_cache()$processed_data, prepared_before))
  scratch <- from_scratch(m, X)
  expect_identical(y_hat_modified, scratch$mean)
  expect_identical(y_hat_modified[-(1:2)], y_hat[-(1:2)])
  expect_false(identical(y_hat_modified[1:2], y_hat[1:2]))
  # and the other functions follow the modified data too
  predict(m, X, verbose = FALSE)
  expect_identical(calc_credible_intervals(m, X), scratch$credible)
  expect_identical(bart_machine_get_posterior(m, X)$y_hat_posterior_samples, scratch$posterior)
})

test_that("switching between models never returns another model's predictions", {
  X <- new_rows()
  m_reg <- cache_fit()
  m_class <- cache_fit(TRUE)
  reg <- from_scratch(m_reg, X)
  class <- from_scratch(m_class, X, classification = TRUE)
  for (i in 1:2) {
    expect_identical(predict(m_reg, X, verbose = FALSE), reg$mean)
    expect_identical(predict(m_class, X, verbose = FALSE), class$mean)
    expect_identical(calc_credible_intervals(m_reg, X), reg$credible)
    expect_identical(calc_credible_intervals(m_class, X), class$credible)
  }
})

test_that("a cache hit is identical for any number of cores", {
  m <- cache_fit()
  X <- new_rows()
  with_num_cores(1, predict(m, X, verbose = FALSE)) #fills the cache on one core
  for (cores in c(1, 3)) {
    hit <- with_num_cores(cores, list(
      mean = predict(m, X, verbose = FALSE),
      credible = calc_credible_intervals(m, X),
      posterior = bart_machine_get_posterior(m, X)$y_hat_posterior_samples
    ))
    scratch <- with_num_cores(cores, from_scratch(m, X))
    expect_identical(hit, scratch[names(hit)])
  }
})

test_that("the R cache does not keep the model alive and the posterior can be released", {
  m <- cache_fit()
  X <- new_rows()
  calc_credible_intervals(m, X)
  # the cache is keyed on the model's identifier, not the model object
  expect_false(any(vapply(as.list(pred_cache()), function(v) inherits(v, "bartMachine") || is.list(v) && !is.data.frame(v), NA)))
  expect_identical(pred_cache()$model_id, m$fit$id)
  expect_false(identical(m$fit$id, cache_fit()$fit$id))

  expect_equal(cached_entries(m), nrow(X) * 50)
  bartMachine:::clear_prediction_cache()
  expect_equal(cached_entries(m), 0)
  expect_null(pred_cache()$processed_data)
  # what is computed for new data replaces (is not added to) the cached posterior
  calc_credible_intervals(m, X)
  calc_credible_intervals(m, X[1:3, ])
  expect_equal(cached_entries(m), 3 * 50)
})

test_that("predictions on the training data use the cache too and match the in-sample fit", {
  m <- cache_fit()
  d <- cache_data()
  bartMachine:::clear_prediction_cache()
  y_hat <- predict(m, d$X, verbose = FALSE)
  expect_equal(y_hat, m$y_hat_train, tolerance = 1e-12)
  expect_identical(calc_credible_intervals(m, d$X), from_scratch(m, d$X)$credible)
})

test_that("posteriors that are too large to keep are not cached, and the means are the same", {
  m <- cache_fit()
  X <- new_rows()
  y_hat <- predict(m, X, verbose = FALSE)
  bartMachine:::clear_prediction_cache()
  testthat::local_mocked_bindings(MAX_CACHED_DRAWS = 10, .package = "bartMachine")
  expect_identical(predict(m, X, verbose = FALSE), y_hat)
  expect_equal(cached_entries(m), 0)
  expect_identical(rowMeans(bart_machine_get_posterior(m, X)$y_hat_posterior_samples) - y_hat < 1e-12, rep(TRUE, nrow(X)))
  expect_equal(cached_entries(m), 0)
})

# what is kept of large data: MAX_KEPT_ROWS is 5 here, and the 9 rows are the large data
large_fit <- function(..., response = NULL) {
  d <- cache_data()
  bartMachine(d$X, if (is.null(response)) d$y else response(d$y), num_trees = 5, num_burn_in = 10, num_samples = 20, seed = BART_TESTS$seed, verbose = FALSE, ...)
}
nothing_kept <- function() length(ls(pred_cache(), all.names = TRUE)) == 0 && bartMachine:::bart_unpacked_trees_cpp(FALSE)[["models"]] == 0

test_that("keep_in_memory = FALSE leaves nothing in memory, and does not change the predictions", {
  m <- cache_fit()
  m_class <- cache_fit(TRUE)
  X <- new_rows()
  mean_scratch <- from_scratch(m, X)$mean # before the call that is checked, as it fills the cache itself
  expect_identical(predict(m, X, verbose = FALSE, keep_in_memory = FALSE), mean_scratch)
  expect_true(nothing_kept())
  scratch <- from_scratch(m_class, X, classification = TRUE)
  expect_identical(predict(m_class, X, verbose = FALSE, keep_in_memory = FALSE), scratch$mean)
  expect_identical(predict(m_class, X, type = "class", verbose = FALSE, keep_in_memory = FALSE), scratch$class)
  expect_true(nothing_kept())
  # what an earlier call kept is used, and then forgotten too
  y_hat <- predict(m, X, verbose = FALSE)
  expect_false(nothing_kept())
  expect_identical(predict(m, X, verbose = FALSE, keep_in_memory = FALSE), y_hat)
  expect_true(nothing_kept())
  # also when the prediction fails
  predict(m, X, verbose = FALSE)
  expect_error(predict(m, X[0, ], verbose = FALSE, keep_in_memory = FALSE), "no rows")
  expect_true(nothing_kept())
  expect_error(predict(m, X, keep_in_memory = NA))
})

test_that("the default keeps up to 10,000 rows", {
  expect_identical(bartMachine:::MAX_KEPT_ROWS, 10000)
  expect_identical(deparse(formals(bartMachine:::predict.bartMachine)$keep_in_memory), "nrow(new_data) <= 10000")
  m <- large_fit()
  X <- new_rows()[rep(1:9, length.out = 10001), ]
  predict(m, X[1:10000, ])
  expect_equal(nrow(pred_cache()$processed_data), 10000)
  y_hat <- predict(m, X)
  expect_true(nothing_kept())
  expect_identical(y_hat[1:9], predict(m, new_rows()))
})

test_that("every function that predicts forgets large data, unless predict() was asked to keep them", {
  testthat::local_mocked_bindings(MAX_KEPT_ROWS = 5, .package = "bartMachine")
  X <- new_rows()
  m <- cache_fit()
  three <- large_fit(response = function(y) cut(y, 3, labels = c("a", "b", "c")))
  sd_model <- large_fit(heteroskedastic = TRUE)
  arr <- bartMachineArr(m, R = 2)
  calls <- list(
    credible = function() calc_credible_intervals(m, X), prediction = function() calc_prediction_intervals(m, X), posterior = function() bart_machine_get_posterior(m, X),
    multiclass = function() calc_credible_intervals(three, X), sd = function() bart_machine_get_sd_posterior(sd_model, X), array = function() predict_bartMachineArr(arr, X),
    nodes = function() node_prediction_training_data_indices(m, X), weights = function() get_projection_weights(m, X)
  )
  results <- list()
  for (name in names(calls)) {
    results[[name]] <- calls[[name]]()
    expect_true(nothing_kept(), info = name)
  }
  # kept on request: the others use it and leave it, also predict() without the argument
  y_hat <- predict(m, X, verbose = FALSE, keep_in_memory = TRUE)
  expect_equal(nrow(pred_cache()$processed_data), 9)
  expect_identical(calls$credible(), results$credible)
  expect_equal(cached_entries(m), 9 * 50)
  expect_identical(calls$prediction(), results$prediction)
  expect_identical(predict(m, X, verbose = FALSE), y_hat)
  expect_equal(cached_entries(m), 9 * 50)
  # until other data are predicted; that request does not hold for the next large data
  calc_credible_intervals(m, X[1:3, ])
  expect_equal(nrow(pred_cache()$processed_data), 3)
  calls$credible()
  expect_true(nothing_kept())
  bartMachine:::clear_prediction_cache()
})
