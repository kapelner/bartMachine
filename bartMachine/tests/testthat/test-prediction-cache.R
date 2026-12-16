# predict(), the interval functions and bart_machine_get_posterior() on the same data share the prepared data (R) and
# one evaluation of the posterior (Java). A cache hit must give exactly what a computation from scratch gives.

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
  set.seed(BART_TESTS$seed) #the libraries of random draws come from R's generator
  bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 50,
              seed = BART_TESTS$seed, verbose = FALSE)
}

new_rows <- function() {
  set.seed(5)
  data.frame(x1 = runif(9), x2 = runif(9), x3 = factor(sample(c("a", "b", "c"), 9, replace = TRUE)))
}

pred_cache <- function() bartMachine:::.bartMachine_pred_cache
cached_entries <- function(m) rJava::.jcall(m$java_bart_machine, "J", "getPosteriorCacheEntries")

# every prediction quantity, computed from scratch: both caches are cleared before each call
from_scratch <- function(m, X, classification = FALSE) {
  fresh <- function(expr) {
    bartMachine:::clear_prediction_cache(m)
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
  bartMachine:::clear_prediction_cache(m)
  out <- list(mean = predict(m, X, verbose = FALSE))
  expect_gt(cached_entries(m), 0)
  out$posterior <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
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
  array_before <- pred_cache()$processed_data_array

  # an equal copy (a different object with the same values) is the same data: same prepared array, same posterior
  X_copy <- data.frame(x1 = X$x1 + 0, x2 = X$x2, x3 = X$x3)
  expect_identical(calc_credible_intervals(m, X_copy), credible)
  expect_true(rJava::.jequals(pred_cache()$processed_data_array, array_before))

  # modifying the data frame in place must not reuse the posterior of the old values
  predict(m, X, verbose = FALSE)
  X[1, "x1"] <- 1 - X[1, "x1"]
  X$x3[2] <- setdiff(c("a", "b", "c"), as.character(X$x3[2]))[1]
  y_hat_modified <- predict(m, X, verbose = FALSE)
  expect_false(rJava::.jequals(pred_cache()$processed_data_array, array_before))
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
  predict(m, X, verbose = FALSE)
  # the cache is keyed on the model's identifier, not the model object
  is_model <- vapply(as.list(pred_cache()), function(v) inherits(v, "jobjRef") && rJava::.jequals(v, m$java_bart_machine), logical(1))
  expect_false(any(is_model))
  expect_identical(pred_cache()$model_id, rJava::.jcall(m$java_bart_machine, "J", "getPredictionCacheId"))
  expect_false(identical(pred_cache()$model_id, rJava::.jcall(cache_fit()$java_bart_machine, "J", "getPredictionCacheId")))

  expect_equal(cached_entries(m), nrow(X) * 50)
  bartMachine:::clear_prediction_cache(m)
  expect_equal(cached_entries(m), 0)
  expect_null(pred_cache()$processed_data_array)
  # predictions on new data replace (not add to) the cached posterior
  predict(m, X, verbose = FALSE)
  predict(m, X[1:3, ], verbose = FALSE)
  expect_equal(cached_entries(m), 3 * 50)
})

test_that("predictions on the training data use the cache too and match the in-sample fit", {
  m <- cache_fit()
  d <- cache_data()
  bartMachine:::clear_prediction_cache(m)
  y_hat <- predict(m, d$X, verbose = FALSE)
  expect_equal(y_hat, m$y_hat_train, tolerance = 1e-12)
  expect_identical(calc_credible_intervals(m, d$X), from_scratch(m, d$X)$credible)
})

test_that("the cached posterior is let go once R no longer holds the data it was computed for", {
  m <- cache_fit()
  predict(m, new_rows(), verbose = FALSE)
  expect_gt(cached_entries(m), 0)
  # drop R's cached prepared data (the only reference to the Java array the posterior is keyed on), but not Java's cache
  rm(list = ls(pred_cache(), all.names = TRUE), envir = pred_cache())
  for (attempt in 1:5) {
    gc() #finalizes R's reference to the Java array
    rJava::J("java.lang.System")$gc()
    if (cached_entries(m) == 0) break
  }
  expect_equal(cached_entries(m), 0)
})
