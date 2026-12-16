# num_cuts: split values drawn from a uniform grid of num_cuts cuts over each predictor's training range (as dbarts and
# BayesTree do) instead of from the node's distinct values (the default).

grid_data <- function(classification = FALSE, missing = FALSE, n = 90) {
  set.seed(BART_TESTS$seed)
  X <- data.frame(x1 = runif(n), x2 = rexp(n)^3, x3 = rbinom(n, 1, 0.5), x4 = sample(1:3, n, TRUE),
                  f = factor(sample(c("a", "b", "c"), n, TRUE)))
  y <- 3 * X$x1 + log1p(X$x2) + X$x3 + (X$f == "a") + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  if (missing) {
    X$x1[sample(n, 12)] <- NA
    X$x2[sample(n, 10)] <- NA
  }
  list(X = X, y = y)
}

grid_fit <- function(classification = FALSE, missing = FALSE, ...) {
  d <- grid_data(classification, missing)
  args <- list(X = d$X, y = d$y, num_trees = 10, num_burn_in = 30, num_iterations_after_burn_in = 60,
               seed = BART_TESTS$seed, num_chains = 2L, use_missing_data = missing, verbose = FALSE)
  args[names(list(...))] <- list(...)
  with_num_cores(2, do.call(bartMachine, args))
}

grid_outputs <- function(m) {
  X <- m$X[1:10, ]
  out <- list(posterior = bart_machine_get_posterior(m, X)$y_hat_posterior_samples)
  if (m$pred_type == "regression") {
    out$sigsqs <- get_sigsqs(m, after_burn_in = FALSE, verbose = FALSE)
  }
  out
}

# the split rules of all kept trees: the (1-based) model-matrix column and the split value
grid_split_rules <- function(m) {
  flat <- lapply(rJava::.jcall(m$java_bart_machine, "[[D", "getKeptTreesFlat", simplify = FALSE), rJava::.jevalArray)
  j <- as.integer(flat[[2]])
  internal <- j >= 0L
  data.frame(j = j[internal] + 1L, v = flat[[3]][internal])
}

# is each split value a cut of its predictor's grid (computed as the Java does)?
on_grid <- function(m, rules, num_cuts) {
  Xm <- m$model_matrix_training_data
  vapply(seq_len(nrow(rules)), function(r) {
    x <- Xm[, rules$j[r]]
    lo <- min(x, na.rm = TRUE)
    step <- (max(x, na.rm = TRUE) - lo) / (num_cuts + 1)
    k <- round((rules$v[r] - lo) / step)
    k >= 1 && k <= num_cuts && lo + k * step == rules$v[r]
  }, TRUE)
}

is_training_value <- function(m, rules) {
  Xm <- m$model_matrix_training_data
  vapply(seq_len(nrow(rules)), function(r) rules$v[r] %in% Xm[, rules$j[r]], TRUE)
}

test_that("num_cuts = NULL is the default and gives the same model as not giving it", {
  for (classification in c(FALSE, TRUE)) {
    m0 <- grid_fit(classification)
    expect_null(m0$num_cuts)
    expect_identical(grid_outputs(grid_fit(classification, num_cuts = NULL)), grid_outputs(m0))
    expect_identical(rJava::.jcall(m0$java_bart_machine, "I", "getNumCuts"), 0L)
    expect_false(any(grepl("grid", capture.output(summary(m0)))))
    # the split values are the training values
    expect_true(all(is_training_value(m0, grid_split_rules(m0))))
  }
})

test_that("with num_cuts the split values are cuts of the grid (or training values where no cut splits the node)", {
  for (classification in c(FALSE, TRUE)) {
    m <- grid_fit(classification, num_cuts = 20L)
    expect_identical(m$num_cuts, 20L)
    expect_identical(rJava::.jcall(m$java_bart_machine, "I", "getNumCuts"), 20L)
    expect_true(any(grepl("Split point grid ON: 20", capture.output(summary(m)))))
    rules <- grid_split_rules(m)
    grid <- on_grid(m, rules, 20L)
    expect_true(all(grid | is_training_value(m, rules)))
    expect_gt(mean(grid), 0.5)
    # the continuous predictors' splits are on the grid unless they split close values
    out <- grid_outputs(m)
    expect_true(all(is.finite(out$posterior)))
    expect_false(identical(out, grid_outputs(grid_fit(classification))))
    # seeded and reproducible
    expect_identical(grid_outputs(grid_fit(classification, num_cuts = 20L)), out)
  }
  # predictions
  m <- grid_fit(num_cuts = 100L)
  expect_true(all(is.finite(predict(m, m$X[1:5, ], verbose = FALSE))))
  mc <- grid_fit(TRUE, num_cuts = 100L)
  p <- predict(mc, mc$X[1:5, ], type = "prob", verbose = FALSE)
  expect_true(all(p >= 0 & p <= 1))
})

test_that("with one cut the nodes it does not split fall back to their distinct values", {
  m <- grid_fit(num_cuts = 1L, num_burn_in = 50)
  rules <- grid_split_rules(m)
  grid <- on_grid(m, rules, 1L)
  expect_true(all(grid | is_training_value(m, rules)))
  expect_true(any(!grid)) #a single cut cannot split the records on one side of it
  expect_true(any(grid))
})

test_that("predictors with few distinct values and binary predictors work with the grid", {
  set.seed(BART_TESTS$seed)
  n <- 60
  X <- data.frame(b = rbinom(n, 1, 0.5), t = sample(c(0, 1, 5), n, TRUE))
  y <- X$b + 0.5 * X$t + rnorm(n, sd = 0.2)
  m <- with_num_cores(1, bartMachine(X, y, num_trees = 5, num_burn_in = 20, num_iterations_after_burn_in = 30,
                                     seed = 3L, num_cuts = 10L, verbose = FALSE))
  rules <- grid_split_rules(m)
  expect_gt(nrow(rules), 0)
  expect_true(all(on_grid(m, rules, 10L) | is_training_value(m, rules)))
  # a binary predictor's split value is a cut in [0, 1): it splits 0 from 1
  expect_true(all(rules$v[rules$j == 1L] >= 0 & rules$v[rules$j == 1L] < 1))
  expect_true(all(is.finite(predict(m, X[1:5, ], verbose = FALSE))))
})

test_that("more cuts than observations work (the count of split values can exceed n)", {
  set.seed(BART_TESTS$seed)
  X <- data.frame(x = runif(12), z = rexp(12))
  y <- X$x + rnorm(12, sd = 0.1)
  m <- with_num_cores(1, bartMachine(X, y, num_trees = 3, num_burn_in = 20, num_iterations_after_burn_in = 20,
                                     seed = 3L, num_cuts = 1000L, verbose = FALSE))
  rules <- grid_split_rules(m)
  expect_true(all(on_grid(m, rules, 1000L) | is_training_value(m, rules)))
  expect_true(all(is.finite(predict(m, X, verbose = FALSE))))
})

test_that("the grid works with missing data, with mem_cache_for_speed off and with interaction constraints", {
  for (classification in c(FALSE, TRUE)) {
    m <- grid_fit(classification, missing = TRUE, num_cuts = 25L)
    rules <- grid_split_rules(m)
    expect_true(all(on_grid(m, rules, 25L) | is_training_value(m, rules)))
    expect_true(all(is.finite(grid_outputs(m)$posterior)))
    # the cache only saves work: the same model without it
    expect_identical(grid_outputs(grid_fit(classification, missing = TRUE, num_cuts = 25L, mem_cache_for_speed = FALSE)),
                     grid_outputs(m))
  }
  x_na <- grid_data(missing = TRUE)$X
  m <- grid_fit(missing = TRUE, num_cuts = 25L)
  expect_true(all(is.finite(predict(m, x_na[is.na(x_na$x1), ][1:3, ], verbose = FALSE))))
  mi <- grid_fit(num_cuts = 25L, interaction_constraints = list(c("x1", "x2"), "x3"))
  expect_true(all(is.finite(grid_outputs(mi)$posterior)))
  # (with interaction constraints, mem_cache_for_speed on and off give different draws also without the grid)
  mi_nocache <- grid_fit(num_cuts = 25L, interaction_constraints = list(c("x1", "x2"), "x3"), mem_cache_for_speed = FALSE)
  expect_true(all(is.finite(grid_outputs(mi_nocache)$posterior)))
})

test_that("num_cuts survives duplication, serialization of the Java model and export", {
  m <- grid_fit(num_cuts = 30L, serialize = TRUE)
  dup <- bartMachine:::bart_machine_duplicate(m)
  expect_identical(dup$num_cuts, 30L)
  expect_identical(rJava::.jcall(dup$java_bart_machine, "I", "getNumCuts"), 30L)
  expect_null(bartMachine:::bart_machine_duplicate(grid_fit())$num_cuts)
  # the R object and the Java model's field
  tmp <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(m, tmp)
  expect_identical(readRDS(tmp)$num_cuts, 30L)
  bytes_out <- rJava::.jnew("java/io/ByteArrayOutputStream")
  oos <- rJava::.jnew("java/io/ObjectOutputStream", rJava::.jcast(bytes_out, "java/io/OutputStream"))
  rJava::.jcall(oos, "V", "writeObject", rJava::.jcast(m$java_bart_machine, "java/lang/Object"))
  rJava::.jcall(oos, "V", "close")
  bytes <- rJava::.jcall(bytes_out, "[B", "toByteArray")
  restored <- rJava::.jcall("bartMachine/LenientDeserializer", "Ljava/lang/Object;", "deserializeLegacyModel", bytes)
  restored <- rJava::.jcast(restored, "bartMachine/bartMachineRegressionMultThread")
  expect_identical(rJava::.jcall(restored, "I", "getNumCuts"), 30L)
  # export records the setting
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  bart_machine_export(m, file)
  expect_identical(readRDS(file)$settings$num_cuts, 30L)
})

test_that("bartMachineCV and k_fold_cv pass num_cuts on to their fits", {
  skip_on_cran()
  d <- grid_data(n = 60)
  folds <- rep(1:2, length.out = 60)
  cv <- bartMachineCV(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), folds_vec = folds,
                      num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3, num_cuts = 15L, verbose = FALSE)
  expect_identical(cv$num_cuts, 15L)
  kf0 <- k_fold_cv(d$X, d$y, folds_vec = folds, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3)
  kf1 <- k_fold_cv(d$X, d$y, folds_vec = folds, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3,
                   num_cuts = 15L)
  expect_false(identical(kf0$y_hat, kf1$y_hat))
})

test_that("num_cuts is validated", {
  d <- grid_data(n = 30)
  for (bad in list(0, -1, 2.5, "10", c(5, 10), NA, 2e6)) {
    expect_error(bartMachine(d$X, d$y, num_cuts = bad, verbose = FALSE), "num_cuts")
    expect_error(build_bart_machine(d$X, d$y, num_cuts = bad, verbose = FALSE), "num_cuts")
  }
})
