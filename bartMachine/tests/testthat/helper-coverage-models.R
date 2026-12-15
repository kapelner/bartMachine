# Small, fast fixtures shared by the coverage-oriented tests (test-coverage-*.R).
# They only need a handful of trees/iterations: the point is to drive R code paths, not to fit well.

cov_data <- function(n = 40, p = 3, seed = BART_TESTS$seed, classification = FALSE) {
  set.seed(seed)
  X <- data.frame(matrix(runif(n * p), ncol = p))
  if (classification) {
    y <- factor(ifelse(X[, 1] + rnorm(n, sd = 0.1) > 0.5, "yes", "no"))
  } else {
    y <- 3 * X[, 1] + 2 * X[, 2] + rnorm(n, sd = 0.1)
  }
  list(X = X, y = y)
}

cov_fit <- function(X, y, ...) {
  args <- list(
    X = X, y = y,
    num_trees = 5,
    num_burn_in = 5,
    num_iterations_after_burn_in = 10,
    verbose = FALSE
  )
  args[names(list(...))] <- list(...)
  do.call(bartMachine, args)
}

cov_reg_model <- function(...) {
  d <- cov_data()
  cov_fit(d$X, d$y, ...)
}

cov_class_model <- function(...) {
  d <- cov_data(classification = TRUE)
  cov_fit(d$X, d$y, ...)
}

# Run `code` with the package-wide core count temporarily changed.
with_num_cores <- function(n, code) {
  old <- bart_machine_num_cores()
  set_bart_machine_num_cores(n, verbose = FALSE)
  on.exit(set_bart_machine_num_cores(old, verbose = FALSE), add = TRUE)
  force(code)
}
