# The models of the Java / C++ comparison: every setting of the sampler at least once, on simulated data and on the
# repository's real datasets (bartMachine/data/benchmark_datasets.RData, the bench-small datasets of the calibration study).
comparison_cases <- function(data_file = "bartMachine/data/benchmark_datasets.RData") {
  cases <- list()
  add <- function(name, X, y, ...) cases[[name]] <<- list(name = name, X = X, y = y, args = list(...))
  friedman <- function(n, p, seed) {
    set.seed(seed)
    X <- data.frame(matrix(runif(n * p), ncol = p))
    f <- 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
    list(X = X, f = f, y = f + rnorm(n))
  }
  d <- friedman(203, 10, 1)
  add("friedman", d$X, d$y)
  add("friedman_3_chains", d$X, d$y, num_chains = 3, num_iterations_after_burn_in = 1000)
  add("friedman_no_burn_in", d$X, d$y, num_burn_in = 0, num_iterations_after_burn_in = 100)
  add("friedman_thin", d$X, d$y, thin = 3, num_iterations_after_burn_in = 200, num_chains = 2)
  add("friedman_dispersed", d$X, d$y, dispersed_starts = TRUE)
  add("friedman_num_cuts", d$X, d$y, num_cuts = 20)
  add("friedman_no_cache", d$X, d$y, mem_cache_for_speed = FALSE)
  add("friedman_prior", d$X, d$y, cov_prior_vec = c(5, 1, 2, 1, 1, 1, 0.5, 0.5, 0.1, 3))
  add("friedman_hyper", d$X, d$y, alpha = 0.8, beta = 1, k = 3, nu = 1.5, q = 0.75, mh_prob_steps = c(0.2, 0.3, 0.5))
  # groups that do not overlap, for which the path-wise rule of 2.0.0 and the parent-wise rule of 1.x agree
  add("friedman_constraints", d$X, d$y, interaction_constraints = list(c(1, 2), c(3, 4, 6), 5, c(7, 8)))
  add("friedman_classes", d$X, factor(ifelse(d$f > median(d$f), 1, 0)))
  add("friedman_classes_chains", d$X, factor(ifelse(d$y > quantile(d$y, 0.9), 1, 0)), num_chains = 4)
  add("friedman_classes_dispersed", d$X, factor(ifelse(d$y > median(d$y), 1, 0)), dispersed_starts = TRUE, k = 1)
  ties <- data.frame(lapply(d$X, function(x) round(x * 5)))
  add("friedman_ties", ties, d$y)
  add("friedman_ties_constraints", ties, d$y, interaction_constraints = list(c(1, 2), c(3, 4)))
  mixed <- ties
  mixed[[2]] <- factor(mixed[[2]])
  mixed[[7]] <- factor(mixed[[7]] > 2)
  add("friedman_factors", mixed, d$y)
  holes <- d$X
  set.seed(2)
  for (j in 1:4) holes[sample(nrow(holes), 40), j] <- NA
  add("friedman_missing", holes, d$y, use_missing_data = TRUE)
  add("friedman_missing_dummies", holes, d$y, use_missing_data = TRUE, use_missing_data_dummies_as_covars = TRUE)
  holes <- ties
  for (j in 1:4) holes[sample(nrow(holes), 80), j] <- NA
  add("friedman_missing_ties_cuts", holes, d$y, use_missing_data = TRUE, num_cuts = 7)
  d <- friedman(100, 300, 3)
  add("friedman_highdim", d$X, d$y, num_trees = 200)
  d <- friedman(2000, 10, 4)
  add("friedman_2000", d$X, d$y, num_trees = 200, num_iterations_after_burn_in = 300)
  set.seed(5)
  add("tiny", data.frame(a = 1:7, b = rnorm(7)), rnorm(7))
  add("one_binary_predictor", data.frame(a = rbinom(50, 1, 0.5)), rnorm(50))

  e <- new.env()
  load(data_file, envir = e)
  if (is.null(e$pole)) {  # six data sets left the package in 2.3.0
    source("datasets/benchmark_datasets_removed.R", local = TRUE)
    list2env(benchmark_datasets_removed(), e)
  }
  for (name in ls(e)) {
    Xy <- e[[name]]
    if (!is.data.frame(Xy)) next
    response <- if ("y" %in% names(Xy)) "y" else names(Xy)[ncol(Xy)]
    y <- Xy[[response]]
    X <- Xy[setdiff(names(Xy), response)]
    if (anyNA(y)) next
    if (is.character(y)) y <- factor(y)
    add(paste0("data_", name), X, if (is.factor(y)) y else as.numeric(y), use_missing_data = anyNA(X))
  }
  cases
}
