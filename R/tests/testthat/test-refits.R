# The functions that build many models from one (src/bart_refits.h) and what is computed from them

refit_data <- function(n = 100, seed = 1) {
  set.seed(seed)
  X <- data.frame(f = factor(sample(c("a", "b", "c"), n, TRUE)), x1 = runif(n), x2 = runif(n))
  list(X = X, y = 4 * X$x1 + 3 * (X$f == "b") + rnorm(n, sd = 0.3))
}
refit_model <- function(d, ...) {
  bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 50, num_samples = 100, verbose = FALSE, ...)
}

test_that("the omnibus test does not reject when there is no signal", {
  # versions 1.4.2 to 2.0.0 measured the models of a permuted response against the original one, so p was always 0
  p <- vapply(1:8, function(s) {
    set.seed(s)
    d <- list(X = data.frame(x1 = runif(60), x2 = runif(60)), y = rnorm(60))
    cov_importance_test(refit_model(d, seed = s), num_permutations = 15, plot = FALSE, verbose = FALSE)$pval
  }, 0)
  expect_gt(mean(p), 0.2)
  d <- refit_data()
  expect_identical(cov_importance_test(refit_model(d, seed = 1), num_permutations = 15, plot = FALSE, verbose = FALSE)$pval, 1 / 16)
})

test_that("a covariate brings all its columns to a permutation test", {
  d <- refit_data()
  d$X$x2[1:10] <- NA
  m <- refit_model(d, seed = 1, use_missing_data = TRUE, missing_indicators = TRUE)
  columns <- function(covariate) m$training_data_features_with_missing_features[bartMachine:::columns_of_covariate(m, covariate)]
  expect_identical(columns("f"), c("f_a", "f_b", "f_c"))
  expect_identical(columns("x2"), c("x2", "M_x2"))
  expect_identical(columns("f_b"), "f_b")
  expect_identical(columns(1), "x1")
  expect_error(cov_importance_test(m, covariates = "nothing", plot = FALSE, verbose = FALSE), "not found in design matrix")
  # the factor matters
  expect_lt(cov_importance_test(m, covariates = "f", num_permutations = 19, plot = FALSE, verbose = FALSE)$pval, 0.1)
})

test_that("a model's seed makes everything built from it reproducible", {
  d <- refit_data()
  m <- refit_model(d, seed = 7)
  twice <- function(f) {
    a <- f()
    runif(3)
    expect_identical(f(), a)
  }
  twice(function() investigate_var_importance(m, num_replicates = 3, plot = FALSE, verbose = FALSE)$avg_var_props)
  twice(function() interaction_investigator(m, num_replicates = 3, plot = FALSE, verbose = FALSE)$interaction_counts)
  twice(function() as.numeric(rmse_by_num_trees(m, num_trees = c(2, 5), num_replicates = 2, plot = FALSE, verbose = FALSE)))
  twice(function() cov_importance_test(m, covariates = "f", num_permutations = 4, plot = FALSE, verbose = FALSE)$permutation_samples_of_error)
  twice(function() pd_plot(m, "x1", prop_data = 0.3, verbose = FALSE)$bart_avg_predictions_by_quantile)
  twice(function() predict_bartMachineArr(bartMachineArr(m, R = 3), d$X))
  # the folds too; without a seed they follow set.seed()
  twice(function() k_fold_cv(d$X, d$y, k_folds = 4, num_trees = 5, num_burn_in = 10, num_samples = 20, seed = 3))
  folds <- function() { set.seed(5); k_fold_cv(d$X, d$y, k_folds = 4, num_trees = 5, num_burn_in = 10, num_samples = 20)$folds }
  expect_identical(folds(), folds())
  expect_identical(as.integer(sort(table(folds()))), rep(25L, 4))
})

test_that("results do not depend on the number of cores when num_chains is set", {
  d <- refit_data()
  m <- refit_model(d, seed = 7, num_chains = 2)
  on_both <- function(f) expect_identical(with_num_cores(1, f()), with_num_cores(3, f()))
  on_both(function() investigate_var_importance(m, num_replicates = 3, plot = FALSE, verbose = FALSE)$avg_var_props)
  on_both(function() var_selection_by_permute(m, num_replicates = 2, num_permutations = 4, alpha = 0.2, plot = FALSE, verbose = FALSE)$permute_mat)
  on_both(function() k_fold_cv(d$X, d$y, k_folds = 3, num_trees = 5, num_burn_in = 10, num_samples = 20, seed = 3, num_chains = 2))
})

test_that("interactions are counted in both directions and have a standard error over the models", {
  d <- refit_data()
  m <- refit_model(d, seed = 2)
  i <- interaction_investigator(m, num_replicates = 4, num_trees = 10, plot = FALSE, verbose = FALSE)
  counts <- i$interaction_counts[1, 2, ] + i$interaction_counts[2, 1, ]
  expect_equal(i$interaction_counts_avg[1, 2], mean(counts))
  expect_equal(i$interaction_counts_sd[1, 2], sd(counts))
  expect_equal(i$interaction_counts_avg[1, 1], mean(i$interaction_counts[1, 1, ]))
  long <- i$interaction_counts_avg_and_sd_long
  expect_type(long$avg_interaction, "double")
  expect_false(is.unsorted(-long$avg_interaction))
  expect_equal(nrow(long), 5 * 6 / 2)
})

test_that("pd_plot works on the column of the model matrix that j names, also with factors in the data", {
  # up to 2.0.0 the number of a column of the model matrix was used as that of a column of X
  d <- refit_data()
  m <- refit_model(d, seed = 2)
  expect_identical(pd_plot(m, 1, verbose = FALSE)[1:5], pd_plot(m, "x1", verbose = FALSE)[1:5])
  by_hand <- d$X
  by_hand$x1 <- 0.5
  pd <- pd_plot(m, "x1", levs = c(0, 1), verbose = FALSE)
  expect_gt(diff(pd$bart_avg_predictions_by_quantile), 2)
  q <- pd$x_j_quants[2]
  by_hand$x1 <- q
  expect_equal(pd$bart_avg_predictions_by_quantile[2], mean(predict(m, by_hand)), tolerance = 1e-10)
  expect_gt(diff(pd_plot(m, "f_b", levs = c(0, 1), verbose = FALSE)$bart_avg_predictions_by_quantile), 1)
})

test_that("intervals are the same when the draws are too many to keep", {
  d <- refit_data()
  m <- refit_model(d, seed = 2)
  with_draws <- list(calc_credible_intervals(m, d$X), calc_prediction_intervals(m, d$X))
  bartMachine:::clear_prediction_cache()
  x <- bartMachine:::prepare_prediction_data(m, d$X)
  without <- list(
    bartMachine:::bart_credible_intervals_cpp(NULL, m$fit$forest, x, 0.95, 2L),
    bartMachine:::bart_prediction_intervals_cpp(NULL, m$fit$forest, x, m$fit$kept_sigsqs, 0.95, 0L, 2L, 2L))
  expect_equal(without, with_draws, ignore_attr = TRUE, tolerance = 0)
})

test_that("bartMachineArr refuses models whose other parts its replicates would not have", {
  d <- data.frame(a = runif(60), g = factor(rep(1:4, 15)))
  y <- d$a + as.integer(d$g) + rnorm(60) / 10
  fit <- function(y, ...) bartMachine(d, y, num_trees = 5, num_burn_in = 20, num_samples = 20, verbose = FALSE, seed = 1, ...)
  with_parts <- list(fit(y, heteroskedastic = TRUE), fit(exp(y), heteroskedastic = TRUE, response_transform = "log"), fit(y, linear_covariates = "a"), fit(y, random_intercepts = "g"),
    fit(pmin(y, 3), censored = y > 3), fit(y, nonparametric_errors = TRUE), fit(cut(y, c(-Inf, 2, 3, Inf), ordered_result = TRUE)))
  for (m in with_parts) {
    expect_error(bartMachineArr(m, R = 2), "bartMachineArr() does not support models with", fixed = TRUE)
    expect_error(predict_bartMachineArr(structure(list(m, m), class = "bartMachineArr"), d), "predict_bartMachineArr() does not support models with", fixed = TRUE)
  }
})

test_that("bartMachineArr gives models like the one it is given", {
  d <- refit_data()
  m <- refit_model(d, seed = 2)
  arr <- bartMachineArr(m, R = 3)
  expect_length(arr, 3)
  expect_s3_class(arr[[3]], "bartMachine")
  expect_false(identical(arr[[2]]$fit$forest, arr[[3]]$fit$forest))
  expect_gt(cor(predict(arr[[2]], d$X), predict(m, d$X)), 0.95)
  expect_output(print(arr[[2]]), "no in-sample information")
  expect_length(bartMachineArr(m, R = 1), 1)
  one_by_one <- rowMeans(vapply(arr, function(a) predict(a, d$X), numeric(100)))
  expect_equal(predict_bartMachineArr(arr, d$X), one_by_one, tolerance = 1e-12)
})

test_that("a factor and the dummies of its missing values each have the prior weight of one predictor", {
  # up to 2.0.0 the weights were on the wrong columns when there were dummies of missing values
  d <- refit_data()
  d$X$f[1:9] <- NA
  d$X$x1[5:12] <- NA
  m <- refit_model(d, use_missing_data = TRUE, missing_indicators = TRUE)
  expect_equal(setNames(m$cov_prior_vec, m$training_data_features_with_missing_features),
               c(x1 = 1, x2 = 1, f_a = 1 / 3, f_b = 1 / 3, f_c = 1 / 3, M_x1 = 1, M_f_a = 1 / 3, M_f_b = 1 / 3, M_f_c = 1 / 3))
})

test_that("equally good models count in the p-value of a permutation test", {
  # a useless predictor: permuting it hardly changes a classification model, so most of the errors are equal
  d <- refit_data()
  yc <- factor(ifelse(d$X$x1 > 0.5, "yes", "no"))
  m <- bartMachine(d$X, yc, num_trees = 10, num_burn_in = 50, num_samples = 100, verbose = FALSE, seed = 1)
  test <- cov_importance_test(m, covariates = "x2", num_permutations = 19, plot = FALSE, verbose = FALSE)
  expect_equal(test$pval, (sum(test$permutation_samples_of_error <= test$observed_error_estimate) + 1) / 20)
  expect_gt(test$pval, 0.2)
})

test_that("the p-value of a permutation test counts the model itself, so it is never 0", {
  # (b + 1) / (B + 1) (Phipson and Smyth 2010); up to 2.0.0 it was b / (B + 1). The fits of the null models are made up here
  d <- refit_data(n = 30)
  p_value <- function(m, fits) {
    testthat::local_mocked_bindings(bart_permuted_fit_cpp = function(...) fits, .package = "bartMachine")
    cov_importance_test(m, covariates = "x1", num_permutations = length(fits), plot = FALSE, verbose = FALSE)$pval
  }
  m <- refit_model(d, seed = 1)
  fit <- m$PseudoRsq
  expect_equal(p_value(m, fit - (1:9) / 100), 1 / 10)                  # no null model is as good
  expect_equal(p_value(m, c(fit, fit + 0.01, fit - (1:7) / 100)), 3 / 10)  # one ties, one is better
  expect_equal(p_value(m, fit + (1:9) / 100), 1)                       # all are better
  # classification: lower errors are better
  m <- refit_model(list(X = d$X, y = factor(ifelse(d$y > median(d$y), "yes", "no"))), seed = 1)
  error <- m$misclassification_error
  expect_equal(p_value(m, error + (1:9) / 100), 1 / 10)
  expect_equal(p_value(m, c(error, error - 0.01, error + (1:7) / 100)), 3 / 10)
})

test_that("models can be built in forked processes after one was built on several cores", {
  skip_on_os("windows")
  skip_on_cran()
  # this waited for ever in 2.0.0, so it runs in a process that can be stopped
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  writeLines(c(
    sprintf("library(bartMachine, lib.loc = '%s')", dirname(system.file(package = "bartMachine"))),
    "set_bart_machine_num_cores(3, FALSE)",
    "X <- data.frame(a = runif(50)); y <- X$a + rnorm(50)",
    "fit <- function(i) predict(bartMachine(X, y, seed = i, num_trees = 5, verbose = FALSE), X)",
    "here <- fit(1)",
    "there <- parallel::mclapply(1:2, fit, mc.cores = 2)",
    "cat('same:', identical(there[[1]], here))"), script)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = TRUE, stderr = FALSE, timeout = 60))
  expect_match(paste(out, collapse = ""), "same: TRUE")
})

test_that("Ctrl+C stops every long call soon, and the session goes on", {
  skip_on_os("windows")
  skip_on_cran()
  # a process that sends itself the signal of Ctrl+C one second after each call has started, and reports how long the call went on
  script <- tempfile(fileext = ".R")
  on.exit(unlink(script))
  writeLines(c(
    sprintf("library(bartMachine, lib.loc = '%s')", dirname(system.file(package = "bartMachine"))),
    "set_bart_machine_num_cores(2, FALSE); pdf(NULL)",
    "stopped <- function(name, call) {",
    "  system(sprintf('(sleep 1; kill -INT %d) &', Sys.getpid()))",
    "  start <- proc.time()[['elapsed']]",
    "  how <- tryCatch({ force(call); 'finished' }, interrupt = function(e) 'interrupted', error = function(e) conditionMessage(e))",
    "  seconds <- proc.time()[['elapsed']] - start",
    "  if (how == 'finished') Sys.sleep(2)",
    "  cat(sprintf('%s|%s|%.2f\\n', name, how, seconds))",
    "}",
    "quick <- function(...) bartMachine(..., verbose = FALSE, seed = 1)",
    "set.seed(1); X <- data.frame(a = runif(200), b = runif(200)); y <- X$a + rnorm(200); m <- quick(X, y, num_trees = 200)",
    "big <- data.frame(a = runif(1.5e6), b = runif(1.5e6)); long <- list(num_samples = 1e6)",
    "stopped('fit', quick(X, y, num_samples = 1e6))",
    "stopped('predict', predict(m, big))",
    "stopped('credible intervals', calc_credible_intervals(m, big))",
    "stopped('prediction intervals', calc_prediction_intervals(m, big))",
    "stopped('cross-validation', k_fold_cv(X, y, num_samples = 1e6))",
    "stopped('grid', bartMachineCV(X, y, num_samples = 1e6, verbose = FALSE))",
    "stopped('covariate test', cov_importance_test(m, num_permutations = 1e5, plot = FALSE, verbose = FALSE))",
    "stopped('selection', var_selection_by_permute(m, num_permutations = 1e5, plot = FALSE, verbose = FALSE))",
    "stopped('selection by cross-validation', var_selection_by_permute_cv(m, num_permutations = 1e5, verbose = FALSE))",
    "stopped('importance', investigate_var_importance(m, num_replicates = 1e5, plot = FALSE, verbose = FALSE))",
    "stopped('interactions', interaction_investigator(m, num_replicates = 1e5, plot = FALSE, verbose = FALSE))",
    "stopped('trees', rmse_by_num_trees(m, num_replicates = 1e5, plot = FALSE, verbose = FALSE))",
    "stopped('array', bartMachineArr(m, R = 1e5))",
    "stopped('partial dependence', pd_plot(m, 'a', levs = seq(0, 1, length.out = 5000), prop_data = 0.99, verbose = FALSE))",
    "cat('still works:', length(predict(quick(X, y, num_trees = 5), X)), '\\n')"), script)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = TRUE, stderr = FALSE, timeout = 200))
  calls <- strsplit(grep("|", out, fixed = TRUE, value = TRUE), "|", fixed = TRUE)
  expect_length(calls, 14)
  # seconds, of which 1 before the signal; loaded machines are slow, and covr compiles the engine without optimization
  limit <- if (identical(Sys.getenv("R_COVR"), "true")) 15 else 4
  for (call in calls) {
    expect_identical(call[2], "interrupted", info = call[1])
    expect_lt(as.numeric(call[3]), limit, label = paste("seconds until", call[1], "stopped"))
  }
  expect_match(out[length(out)], "still works: 200")
  if (nzchar(Sys.getenv("BART_SHOW_INTERRUPTS"))) print(out)
})

test_that("cov_importance_test permutes the rows of several covariates together", {
  d <- refit_data()
  m <- refit_model(d, seed = 1)
  errors <- function(covariates) {
    cov_importance_test(m, covariates = covariates, num_permutations = 4, plot = FALSE, verbose = FALSE)$permutation_samples_of_error
  }
  covariates <- names(d$X)
  #with one order of the rows for all, it does not matter in which order the covariates are given, or whether one is given twice
  expect_identical(errors(covariates), errors(rev(covariates)))
  expect_identical(errors(covariates[1:2]), errors(covariates[c(2, 1, 2)]))
  expect_false(identical(errors(covariates[1:2]), errors(covariates[1])))
  #all covariates permuted as a unit is the same as permuting the response, in distribution: nothing is left to find
  expect_lt(max(errors(covariates)), m$PseudoRsq)
})

test_that("pd_plot of all rows leaves R's random numbers alone", {
  d <- refit_data()
  m <- refit_model(d)
  set.seed(1)
  before <- .Random.seed
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  pd_plot(m, "x1", verbose = FALSE)
  expect_identical(.Random.seed, before)
})

test_that("cov_importance_test and linearity_test can stop early, with the decision of the full test", {
  set.seed(8)
  n <- 80
  X <- data.frame(a = runif(n), b = runif(n))
  y <- 4 * X$a + rnorm(n, 0, 0.5)
  for (classes in c(FALSE, TRUE)) {
    m <- bartMachine(X, if (classes) factor(y > 2) else y, num_trees = 5, num_burn_in = 20, num_samples = 40, num_chains = 1, seed = 2, verbose = FALSE)
    test <- function(covariate, ...) cov_importance_test(m, covariate, num_permutations = 40, plot = FALSE, verbose = FALSE, ...)
    for (covariate in c("a", "b")) {
      full <- test(covariate)
      for (level in c(0.05, 0.2)) {
        early <- test(covariate, stop_alpha = level)
        num <- length(early$permutation_samples_of_error)
        expect_identical(early$permutation_samples_of_error, full$permutation_samples_of_error[seq_len(num)])
        expect_identical(early$pval <= level, full$pval <= level)
        as_good <- if (classes) early$permutation_samples_of_error <= early$observed_error_estimate else early$permutation_samples_of_error >= early$observed_error_estimate
        expect_equal(early$pval, (sum(as_good) + 1) / (num + 1))
        # it stops exactly at the permutation that decides
        if (num < 40) {
          expect_true(as_good[num])
          expect_equal(sum(as_good), floor(level * 41))
        }
      }
    }
    expect_lt(length(test("b", stop_alpha = 0.05)$permutation_samples_of_error), 40)
    expect_length(test("a", stop_alpha = 0.05)$permutation_samples_of_error, 40)
  }
  # a level that 40 permutations cannot reach: one as good decides
  expect_lte(sum(test("b", stop_alpha = 0.001)$pval <= 0.001), 0)
  expect_error(test("b", stop_alpha = 2), "stop_alpha")
  set.seed(10)
  linear <- linearity_test(X = X, y = 3 * X$a + rnorm(n), num_permutations = 40, plot = FALSE, verbose = FALSE, stop_alpha = 0.05, num_trees = 5, num_burn_in = 20,
                           num_samples = 40, seed = 1)
  expect_gt(linear$pval, 0.05)
  expect_lt(length(linear$permutation_samples_of_error), 40)
})
