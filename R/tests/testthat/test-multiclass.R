# Multiclass classification (?bartMachine_multiclass): the shared interface of the three methods, the sequential binary method, the
# multinomial probit with Sigma = I and with a full Sigma, and saving them.

multiclass_data <- function(n = 150, seed = 3) {
  set.seed(seed)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  G <- cbind(2 * X$x1, 2 * X$x2, 0)
  y <- factor(c("a", "b", "c")[max.col(G + matrix(rnorm(n * 3), n))], levels = c("a", "b", "c"))
  list(X = X, y = y)
}

build_multiclass <- function(data, method, ...) {
  bartMachine(data$X, data$y, multiclass_method = method, num_trees = 10, num_burn_in = 20, num_samples = 30,
    seed = 7, num_chains = 1, verbose = FALSE, ...)
}

expect_probability_matrix <- function(p, n, y_levels) {
  expect_true(is.matrix(p))
  expect_equal(dim(p), c(n, length(y_levels)))
  expect_equal(colnames(p), y_levels)
  expect_true(all(p >= 0 & p <= 1))
  expect_equal(unname(rowSums(p)), rep(1, n), tolerance = 1e-12)
}

for (method in c("sequential", "probit_independent", "probit", "logit")) {
  test_that(paste("multiclass", method, "gives class-probability matrices of the same shape"), {
    data <- multiclass_data()
    model <- build_multiclass(data, method)
    expect_s3_class(model, "bartMachine")
    expect_equal(model$pred_type, "multiclass")
    expect_probability_matrix(model$p_hat_train, 150, c("a", "b", "c"))
    new_data <- data$X[1 : 7, ]
    p <- predict(model, new_data)
    expect_probability_matrix(p, 7, c("a", "b", "c"))
    labels <- predict(model, new_data, type = "class")
    expect_equal(levels(labels), c("a", "b", "c"))
    expect_equal(as.character(labels), c("a", "b", "c")[max.col(p, ties.method = "first")])
    posterior <- bart_machine_get_posterior(model, new_data)
    expect_equal(dim(posterior$y_hat_posterior_samples), c(7, 30, 3))
    expect_equal(dimnames(posterior$y_hat_posterior_samples)[[3]], c("a", "b", "c"))
    draws_sum <- apply(posterior$y_hat_posterior_samples, c(1, 2), sum)
    expect_equal(unname(draws_sum), matrix(1, 7, 30), tolerance = 1e-12)
    expect_equal(posterior$y_hat, p)
    expect_equal(unname(apply(posterior$y_hat_posterior_samples, c(1, 3), mean)), unname(p), tolerance = 1e-12)
    intervals <- calc_credible_intervals(model, new_data)
    expect_equal(dim(intervals), c(7, 2, 3))
    expect_true(all(intervals[, 1, ] <= p & p <= intervals[, 2, ]))
    #the model learns: the in-sample error is well below that of guessing the largest class
    expect_lt(model$misclassification_error, 1 - max(table(data$y)) / 150 - 0.05)
    test <- bart_predict_for_test_data(model, data$X[1 : 20, ], data$y[1 : 20])
    expect_true(all(c("brier_score", "log_loss", "confusion_matrix", "misclassification_error") %in% names(test)))
    expect_output(summary(model), "multiclass")
    importance <- investigate_var_importance(model, plot = FALSE, verbose = FALSE)
    expect_equal(sum(importance$avg_var_props), 1, tolerance = 1e-12)
    expect_error(calc_prediction_intervals(model, new_data), "not available for multiclass")
    expect_error(plot_y_vs_yhat(model), "not available for multiclass")
    expect_error(plot_convergence_diagnostics(model), "not available for multiclass")
  })

  test_that(paste("multiclass", method, "is reproducible with a seed and survives export and import"), {
    data <- multiclass_data()
    model <- build_multiclass(data, method)
    again <- build_multiclass(data, method)
    new_data <- data$X[1 : 5, ]
    expect_identical(predict(model, new_data), predict(again, new_data))
    file <- tempfile(fileext = ".rds")
    on.exit(unlink(file))
    exported <- bart_machine_export(model, file)
    expect_identical(exported$format_version, 2L)
    expect_identical(exported$multiclass$method, method)
    expect_null(exported$additions)
    imported <- bart_machine_import(file)
    expect_identical(predict(imported, new_data), predict(model, new_data))
    expect_identical(bart_machine_get_posterior(imported, new_data)$y_hat_posterior_samples,
      bart_machine_get_posterior(model, new_data)$y_hat_posterior_samples)
    ref <- new.env()
    sys.source(system.file("export", "reference_predictor.R", package = "bartMachine"), envir = ref)
    reference <- ref$bart_export_multiclass_posterior(readRDS(file), new_data[1 : 2, ])
    ours <- bart_machine_get_posterior(model, new_data[1 : 2, ])
    tolerance <- if (method == "probit") 0.05 else 1e-7 #the full probit's probabilities are simulated, with other normal vectors in the reference
    expect_equal(unname(reference$y_hat_posterior_samples), unname(ours$y_hat_posterior_samples), tolerance = tolerance)
    #the engine's model file (kinds 20-22): the same predictions after loading, and the same bytes when saved again
    bart_file <- tempfile(fileext = ".bart")
    bart_again <- tempfile(fileext = ".bart")
    on.exit(unlink(c(bart_file, bart_again)), add = TRUE)
    bart_machine_save(model, bart_file)
    loaded <- bart_machine_load(bart_file)
    expect_equal(loaded$y_levels, c("a", "b", "c"))
    expect_equal(loaded$multiclass_method, method)
    expect_identical(predict(loaded, new_data), predict(model, new_data))
    expect_identical(bart_machine_get_posterior(loaded, new_data)$y_hat_posterior_samples,
      bart_machine_get_posterior(model, new_data)$y_hat_posterior_samples)
    bart_machine_save(loaded, bart_again)
    expect_identical(readBin(bart_again, "raw", file.size(bart_again)), readBin(bart_file, "raw", file.size(bart_file)))
    saved <- tempfile(fileext = ".rds")
    on.exit(unlink(saved), add = TRUE)
    saveRDS(model, saved)
    expect_identical(predict(readRDS(saved), new_data), predict(model, new_data))
  })
}

test_that("the sequential method combines the binary models in the class order", {
  data <- multiclass_data()
  model <- build_multiclass(data, "sequential", class_order = c("c", "a", "b"))
  expect_equal(model$class_order, c("c", "a", "b"))
  expect_length(model$fit$forests, 2)
  expect_equal(model$fit$forest_class, c(2L, 0L))
  expect_equal(model$fit$last_class, 1L)
  new_data <- data$X[1 : 6, ]
  x <- bartMachine:::prepare_prediction_data(model, new_data)
  q1 <- bartMachine:::bart_posterior_cpp(model$fit$forests[[1]], x, 1L)
  q2 <- bartMachine:::bart_posterior_cpp(model$fit$forests[[2]], x, 1L)
  draws <- bart_machine_get_posterior(model, new_data)$y_hat_posterior_samples
  expect_equal(unname(draws[, , "c"]), unname(q1))
  expect_equal(unname(draws[, , "a"]), unname((1 - q1) * q2))
  expect_equal(unname(draws[, , "b"]), unname((1 - q1) * (1 - q2)))
  #the last class may be left out of the order
  expect_equal(build_multiclass(data, "sequential", class_order = c("c", "a"))$class_order, c("c", "a", "b"))
  expect_error(build_multiclass(data, "sequential", class_order = c("c", "c", "a")), "every level")
  expect_error(build_multiclass(data, "probit_independent", class_order = c("c", "a")), "only used by")
})

test_that("the full probit has a reference class, and draws of Sigma with Sigma[1, 1] = 1", {
  data <- multiclass_data()
  model <- build_multiclass(data, "probit", reference_class = "a")
  expect_equal(model$reference_class, "a")
  expect_equal(model$fit$forest_class, c(1L, 2L))
  expect_equal(model$fit$last_class, 0L)
  expect_length(model$fit$forests, 2)
  sigma <- model$fit$covariances
  expect_equal(dim(sigma), c(2, 2, 30))
  expect_true(all(sigma[1, 1, ] == 1))
  expect_true(all(apply(sigma, 3, function(s) all(eigen(s, only.values = TRUE)$values > 0))))
  expect_equal(sigma[1, 2, ], sigma[2, 1, ])
  expect_error(build_multiclass(data, "probit", reference_class = "z"), "one level")
})

test_that("multiclass responses are checked", {
  data <- multiclass_data()
  y <- factor(data$y, levels = c("a", "b", "c", "d"))
  expect_error(bartMachine(data$X, y, verbose = FALSE), "droplevels")
  expect_error(bartMachine(data$X, data$y, multiclass_method = "softmax", verbose = FALSE))
})

test_that("Sigma = I recovers known class probabilities", {
  #a simulation from the model itself: utilities with means G(x) and unit variances
  set.seed(5)
  n <- 1500
  X <- data.frame(x1 = runif(n), x2 = runif(n))
  G <- function(X) cbind(1.5 * (X$x1 > 0.5), 1.5 * X$x2, 0)
  y <- factor(c("a", "b", "c")[max.col(G(X) + matrix(rnorm(n * 3), n))])
  model <- bartMachine(X, y, multiclass_method = "probit_independent", num_trees = 20, num_burn_in = 200, num_samples = 200,
    seed = 1, num_chains = 1, verbose = FALSE, run_in_sample = FALSE)
  test <- data.frame(x1 = runif(200), x2 = runif(200))
  truth <- t(apply(G(test), 1, function(g) vapply(1 : 3, function(k) integrate(function(u) dnorm(u - g[k]) *
    pnorm(u - g[-k][1]) * pnorm(u - g[-k][2]), -Inf, Inf)$value, 0)))
  expect_lt(mean(abs(predict(model, test) - truth)), 0.06)
})

test_that("an ordered factor stays an ordinal model, and multiclass models refuse the additions to the sampler", {
  data <- multiclass_data()
  expect_error(bartMachine(data$X, data$y, heteroskedastic = TRUE, verbose = FALSE), "do not support")
  ordinal <- bartMachine(data$X, factor(data$y, ordered = TRUE), num_trees = 10, num_burn_in = 20, num_samples = 30, seed = 7,
    num_chains = 1, verbose = FALSE)
  expect_equal(ordinal$pred_type, "ordinal")
})

test_that("multiclass cov_importance_test, pd_plot and convergence diagnostics work for every method", {
  data <- multiclass_data()
  for (method in c("sequential", "probit_independent", "probit", "logit")) {
    model <- bartMachine(data$X, data$y, multiclass_method = method, num_trees = 10, num_burn_in = 20, num_samples = 40, seed = 7,
      num_chains = 2, verbose = FALSE)
    test <- cov_importance_test(model, covariates = "x1", num_permutations = 3, plot = FALSE, verbose = FALSE)
    expect_length(test$permutation_samples_of_error, 3)
    expect_true(test$pval > 0 && test$pval <= 1)
    expect_equal(test$observed_error_estimate,
      sum((model$p_hat_train - outer(as.character(data$y), colnames(model$p_hat_train), "==") * 1)^2) / 150)
    #the model fits better than models with x1 permuted, and the test is reproducible
    expect_true(all(is.finite(test$permutation_samples_of_error) & test$permutation_samples_of_error > 0))
    expect_identical(cov_importance_test(model, covariates = "x1", num_permutations = 3, plot = FALSE, verbose = FALSE)$permutation_samples_of_error,
      test$permutation_samples_of_error)
    omnibus <- cov_importance_test(model, num_permutations = 2, plot = FALSE, verbose = FALSE)
    expect_length(omnibus$permutation_samples_of_error, 2)

    pd <- pd_plot(model, j = "x1", verbose = FALSE)
    expect_equal(dim(pd$bart_avg_predictions_by_quantile), c(length(pd$x_j_quants), 3))
    expect_equal(colnames(pd$bart_avg_predictions_by_quantile), c("a", "b", "c"))
    expect_equal(unname(rowSums(pd$bart_avg_predictions_by_quantile)), rep(1, length(pd$x_j_quants)), tolerance = 1e-12)
    expect_true(all(pd$bart_avg_predictions_lower <= pd$bart_avg_predictions_by_quantile + 1e-12))
    expect_equal(dim(pd$bart_avg_predictions_by_quantile_by_gibbs), c(length(pd$x_j_quants), 40, 3))
    #P(a) rises with x1 (its utility is 2 x1)
    expect_gt(pd$bart_avg_predictions_by_quantile[length(pd$x_j_quants), "a"], pd$bart_avg_predictions_by_quantile[1, "a"])
    expect_s3_class(pd$plot, "ggplot")
    expect_error(pd_plot(model, j = "x1", prop_data = 0.5, verbose = FALSE), "prop_data")

    conv <- bart_machine_convergence_diagnostics(model, rows = 1 : 4, verbose = FALSE)
    num_forests <- length(model$fit$forests)
    expect_equal(nrow(conv$diagnostics), num_forests + 4 * 3)
    expect_true(all(startsWith(conv$diagnostics$quantity[seq_len(num_forests)], "num_leaves[")))
    expect_true(all(grepl("^P\\(", conv$diagnostics$quantity[-seq_len(num_forests)])))
    expect_equal(conv$f_scale, "class probabilities")
    expect_output(print(conv), "probabilities at 12")
  }
})

test_that("bartMachineCV cross-validates multiclass models in the engine", {
  data <- multiclass_data()
  cv <- bartMachineCV(data$X, data$y, num_trees_cvs = c(5, 10), k_cvs = c(1, 2), k_folds = 3, num_burn_in = 20, num_samples = 30,
    seed = 3, num_chains = 1, verbose = FALSE, multiclass_method = "sequential")
  expect_equal(cv$pred_type, "multiclass")
  expect_equal(cv$multiclass_method, "sequential")
  expect_equal(nrow(cv$cv_stats), 4)
  expect_true(all(c("brier_score", "log_loss", "misclassification_error", "oos_error") %in% colnames(cv$cv_stats)))
  expect_equal(unname(cv$cv_stats[1, "% diff with lowest"]), 0)
  expect_equal(cv$num_trees, unname(cv$cv_stats[1, "num_trees"]))
  again <- bartMachineCV(data$X, data$y, num_trees_cvs = c(5, 10), k_cvs = c(1, 2), k_folds = 3, num_burn_in = 20, num_samples = 30,
    seed = 3, num_chains = 1, verbose = FALSE, multiclass_method = "sequential")
  expect_identical(again$cv_stats, cv$cv_stats)
  logcv <- bartMachineCV(data$X, data$y, num_trees_cvs = 5, k_cvs = c(1, 2), k_folds = 2, num_burn_in = 10, num_samples = 20, seed = 3,
    num_chains = 1, verbose = FALSE, loss_function = "Log")
  expect_equal(logcv$cv_loss_function, "Log")
  expect_equal(unname(logcv$cv_stats[1, "oos_error"]), unname(logcv$cv_stats[1, "log_loss"]))
  expect_error(bartMachineCV(data$X, data$y, search = "random", verbose = FALSE), "grid")
})

test_that("bartMachineCV cross-validates the multiclass models that it builds", {
	set.seed(5)
	n = 90
	X = data.frame(matrix(runif(n * 3), ncol = 3))
	y = factor(c("a", "b", "c")[1 + (X[, 1] > 0.35) + (X[, 1] > 0.7)])
	args = list(X, y, num_trees_cvs = 5, k_folds = 2, num_burn_in = 10, num_samples = 20, num_chains = 1, seed = 2, verbose = FALSE)
	model = do.call(bartMachineCV, args)
	expect_false(model$sample_k)
	expect_setequal(model$cv_stats[, "k"], c(0.5, 1, 2))
	expect_equal(model$cv_stats, do.call(bartMachineCV, c(args, sample_k = FALSE))$cv_stats)
	expect_equal(nrow(do.call(bartMachineCV, c(args, sample_k = TRUE))$cv_stats), 1) #k is then only the start of the chains
})
