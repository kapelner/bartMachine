# sample_k: the prior variance of the leaf values is drawn in every iteration (its posterior: calibration/stationarity/exact_check.R)
set.seed(21)
X = data.frame(a = runif(120), b = runif(120), c = runif(120))
y = 3 * X$a + X$b + rnorm(120, sd = 0.3)
fit_k = function(...) bartMachine(X, y, num_trees = 20, num_burn_in = 60, num_samples = 120, num_chains = 2, seed = 3, verbose = FALSE, ...)

test_that("sample_k draws k in every iteration of every chain and is off by default", {
  off = fit_k()
  expect_null(off$fit$ks)
  expect_identical(fit_k(sample_k = FALSE)$fit$forest, off$fit$forest)
  on = fit_k(sample_k = TRUE)
  expect_identical(dim(on$fit$ks), dim(on$fit$sigsqs))
  expect_identical(on$fit$ks[1, ], c(2, 2)) #the start
  expect_true(all(is.finite(on$fit$ks) & on$fit$ks > 0))
  expect_gt(length(unique(c(on$fit$ks))), 200)
  expect_identical(fit_k(sample_k = TRUE)$fit$ks, on$fit$ks)
  #more noise: the trees are shrunk more
  noisy = bartMachine(X, rnorm(120), num_trees = 20, num_burn_in = 60, num_samples = 120, num_chains = 2, seed = 3, verbose = FALSE, sample_k = TRUE)
  expect_gt(mean(noisy$fit$ks[-(1:61), ]), mean(on$fit$ks[-(1:61), ]))
  expect_error(fit_k(sample_k = NA), "sample_k")
})

test_that("a model with sampled k is summarized, diagnosed, refitted and exported", {
  on = fit_k(sample_k = TRUE)
  expect_output(summary(on), "k sampled: posterior mean")
  diagnostics = bart_machine_convergence_diagnostics(on, verbose = FALSE, num_rows = 2)
  expect_true("k" %in% diagnostics$diagnostics$quantity)
  expect_output(print(diagnostics), "  k  ")
  expect_true(bartMachine:::refit_settings(on)$sample_k)
  expect_true(is.finite(k_fold_cv(X, y, k_folds = 3, num_trees = 10, num_burn_in = 30, num_samples = 60, seed = 1, verbose = FALSE, sample_k = TRUE)$rmse))
  file = tempfile(fileext = ".json")
  bart_machine_export(on, file)
  back = bart_machine_import(file)
  expect_true(back$sample_k)
  expect_equal(predict(back, X), predict(on, X))
  classes = bartMachine(X, factor(ifelse(y > 2, "u", "v")), num_trees = 20, num_burn_in = 60, num_samples = 120, num_chains = 2, seed = 3, verbose = FALSE, sample_k = TRUE)
  expect_true(all(classes$fit$ks > 0))
})

test_that("bartMachineCV does not cross-validate k if it is sampled, unless asked", {
  cv = function(...) bartMachineCV(X, y, num_trees_cvs = 10, nu_q_cvs = list(c(3, 0.9), c(10, 0.75)), k_folds = 2, num_burn_in = 30, num_samples = 60, seed = 1,
    verbose = FALSE, sample_k = TRUE, ...)
  expect_identical(unique(cv()$cv_stats[, "k"]), 2)
  expect_true(cv()$sample_k)
  expect_setequal(cv(k_cvs = c(1, 2))$cv_stats[, "k"], c(1, 2))
})
