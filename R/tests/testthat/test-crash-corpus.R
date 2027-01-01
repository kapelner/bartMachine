# The bugs that the crash corpus (scripts/crash_corpus/, models on awkward data) found in 2.4.0
set.seed(41)
n_cc = 60
X_cc = data.frame(x1 = runif(n_cc), g = factor(sample(c("a", "b", "c"), n_cc, TRUE)))
y_cc = 3 * (X_cc$g == "a") + X_cc$x1 + rnorm(n_cc, 0, 0.1)
args_cc = list(num_trees = 10, num_burn_in = 20, num_samples = 30, num_chains = 2, seed = 1)
fit_cc = function(X, y, ...) do.call(bartMachine, c(list(X = X, y = y, verbose = FALSE, ...), args_cc))
saved_cc = function(m, save = bart_machine_save, load = bart_machine_load){
	file = tempfile()
	on.exit(unlink(file))
	save(m, file)
	load(file)
}

test_that("columns of the matrix that share a name keep their own values in new data", {
	z = runif(n_cc)
	shared = list(
		"a number named like a dummy" = list(X = cbind(X_cc, g_a = z), y = y_cc + 2 * z),
		"two columns of a name" = list(X = setNames(data.frame(z, X_cc$x1, X_cc$g), c("x", "x", "g")), y = 3 * X_cc$x1),
		"two factors of a name" = list(X = setNames(data.frame(X_cc$g, factor(rev(as.character(X_cc$g)))), c("g", "g")), y = y_cc),
		"dummies of two factors" = list(X = data.frame(g = factor(ifelse(z > 0.5, "a_b", "c")), g_a = factor(ifelse(X_cc$g == "a", "b", "d"))), y = y_cc))
	for (name in names(shared)){
		X = shared[[name]]$X
		m = fit_cc(X, shared[[name]]$y)
		fitted = m$y_hat_train
		expect_equal(predict(m, X[-1, ], verbose = FALSE), fitted[-1], tolerance = 1e-12, info = name)
		expect_equal(predict(m, X[5, ], verbose = FALSE), fitted[5], tolerance = 1e-12, info = name)
		expect_identical(predict(saved_cc(m), X[-1, ], verbose = FALSE), predict(m, X[-1, ], verbose = FALSE), info = name)
		expect_identical(predict(saved_cc(m, bart_machine_export, bart_machine_import), X[-1, ], verbose = FALSE), predict(m, X[-1, ], verbose = FALSE), info = name)
	}
	# the columns in another order: names that are not shared tell them apart
	X = shared[["dummies of two factors"]]$X
	m = fit_cc(X, y_cc)
	expect_identical(predict(m, X[2:9, 2:1], verbose = FALSE), predict(m, X[2:9, ], verbose = FALSE))
	# R makes the names unique when columns are chosen
	X = shared[["two columns of a name"]]$X
	m = fit_cc(X, shared[["two columns of a name"]]$y)
	expect_identical(names(X[1:3])[2], "x.1")
	expect_identical(predict(m, X[1:3], verbose = FALSE), predict(m, X, verbose = FALSE))
})

test_that("random intercepts and causal forests keep both of two columns of a name; the additions cannot name one of them", {
	X = setNames(data.frame(runif(n_cc), X_cc$x1, X_cc$g), c("x", "x", "g"))
	m = fit_cc(X, 4 * X_cc$x1, random_intercepts = "g")
	expect_equal(m$p, 2)
	expect_equal(predict(m, X[2:5, ], verbose = FALSE), m$y_hat_train[2:5], tolerance = 1e-12)
	expect_error(fit_cc(X, y_cc, linear_covariates = "x"), "several columns of that name")
	b = bart_machine_bcf(X, rep(0:1, n_cc / 2), 4 * X_cc$x1, num_trees = 10, num_effect_trees = 5, num_burn_in = 20, num_samples = 20, num_chains = 1, seed = 1, verbose = FALSE)
	expect_identical(unname(bcf_effects(saved_cc(b), X[1:5, ])$cate_draws), unname(bcf_effects(b, X[1:5, ])$cate_draws))
})

test_that("indicators of missing values of columns that share a name, whichever of them has missing values in new data", {
	X = setNames(data.frame(X_cc$x1, rnorm(n_cc)), c("x", "x"))
	X[[1]][1:20] = NA
	X[[2]][15:40] = NA
	m = fit_cc(X, ifelse(is.na(X[[2]]), 5, 0) + rnorm(n_cc, 0, 0.1), use_missing_data = TRUE, missing_indicators = TRUE)
	for (rows in list(1:10, 25:40, 45:60)) expect_equal(predict(m, X[rows, ], verbose = FALSE), m$y_hat_train[rows], tolerance = 1e-12)
})

test_that("the wrappers keep columns that share a name apart too", {
	X = cbind(X_cc, g_a = runif(n_cc))
	m = do.call(bart_machine_count, c(list(X = X, y = rpois(n_cc, exp(y_cc / 2))), args_cc))
	expect_equal(unname(predict(m, X[c(2, 7), ])$summary), unname(predict(m, X)$summary[c(2, 7), ]), tolerance = 1e-12, ignore_attr = TRUE)
})

test_that("a model with a matrix as a column can be saved, exported and read", {
	X = X_cc
	X$m = matrix(rnorm(2 * n_cc), n_cc)
	m = fit_cc(X, y_cc + X$m[, 2])
	expect_identical(predict(saved_cc(m), X[1:9, ], verbose = FALSE), predict(m, X[1:9, ], verbose = FALSE))
	expect_identical(predict(saved_cc(m, bart_machine_export, bart_machine_import), X[1:9, ], verbose = FALSE), predict(m, X[1:9, ], verbose = FALSE))
	expect_error(do.call(bart_machine_count, c(list(X = X, y = rpois(n_cc, 2)), args_cc)), "column m of X must be numeric")
})

test_that("summary() works when its tests of the residuals cannot be done", {
	s = summary(fit_cc(X_cc[1:2, ], c(0, 1)), verbose = FALSE)
	expect_identical(s$normality_p_val, NA_real_)
	expect_output(print(fit_cc(X_cc[1:2, ], c(0, 1))), "training data size")
})

test_that("a response whose variance is no number is refused", {
	expect_error(fit_cc(X_cc, y_cc * 1e-200), "too close to each other")
	expect_error(fit_cc(X_cc, y_cc * 1e200), "too large")
	expect_true(all(is.finite(get_sigsqs(fit_cc(X_cc, y_cc * 1e140), verbose = FALSE))))
})

test_that("a log-linear model whose prior is so wide that its rates are no numbers is refused", {
	expect_error(fit_cc(X_cc, X_cc$g, multiclass_method = "logit", k = 0.01), "neither tiny nor huge")
	expect_false(anyNA(predict(fit_cc(X_cc, X_cc$g, multiclass_method = "logit", k = 0.1), X_cc, verbose = FALSE)))
})

test_that("plots of columns that share a name, and the test of too few residuals", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	m = fit_cc(cbind(X_cc, g_a = runif(n_cc)), y_cc)
	expect_no_error(capture.output(investigate_var_importance(m, num_replicates = 1, num_trees = 5, verbose = FALSE)))
	expect_no_error(capture.output(interaction_investigator(m, num_replicates = 1, num_trees = 5, verbose = FALSE)))
	expect_error(check_assumption_error_normality(fit_cc(X_cc[1:2, ], c(0, 1))), "at least 3 residuals")
})

test_that("bartMachineCV says how to give what it cross-validates", {
	expect_error(bartMachineCV(X_cc, y_cc, k = 3, verbose = FALSE), "k_cvs = 3")
	expect_error(bartMachineCV(X_cc, y_cc, num_trees = 20, verbose = FALSE), "num_trees_cvs = 20")
	expect_error(bartMachineCV(X_cc, y_cc, q = 0.9, verbose = FALSE), "nu_q_cvs")
})

test_that("a missing text is predicted the same whichever rows come with it, also by a saved model", {
	X = data.frame(x1 = X_cc$x1, t = replace(as.character(X_cc$g), 1:15, NA))
	m = fit_cc(X, y_cc, use_missing_data = TRUE)
	expect_equal(predict(m, X[3, ], verbose = FALSE), m$y_hat_train[3], tolerance = 1e-12)
	expect_equal(predict(m, X[c(2, 20), ], verbose = FALSE), m$y_hat_train[c(2, 20)], tolerance = 1e-12)
	expect_identical(predict(saved_cc(m), X[c(2, 20), ], verbose = FALSE), predict(m, X[c(2, 20), ], verbose = FALSE))
	expect_identical(predict(saved_cc(m, bart_machine_export, bart_machine_import), X[c(2, 20), ], verbose = FALSE), predict(m, X[c(2, 20), ], verbose = FALSE))
})

test_that("a number named like the order of a factor is no order", {
	X = cbind(X_cc, g_order_1 = runif(n_cc))
	for (orders in c(0, 5)){
		m = fit_cc(X, y_cc, factor_orders = orders)
		expect_equal(predict(m, X[1:5, ], verbose = FALSE), m$y_hat_train[1:5], tolerance = 1e-12)
	}
})

test_that("columns without a name are refused", {
	expect_error(fit_cc(setNames(X_cc, c("", "g")), y_cc), "column 1 has none")
	expect_error(fit_cc(setNames(X_cc, c("x1", NA)), y_cc), "column 2 has none")
	expect_error(bart_machine_count(setNames(X_cc, c("", "g")), rpois(n_cc, 2)), "column 1 has none")
})

test_that("analyses of models without in-sample predictions, without splits, and of a single draw", {
	m = fit_cc(X_cc, y_cc, run_in_sample = FALSE)
	expect_error(check_assumption_error_normality(m), "run_in_sample = TRUE")
	expect_error(cov_importance_test(m, num_permutations = 2, plot = FALSE, verbose = FALSE), "run_in_sample = TRUE")
	stumps = fit_cc(X_cc, y_cc, alpha = 1e-9)
	expect_identical(nrow(check_extrapolation(stumps, X_cc[1:5, ], plot = FALSE)), 5L)
	one = do.call(bartMachine, c(list(X = X_cc, y = y_cc, verbose = FALSE), replace(args_cc, "num_samples", 1)))
	expect_false(anyNA(check_posterior_predictive(one, plot = FALSE, seed = 1)$p_value))
})

test_that("soft splits stay stable if a predictor explains the response exactly", {
	X = data.frame(v = rep(0:1, 30))
	m = fit_cc(X, 3 * X$v, soft_splits = TRUE)
	expect_lt(max(get_sigsqs(m, verbose = FALSE)), 1e-3)
	expect_equal(predict(m, X, verbose = FALSE), 3 * X$v, tolerance = 0.05)
	few = data.frame(v = c(1, 1, 0, 1))
	expect_true(all(is.finite(predict(fit_cc(few, c(3, 3, 2, 3), soft_splits = TRUE), few, verbose = FALSE))))
})

test_that("convergence plots without burn-in, and the export of a factor of which every value is missing", {
	m = do.call(bartMachine, c(list(X = X_cc, y = y_cc, verbose = FALSE), replace(args_cc, "num_burn_in", 0)))
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	expect_no_error(plot_convergence_diagnostics(m, verbose = FALSE))
	X = cbind(X_cc, o = factor(rep(NA, n_cc), levels = character(0)))
	m = fit_cc(X, y_cc, use_missing_data = TRUE, factor_orders = 5)
	expect_identical(predict(saved_cc(m, bart_machine_export, bart_machine_import), X[1:5, ], verbose = FALSE), predict(m, X[1:5, ], verbose = FALSE))
})

test_that("prediction intervals with nonparametric errors scale with the response, however small", {
	intervals = function(scale) calc_prediction_intervals(fit_cc(X_cc, y_cc * scale, nonparametric_errors = TRUE), X_cc[1:3, ]) / scale
	ordinary = intervals(1)
	for (power in c(-480, -400, 400)) expect_equal(intervals(2^power), ordinary, tolerance = 1e-6)
})

test_that("new data that lack a column are an error, not predictions with zeros in its place", {
	m = fit_cc(X_cc, y_cc)
	expect_error(predict(m, X_cc["g"], verbose = FALSE), "it lacks x1")
	expect_warning(p <- predict(m, cbind(more = 1:n_cc, X_cc), verbose = FALSE), "more")
	expect_equal(p, m$y_hat_train, tolerance = 1e-12)
})

test_that("a missing linear covariate in new data is an error, not a silent NA", {
	m = fit_cc(X_cc, y_cc, linear_covariates = "x1", use_missing_data = TRUE)
	new = X_cc[1:3, ]
	new$x1[2] = NA
	expect_error(predict(m, new, verbose = FALSE), "linear covariate \"x1\" must not have missing")
})

test_that("Bayesian causal forests name what they do not take", {
	z = rep(0:1, n_cc / 2)
	X = data.frame(x1 = X_cc$x1, o = addNA(factor(sample(c("u", NA), n_cc, TRUE))))
	expect_error(bart_machine_bcf(X, z, y_cc, impute = FALSE, verbose = FALSE), "X has missing values")
})

test_that("a level that training did not have is ignored with a warning by the wrappers, as by bartMachine()", {
	new = known = X_cc[1:4, ]
	new$g = factor(c("never seen", as.character(new$g[-1])))
	z = rep(0:1, n_cc / 2)
	models = list(
		do.call(bart_machine_count, c(list(X = X_cc, y = rpois(n_cc, 2)), args_cc)),
		do.call(bart_machine_hurdle, c(list(X = X_cc, y = ifelse(y_cc > 1, y_cc, 0)), args_cc)),
		do.call(bart_machine_survival, c(list(X = X_cc, time = rep(1:5, 12), event = z == 1), args_cc)),
		do.call(bart_machine_causal, c(list(X = X_cc, treatment = z, y = y_cc), args_cc)))
	for (m in models){
		expect_warning(p <- predict(m, new), "g_never seen")
		expect_false(anyNA(unlist(Filter(is.data.frame, p)[c("summary", "cate")])))
	}
	p = suppressWarnings(predict(models[[1]], new))$summary
	expect_equal(p[-1, ], predict(models[[1]], known)$summary[-1, ], tolerance = 1e-12)
})
