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

test_that("columns are matched by name, those that share one by their order, and those that R renamed by their new name", {
	match_columns = bartMachine:::match_columns
	expect_identical(match_columns(c("a", "b", "c"), c("c", "x", "a", "b")), c(3L, 4L, 1L))
	expect_identical(match_columns(c("a", "b", "a"), c("a", "a", "b")), c(1L, 3L, 2L))
	expect_identical(match_columns(c("a", "a", "b"), c("b", "a", "a.1")), c(2L, 3L, 1L))
	expect_identical(match_columns(c("a", "b"), "b"), c(NA, 1L))
	expect_identical(match_columns("\u00e9", iconv("\u00e9", "UTF-8", "latin1")), 1L) # the same name in another encoding
	X = X_cc
	X$m = matrix(1, n_cc, 2)
	X$d = data.frame(u = 1:n_cc, v = 1)
	expect_length(bartMachine:::without_matrix_columns(X), ncol(X_cc) + 4)
	expect_identical(bartMachine:::without_matrix_columns(X_cc), X_cc)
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

# ---- found by scripts/crash_corpus/suites ----

test_that("the noise is not taken for zero if a regression on the predictors fits the response exactly", {
	set.seed(3)
	n = 30
	for (p in c(28, 29, 30)){
		X = as.data.frame(matrix(rnorm(n * p), n))
		y = X[[1]] + rnorm(n)
		m = fit_cc(X, y)
		expect_gt(m$sig_sq_est, 1e-3, label = paste("the estimate with", p, "predictors"))
	}
	# also if its columns are combinations of each other, and the rest as many as the rows
	X = as.data.frame(matrix(rnorm(n * 26), n))
	X$g = factor(rep(c("a", "b", "c", "d"), length.out = n))
	expect_gt(fit_cc(X, rnorm(n))$sig_sq_est, 1e-3)
	# and where there is enough data, it is that of lm(), as ever
	X = data.frame(a = X_cc$x1, b = rnorm(n_cc))
	expect_equal(fit_cc(X, y_cc)$sig_sq_est, sum(residuals(lm(y_cc ~ a + b, X))^2) / (n_cc - 1), tolerance = 1e-10)
})

test_that("the estimate of sigma^2 is the variance of the response if the regression leaves few degrees of freedom, or divided by them", {
	set.seed(4)
	n = 30
	X = as.data.frame(matrix(rnorm(n * 27), n))
	y = X[[1]] + rnorm(n)
	squares = function(p) sum(residuals(lm(y ~ ., X[1:p]))^2)
	estimate = function(p, ...) fit_cc(X[1:p], y, ...)$sig_sq_est
	expect_equal(estimate(23), squares(23) / (n - 1), tolerance = 1e-8) #6 degrees of freedom, a fifth of the rows
	expect_equal(estimate(24), var(y), tolerance = 1e-8)
	expect_equal(estimate(27), var(y), tolerance = 1e-8)
	for (p in c(2, 23, 24, 27)){
		expect_equal(estimate(p, s_sq_y = "mse_df"), squares(p) / (n - p - 1), tolerance = 1e-8, label = paste("the estimate with", p, "predictors"))
	}
	#a column that says nothing new costs no degree of freedom: one of the indicators of a factor
	D = data.frame(a = X[[1]], g = factor(rep(c("u", "v", "w"), 10)))
	expect_equal(fit_cc(D, y, s_sq_y = "mse_df")$sig_sq_est, summary(lm(y ~ a + g, D))$sigma^2, tolerance = 1e-8)
	expect_equal(fit_cc(cbind(X[1:10], X[1:10]), y, s_sq_y = "mse_df")$sig_sq_est, squares(10) / (n - 11), tolerance = 1e-8)
	#none left
	more = cbind(X, z1 = rnorm(n), z2 = rnorm(n))
	expect_equal(fit_cc(more, y, s_sq_y = "mse_df")$sig_sq_est, var(y), tolerance = 1e-8)
	expect_error(fit_cc(X, y, s_sq_y = "df"), "s_sq_y")
	#the scale of the means of nonparametric errors follows
	largest = function(p, s_sq_y) bartMachine:::bart_largest_residual_cpp(as.matrix(X[1:p]), y, TRUE, s_sq_y) * diff(range(y))
	of_regression = function(p) max(abs(residuals(lm(y ~ ., X[1:p]))))
	of_mean = max(abs(y - mean(y)))
	expect_equal(c(largest(23, "mse"), largest(24, "mse"), largest(24, "mse_df"), largest(23, "var")), c(of_regression(23), of_mean, of_regression(24), of_mean), tolerance = 1e-8)
})

test_that("the response of Xy is the column named y, wherever it is", {
	expected = predict(fit_cc(X_cc, y_cc), X_cc, verbose = FALSE)
	of = function(Xy, fun = bartMachine, ...) predict(fun(Xy = Xy, num_trees = 5, num_burn_in = 10, num_samples = 20, num_chains = 1, seed = 1, verbose = FALSE, ...), X_cc, verbose = FALSE)
	last = of(cbind(X_cc, y = y_cc))
	expect_identical(of(cbind(y = y_cc, X_cc)), last)
	expect_identical(of(cbind(X_cc[1], y = y_cc, X_cc[-1])), last)
	expect_identical(of(cbind(X_cc, response = y_cc)), last) #without such a name the last one, as ever
	cv = function(Xy) of(Xy, function(num_trees, ...) bartMachineCV(..., num_trees_cvs = num_trees, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2))
	expect_identical(cv(cbind(y = y_cc, X_cc)), cv(cbind(X_cc, y = y_cc)))
	expect_identical(cv(cbind(X_cc, yield = y_cc)), cv(cbind(X_cc, y = y_cc)))
	expect_error(bartMachine(Xy = data.frame(y = y_cc), verbose = FALSE), "at least one predictor")
	#two columns of a name keep it, as in X
	twins = setNames(cbind(X_cc, X_cc$x1), c("x", "g", "x"))
	m = bartMachine(Xy = cbind(data.frame(y = y_cc), twins), num_trees = 5, num_burn_in = 10, num_samples = 20, num_chains = 1, seed = 1, verbose = FALSE)
	expect_identical(names(m$X), names(twins))
	expect_length(predict(m, twins, verbose = FALSE), n_cc)
})

test_that("a data.table that is changed in place changes neither the model nor a later prediction", {
	skip_if_not_installed("data.table") #not a dependency, not even a suggested one
	as_data_table = getExportedValue("data.table", "as.data.table")
	set_column = getExportedValue("data.table", "set")
	D = as_data_table(X_cc)
	m = fit_cc(D, y_cc)
	new = as_data_table(X_cc[1:5, ])
	first = predict(m, new, verbose = FALSE)
	set_column(new, j = "x1", value = 1 - new$x1)
	expect_identical(predict(m, new, verbose = FALSE), predict(fit_cc(X_cc, y_cc), transform(X_cc[1:5, ], x1 = 1 - x1), verbose = FALSE))
	set_column(D, j = "x1", value = 0)
	expect_identical(predict(m, X_cc[1:5, ], verbose = FALSE), first)
	expect_false(identical(predict(m, D, verbose = FALSE), m$y_hat_train))
})

test_that("the p-values and intervals do not depend on the unit of the response", {
	m = fit_cc(X_cc, y_cc, s_sq_y = "var")
	tiny = fit_cc(X_cc, y_cc * 2^-30, s_sq_y = "var")
	p_values = function(m) check_assumption_independence(m, groups = X_cc$g, coordinates = cbind(X_cc$x1, rev(X_cc$x1)), tests = c("groups", "morans_i"), seed = 1, plot = FALSE)$p_value
	expect_identical(p_values(tiny), p_values(m))
	for (more in list(list(heteroskedastic = TRUE), list(nonparametric_errors = TRUE))){
		intervals = function(scale, offset = 0) (calc_prediction_intervals(do.call(fit_cc, c(list(X_cc, y_cc * scale + offset, s_sq_y = "var"), more)), X_cc[1:4, ]) - offset) / scale
		expect_equal(intervals(2^-45), intervals(1), tolerance = 1e-6, label = names(more))
		far = intervals(1, 2^36)
		expect_true(all(far[, 1] < far[, 2]), label = names(more))
		expect_equal(far, intervals(1), tolerance = 1e-3, label = names(more))
	}
})

test_that("arguments that were accepted without a sense, or reached R or C++ unchecked", {
	expect_error(linearity_test(X = X_cc, y = 1, plot = FALSE, verbose = FALSE), "one response per row")
	expect_error(fit_cc(X_cc, y_cc, sig_sq_est = Inf), "finite")
	expect_error(fit_cc(X_cc, y_cc, cov_prior_vec = numeric(0)), "cov_prior_vec")
	expect_error(bartMachineCV(X_cc, y_cc, alpha = c(0.5, 2, NA), verbose = FALSE), "alpha")
	expect_error(bartMachineCV(X_cc, y_cc, num_trees_cvs = c(5, NA), verbose = FALSE), "num_trees_cvs")
	m = fit_cc(X_cc, y_cc)
	expect_error(pd_plot(m, 1.5, verbose = FALSE), "column number")
	expect_error(pd_plot(m, NA, verbose = FALSE), "column number")
	expect_error(bart_predict_for_test_data(m, X_cc[1:2, ], c(1, NA), verbose = FALSE), "missing or infinite")
	expect_error(bart_machine_convergence_diagnostics(saved_cc(m), verbose = FALSE), "num_rows = 0")
	z = rep(0:1, n_cc / 2)
	few = list(num_trees = 5, num_effect_trees = 3, num_burn_in = 5, num_samples = 5, num_chains = 1, seed = 1, verbose = FALSE)
	b = do.call(bart_machine_bcf, c(list(X_cc, z, y_cc), few))
	for (propensity in list(-5, NA, c(0.5, NA), rep(2, 2))) expect_error(bcf_effects(b, X_cc[1:2, ], propensity = propensity), "propensity")
	expect_error(do.call(bart_machine_bcf, c(list(X_cc, z, y_cc, k = "2"), few)), "'k'")
	cv = bartMachineCV(X_cc, y_cc, num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2, run_in_sample = FALSE, num_burn_in = 5, num_samples = 5, verbose = FALSE)
	expect_false(cv$run_in_sample)
	scaled = X_cc
	scaled$x1 = scale(scaled$x1)
	expect_s3_class(do.call(bart_machine_count, c(list(X = scaled, y = rpois(n_cc, 2)), args_cc)), "bartMachineCount")
})
