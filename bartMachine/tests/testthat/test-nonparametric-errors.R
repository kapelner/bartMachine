# Nonparametric errors (nonparametric_errors = TRUE, src/bart_dpm.h): the fit, its intervals and density, what refuses it, and the files.
# The exact posterior is checked in cpp_tests/test_dpm.cpp and calibration/stationarity/exact_check_dpm.R
dpm_args = list(num_trees = 20, num_burn_in = 200, num_samples = 300, num_chains = 2, seed = 5, verbose = FALSE)
dpm_fit = function(X, y, ...) do.call(build_bart_machine, utils::modifyList(c(list(X = X, y = y, nonparametric_errors = TRUE), dpm_args), list(...)))
dpm_X = function(n) data.frame(x1 = runif(n), x2 = runif(n))
set.seed(81)
X_dpm = dpm_X(400)
y_dpm = 4 * X_dpm$x1 + rexp(400) - 1
fit_skewed = dpm_fit(X_dpm, y_dpm)

test_that("skewed errors: the density, the regression function and the intervals", {
	e = get_error_density(fit_skewed)
	expect_named(e, c("grid", "density", "intervals", "density_posterior_samples", "num_clusters", "concentration"))
	expect_equal(dim(e$density_posterior_samples), c(201L, 300L))
	expect_equal(unname(rowMeans(e$density_posterior_samples)), e$density, tolerance = 1e-12)
	expect_equal(length(e$num_clusters), 300L)
	expect_true(all(e$num_clusters >= 1 & e$concentration > 0))
	expect_true(all(e$intervals[, "ci_lower_bd"] <= e$intervals[, "ci_upper_bd"]))
	step = diff(e$grid[1 : 2])
	expect_equal(sum(e$density) * step, 0.998, tolerance = 0.01)
	#closer to the true density than the normal density with the same variance
	truth = dexp(e$grid + 1)
	normal = rowMeans(sapply(sqrt(get_sigsqs(fit_skewed)), function(s) dnorm(e$grid, 0, s)))
	expect_lt(sum(abs(e$density - truth)), 0.6 * sum(abs(normal - truth)))
	#predictions are E(y | x), and the errors have the mean 0 in every sample
	set.seed(82)
	new = dpm_X(1000)
	expect_lt(sqrt(mean((predict(fit_skewed, new) - 4 * new$x1)^2)), 0.3)
	wide = seq(-60, 60, by = 0.02)
	means = colSums(get_error_density(fit_skewed, grid = wide)$density_posterior_samples * wide) * 0.02
	expect_lt(max(abs(means)), 1e-3)
	#the lower end of an interval is near the error's lower bound of -1, where a normal model goes far below
	y_new = 4 * new$x1 + rexp(1000) - 1
	pi = calc_prediction_intervals(fit_skewed, new)
	expect_gt(mean(pi[, 1] <= y_new & y_new <= pi[, 2]), 0.92)
	expect_lt(mean(pi[, 1] <= y_new & y_new <= pi[, 2]), 0.98)
	plain = do.call(build_bart_machine, c(list(X = X_dpm, y = y_dpm), dpm_args))
	expect_gt(mean(pi[, 1]), mean(calc_prediction_intervals(plain, new)[, 1]) + 0.4)
})

test_that("bimodal and heavy-tailed errors", {
	set.seed(83)
	n = 400
	X = dpm_X(n)
	two = dpm_fit(X, 4 * X$x1 + ifelse(runif(n) < 0.5, -1, 1) + rnorm(n, 0, 0.2))
	d = get_error_density(two, grid = c(-1, 0, 1))$density
	expect_lt(d[2], 0.3 * min(d[1], d[3]))
	expect_gte(median(get_error_density(two)$num_clusters), 2)
	heavy = dpm_fit(X, 4 * X$x1 + 0.3 * rt(n, 2.5))
	e = get_error_density(heavy, grid = c(0, 0.3))
	#a sharper peak than the normal density of the same variance
	expect_gt(e$density[1], 1.15 * mean(dnorm(0, 0, sqrt(get_sigsqs(heavy)))))
})

test_that("normal errors: close to the ordinary model", {
	set.seed(84)
	n = 500
	X = dpm_X(n)
	y = 4 * X$x1 + rnorm(n, 0, 0.5)
	new = dpm_X(300)
	dpm = dpm_fit(X, y)
	plain = do.call(build_bart_machine, c(list(X = X, y = y), dpm_args))
	expect_lt(sqrt(mean((predict(dpm, new) - predict(plain, new))^2)), 0.1)
	expect_equal(sqrt(mean(get_sigsqs(dpm))), sqrt(mean(get_sigsqs(plain))), tolerance = 0.08)
	width = function(m) mean(apply(calc_prediction_intervals(m, new), 1, diff))
	expect_equal(width(dpm), width(plain), tolerance = 0.08)
})

test_that("the same seed gives the same model for any number of cores", {
	on.exit(set_bart_machine_num_cores(1))
	set_bart_machine_num_cores(1)
	a = dpm_fit(X_dpm, y_dpm)
	pi = calc_prediction_intervals(a, X_dpm[1 : 20, ])
	set_bart_machine_num_cores(2)
	b = dpm_fit(X_dpm, y_dpm)
	expect_identical(a$fit$forest, b$fit$forest)
	expect_identical(a$fit$augmented, b$fit$augmented)
	expect_identical(a$y_hat_train, b$y_hat_train)
	expect_identical(pi, calc_prediction_intervals(b, X_dpm[1 : 20, ]))
	expect_identical(a$fit$augmented, fit_skewed$fit$augmented)
})

test_that("a linear part, missing data and the settings of the prior", {
	set.seed(85)
	X = X_dpm
	X$z = runif(400)
	y = y_dpm + 3 * X$z
	m = dpm_fit(X, y, linear_covariates = "z")
	expect_equal(mean(get_linear_part(m)$beta), 3, tolerance = 0.15)
	expect_equal(dim(calc_credible_intervals(m, X[1 : 4, ])), c(4L, 2L))
	X$x2[sample(400, 60)] = NA
	m = dpm_fit(X, y, use_missing_data = TRUE)
	expect_false(anyNA(calc_prediction_intervals(m, X[1 : 50, ])))
	#more predictors than records: the scale of the means from the mean of y
	wide = as.data.frame(matrix(runif(30 * 40), 30))
	expect_false(anyNA(predict(dpm_fit(wide, wide$V1 + rnorm(30)), wide)))
	fixed = dpm_fit(X_dpm, y_dpm, error_prior = list(concentration = 0.7, nu = 5, q = 0.9, mean_scale = 5))
	expect_true(all(get_error_density(fixed)$concentration == 0.7))
	expect_equal(fixed$fit$augmented$errors$error_base[c(1, 4)], c(5, 400))
	#lambda and kappa as documented
	range = diff(range(y_dpm))
	lambda = qchisq(0.1, 5) / 5 * fixed$sig_sq_est / range^2
	expect_equal(fixed$fit$augmented$errors$error_base[2], lambda, tolerance = 1e-8)
	largest = max(abs(residuals(lm(y_dpm ~ ., X_dpm)))) / range
	expect_equal(fixed$fit$augmented$errors$error_base[3], 25 * lambda / largest^2, tolerance = 1e-8)
	#a prior for more clusters gives more
	many = dpm_fit(X_dpm, y_dpm, error_prior = list(max_clusters = 200, power = 0))
	expect_gt(mean(get_error_density(many)$num_clusters), mean(get_error_density(fit_skewed)$num_clusters))
})

test_that("error_prior = NULL is the prior with the documented defaults", {
	#max_clusters: a tenth of the 400 records. concentration has no value to give, as it is sampled
	given = dpm_fit(X_dpm, y_dpm, error_prior = list(nu = 10, q = 0.95, mean_scale = 10, max_clusters = 40, power = 0.5))
	expect_identical(given$fit$augmented, fit_skewed$fit$augmented)
	expect_identical(given$fit$forest, fit_skewed$fit$forest)
	#fewer than 20 records: at least 2 clusters
	few = 1 : 15
	expect_identical(dpm_fit(X_dpm[few, ], y_dpm[few], error_prior = list(max_clusters = 2))$fit$augmented, dpm_fit(X_dpm[few, ], y_dpm[few])$fit$augmented)
	#a tenth is rounded down
	expect_identical(dpm_fit(X_dpm[1 : 39, ], y_dpm[1 : 39], error_prior = list(max_clusters = 3))$fit$augmented,
		dpm_fit(X_dpm[1 : 39, ], y_dpm[1 : 39])$fit$augmented)
})

test_that("what does not go with nonparametric errors is refused", {
	quick = function(...) build_bart_machine(..., nonparametric_errors = TRUE, num_trees = 5, num_burn_in = 5, num_samples = 5, verbose = FALSE)
	expect_error(quick(X_dpm, y_dpm, heteroskedastic = TRUE), "heteroskedastic")
	expect_error(quick(cbind(X_dpm, g = rep(letters[1 : 4], 100)), y_dpm, random_intercepts = "g"), "random_intercepts")
	expect_error(quick(X_dpm, y_dpm, censored = y_dpm > 3), "censored")
	expect_error(quick(X_dpm, y_dpm, y_upper = y_dpm + 1), "censored")
	expect_error(quick(X_dpm, exp(y_dpm), response_transform = "log"), "response_transform")
	expect_error(quick(X_dpm, y_dpm, num_warm_start = 2), "num_warm_start")
	expect_error(quick(X_dpm, y_dpm, quantile = 0.5), "quantile")
	expect_error(quick(X_dpm, factor(y_dpm > 2)), "numeric response")
	expect_error(quick(X_dpm, cut(y_dpm, 3, ordered_result = TRUE)), "numeric response")
	expect_error(quick(X_dpm, cut(y_dpm, 3)), "numeric response")
	expect_error(quick(X_dpm, y_dpm, error_prior = list(nu = 2)), "above 2")
	expect_error(quick(X_dpm, y_dpm, error_prior = list(df = 2)), "df")
	expect_error(quick(X_dpm, y_dpm, error_prior = list(3)), "name")
	expect_error(quick(X_dpm, y_dpm, error_prior = list(max_clusters = 1)), "max_clusters")
	expect_error(build_bart_machine(X_dpm, y_dpm, error_prior = list(nu = 5), verbose = FALSE), "nonparametric_errors")
	expect_error(bartMachineCV(X_dpm, y_dpm, nonparametric_errors = TRUE, verbose = FALSE), "nonparametric_errors")
	expect_error(k_fold_cv(X_dpm, y_dpm, nonparametric_errors = TRUE, verbose = FALSE), "nonparametric_errors")
	expect_error(check_assumption_error_normality(fit_skewed), "get_error_density")
	expect_error(check_assumption_homoskedasticity(fit_skewed), "nonparametric_errors")
	expect_error(check_assumption_independence(fit_skewed), "nonparametric_errors")
	expect_error(cov_importance_test(fit_skewed, "x1"), "nonparametric_errors")
	expect_error(investigate_var_importance(fit_skewed), "nonparametric_errors")
	expect_error(interaction_investigator(fit_skewed), "nonparametric_errors")
	expect_error(var_selection_by_permute(fit_skewed), "nonparametric_errors")
	expect_error(pd_plot(fit_skewed, "x1"), "nonparametric_errors")
	expect_error(rmse_by_num_trees(fit_skewed), "nonparametric_errors")
	expect_error(bart_machine_get_sd_posterior(fit_skewed, X_dpm), "heteroskedastic")
	expect_error(bart_machine_aft_survival(fit_skewed, X_dpm, 1 : 3), "censored")
	plain = build_bart_machine(X_dpm, y_dpm, num_trees = 5, num_burn_in = 5, num_samples = 5, verbose = FALSE)
	expect_error(get_error_density(plain), "nonparametric_errors")
})

test_that("summary, the variance draws and the convergence diagnostics", {
	expect_output(s <- summary(fit_skewed), "number of clusters")
	expect_null(s$normality_p_val)
	expect_equal(s$sigsq_mean, mean(get_sigsqs(fit_skewed)))
	expect_output(print(fit_skewed), "nonparametric errors")
	#get_sigsqs: the variance of the errors of each sample
	e = fit_skewed$fit$augmented$errors
	base = e$error_base
	k = e$error_num_clusters
	clusters = matrix(e$error_clusters, 3)
	expect_equal(sum(k) * 3, length(e$error_clusters))
	expect_true(all(tapply(clusters[1, ], rep(seq_along(k), k), sum) == 400))
	first = clusters[, seq_len(k[1]), drop = FALSE]
	w = first[1, ] / (400 + e$error_concentration[1])
	w0 = e$error_concentration[1] / (400 + e$error_concentration[1])
	v = sum(w * (first[3, ] + first[2, ]^2)) + w0 * base[2] * base[1] / (base[1] - 2) * (1 + 1 / base[3]) - sum(w * first[2, ])^2
	expect_equal(get_sigsqs(fit_skewed)[1], v * diff(range(y_dpm))^2, tolerance = 1e-10)
	expect_equal(length(get_sigsqs(fit_skewed, after_burn_in = FALSE)), 1 + 200 + 2 * 150)
	expect_true("sigsq" %in% bart_machine_convergence_diagnostics(fit_skewed, verbose = FALSE)$diagnostics$quantity)
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	expect_error(plot_convergence_diagnostics(fit_skewed), NA)
	expect_error(plot_y_vs_yhat(fit_skewed, prediction_intervals = TRUE), NA)
	skip_if_not_installed("generics")
	expect_equal(generics::glance(fit_skewed)$sigma, sqrt(s$sigsq_mean))
})

test_that("the model file (kind 38), the .rds export and the reference predictor", {
	X = cbind(X_dpm, z = X_dpm$x2^2)
	for (m in list(fit_skewed, dpm_fit(X, y_dpm, linear_covariates = "z", num_burn_in = 20, num_samples = 31))){
		new = if (is.null(m$additions$linear)) X_dpm[1 : 9, ] else X[1 : 9, ]
		file = tempfile(fileext = ".bart")
		again = tempfile(fileext = ".bart")
		rds = tempfile(fileext = ".rds")
		bart_machine_save(m, file)
		loaded = bart_machine_load(file)
		bart_machine_save(loaded, again)
		expect_identical(readBin(again, "raw", file.size(again)), readBin(file, "raw", file.size(file)))
		exported = bart_machine_export(m, rds)
		saveRDS(m, again)
		for (l in list(loaded, bart_machine_import(rds), readRDS(again))){
			expect_identical(predict(l, new), predict(m, new))
			expect_identical(calc_prediction_intervals(l, new), calc_prediction_intervals(m, new))
			expect_identical(calc_credible_intervals(l, new), calc_credible_intervals(m, new))
			expect_identical(get_error_density(l), get_error_density(m))
			expect_identical(get_sigsqs(l), get_sigsqs(m))
			expect_output(print(l), "number of clusters")
		}
		ref = new.env()
		sys.source(system.file("export", "reference_predictor.R", package = "bartMachine"), envir = ref)
		expect_equal(unname(ref$bart_export_posterior(exported, new)$y_hat_posterior_samples),
			unname(bart_machine_get_posterior(m, new)$y_hat_posterior_samples), tolerance = 1e-12)
		pi = calc_prediction_intervals(m, new, conf_level = 0.9)
		expect_equal(ref$bart_export_error_cdf(exported, new, pi[, 1]), rep(0.05, 9), tolerance = 1e-9)
		expect_equal(ref$bart_export_error_cdf(exported, new, pi[, 2]), rep(0.95, 9), tolerance = 1e-9)
	}
	#damaged numbers of variable length are refused, not read
	damage = function(change){
		bad = exported
		bad$additions$fit$errors = change(bad$additions$fit$errors)
		imported = bart_machine_import(bad)
		expect_error(calc_prediction_intervals(imported, new), "error distribution|numbers")
	}
	damage(function(e){ e$error_num_clusters[1] = e$error_num_clusters[1] + 1; e })
	damage(function(e){ e$error_num_clusters[1] = 1e9; e })
	damage(function(e){ e$error_clusters = e$error_clusters[-1]; e })
	damage(function(e){ e$error_concentration = e$error_concentration[-1]; e })
	damage(function(e){ e$error_base = NULL; e })
})

test_that("summary gives the held-out error, and advises k_fold_cv() only to models that it takes", {
	out = capture.output(s <- summary(fit_skewed, new_data = X_dpm[1 : 50, ], new_y = y_dpm[1 : 50]))
	expect_true(is.finite(s$held_out_rmse) && s$held_out_coverage > 0.8)
	expect_false(any(grepl("k_fold_cv", capture.output(summary(fit_skewed)))))
})
