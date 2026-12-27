# response_transform = "log": the model is that of log(y), and only its predictions return to the scale of y

set.seed(77)
n_rt = 150
X_rt = data.frame(x1 = runif(n_rt), x2 = runif(n_rt), g = factor(sample(c("a", "b"), n_rt, TRUE)))
y_rt = exp(1 + 2 * X_rt$x1 + X_rt$x2 + rnorm(n_rt, 0, 0.5))
new_rt = data.frame(x1 = c(0.1, 0.5, 0.9), x2 = 0.5, g = factor(c("a", "b", "a"), levels = c("a", "b")))
args_rt = list(num_trees = 20, num_burn_in = 50, num_samples = 100, num_chains = 1, seed = 5, verbose = FALSE)
fit_rt = function(y, ...) do.call(bartMachine, c(list(X_rt, y), args_rt, list(...)))
log_y = bartMachine:::bart_log_response_cpp(y_rt) # the engine's log, which can differ from R's in the last bit
of_log = fit_rt(log_y) # by hand
logged = fit_rt(y_rt, response_transform = "log")

test_that("the option is off by default and leaves no trace when off", {
	plain = fit_rt(y_rt)
	expect_null(plain$response_transform)
	off = fit_rt(y_rt, response_transform = "none")
	expect_null(off$response_transform)
	expect_identical(predict(off, new_rt), predict(plain, new_rt))
	expect_identical(off$y, y_rt)
})

test_that("the model is that of log(y)", {
	expect_identical(logged$response_transform, "log")
	expect_identical(logged$y, log_y)
	expect_equal(log_y, log(y_rt), tolerance = 1e-14)
	expect_identical(logged$y_hat_train, of_log$y_hat_train)
	expect_identical(logged$residuals, of_log$residuals)
	expect_identical(get_sigsqs(logged, verbose = FALSE), get_sigsqs(of_log, verbose = FALSE))
	expect_identical(check_assumption_error_normality(logged, plot = FALSE)$p_value, check_assumption_error_normality(of_log, plot = FALSE)$p_value)
	Xy = cbind(X_rt, y = y_rt)
	expect_identical(predict(do.call(bartMachine, c(list(Xy = Xy, response_transform = "log"), args_rt)), new_rt), predict(logged, new_rt))
})

test_that("predictions are the posterior of E(y | x) on the scale of y", {
	f = bart_machine_get_posterior(of_log, new_rt)$y_hat_posterior_samples
	by_hand = exp(sweep(f, 2, get_sigsqs(of_log, verbose = FALSE) / 2, "+"))
	post = bart_machine_get_posterior(logged, new_rt)
	expect_equal(post$y_hat_posterior_samples, by_hand, tolerance = 1e-12)
	expect_equal(post$y_hat, rowMeans(by_hand), tolerance = 1e-12)
	expect_identical(predict(logged, new_rt), post$y_hat)
	ci = calc_credible_intervals(logged, new_rt, 0.9)
	expect_identical(colnames(ci), c("ci_lower", "ci_upper"))
	expect_true(all(ci[, 1] < post$y_hat & post$y_hat < ci[, 2]))
	#a quantile of the draws lies between the draws around it
	expect_true(all(ci[, 1] >= apply(by_hand, 1, min) & ci[, 2] <= apply(by_hand, 1, max)))
	expect_equal(calc_prediction_intervals(logged, new_rt), exp(calc_prediction_intervals(of_log, new_rt)), tolerance = 1e-12)
	oos = bart_predict_for_test_data(logged, X_rt, y_rt)
	expect_equal(oos$rmse, sqrt(mean((y_rt - predict(logged, X_rt))^2)), tolerance = 1e-12)
})

test_that("predictions do not depend on how many rows are held in memory", {
	whole = list(predict(logged, X_rt), calc_credible_intervals(logged, X_rt))
	bartMachine:::clear_prediction_cache()
	testthat::local_mocked_bindings(MAX_CACHED_DRAWS = 700, .package = "bartMachine") # 7 rows at a time
	expect_identical(list(predict(logged, X_rt), calc_credible_intervals(logged, X_rt)), whole)
	expect_identical(predict(logged, X_rt[1, ]), whole[[1]][1])
})

test_that("a heteroskedastic model uses the variance of each row", {
	het = fit_rt(y_rt, response_transform = "log", heteroskedastic = TRUE)
	by_hand = fit_rt(log_y, heteroskedastic = TRUE)
	f = bart_machine_get_posterior(by_hand, new_rt)$y_hat_posterior_samples
	s = bart_machine_get_sd_posterior(by_hand, new_rt)$sd_posterior_samples
	expect_equal(predict(het, new_rt), rowMeans(exp(f + s^2 / 2)), tolerance = 1e-10)
	expect_equal(calc_prediction_intervals(het, new_rt), exp(calc_prediction_intervals(by_hand, new_rt)), tolerance = 1e-12)
})

test_that("k_fold_cv gives errors on the scale of y", {
	folds = rep(1 : 3, length.out = n_rt)
	cv = do.call(k_fold_cv, c(list(X_rt, y_rt, folds_vec = folds, response_transform = "log"), args_rt[names(args_rt) != "verbose"]))
	expect_identical(names(cv), names(do.call(k_fold_cv, c(list(X_rt, y_rt, folds_vec = folds), args_rt[names(args_rt) != "verbose"]))))
	expect_equal(cv$rmse, sqrt(mean((y_rt - cv$y_hat)^2)), tolerance = 1e-12)
	fold_1 = do.call(bartMachine, c(list(X_rt[folds != 1, ], y_rt[folds != 1], response_transform = "log"), args_rt))
	expect_equal(cv$y_hat[folds == 1], predict(fold_1, X_rt[folds == 1, ]), tolerance = 1e-12)
	tuned = bartMachineCV(X_rt, y_rt, num_trees_cvs = 10, k_cvs = c(2, 3), nu_q_cvs = list(c(3, 0.9)), k_folds = 2, num_burn_in = 20, num_samples = 30,
		num_chains = 1, seed = 1, verbose = FALSE, response_transform = "log")
	expect_identical(tuned$response_transform, "log")
	expect_true(all(tuned$cv_stats[, "oos_error"] < sd(log(y_rt)) * 1.5)) # on the scale of log(y)
})

test_that("the functions around a model use one scale", {
	arr = bartMachineArr(logged, R = 2)
	expect_equal(predict_bartMachineArr(arr, new_rt), (predict(arr[[1]], new_rt) + predict(arr[[2]], new_rt)) / 2, tolerance = 1e-12)
	expect_identical(length(predict_bartMachineArr(arr, new_rt[1, ])), 1L)
	p = plot_y_vs_yhat(logged, credible_intervals = TRUE, verbose = FALSE)
	expect_equal(p$data$actual, y_rt, tolerance = 1e-12)
	expect_equal(p$data$fitted, predict(logged, X_rt), tolerance = 1e-12)
	expect_true(all(p$data$lower < p$data$fitted & p$data$fitted < p$data$upper))
	expect_equal(bart_machine_convergence_diagnostics(logged, verbose = FALSE)$diagnostics, bart_machine_convergence_diagnostics(of_log, verbose = FALSE)$diagnostics)
	expect_output(summary(logged), "Model of log(y)", fixed = TRUE)
	expect_identical(summary(logged, verbose = FALSE)$rmse, summary(of_log, verbose = FALSE)$rmse)
	file = tempfile(fileext = ".rds")
	saveRDS(logged, file)
	expect_identical(predict(readRDS(file), new_rt), predict(logged, new_rt))
})

test_that("what it cannot do is an error that says so", {
	expect_error(fit_rt(y_rt - 5, response_transform = "log"), "needs y > 0")
	expect_error(fit_rt(replace(y_rt, 1, 0), response_transform = "log"), "bart_machine_hurdle")
	expect_error(fit_rt(factor(y_rt > 5), response_transform = "log"), "for regression")
	expect_error(fit_rt(factor(rep(1 : 3, 50)), response_transform = "log"), "for regression")
	expect_error(fit_rt(y_rt, response_transform = "log", censored = y_rt > 20), "does not support censored")
	expect_error(fit_rt(y_rt, response_transform = "sqrt"), "response_transform")
	expect_error(fit_rt(replace(y_rt, 1, NA), response_transform = "log"), "missing values")
})

test_that("transform_response() checks and transforms the response", {
	transform = bartMachine:::transform_response
	expect_identical(transform(c(-1, 0, 2), "none", NULL, NULL), c(-1, 0, 2))
	expect_equal(transform(c(1, exp(2)), "log", NULL, NULL), c(0, 2), tolerance = 1e-14)
	expect_equal(transform(1 : 3, "log", NULL, NULL), log(1 : 3), tolerance = 1e-14) # integers
	expect_identical(transform(c(1, NA), "log", NULL, NULL), c(0, NA)) # a missing value is reported later, as for any model
	expect_error(transform(c(0, -1, 2), "log", NULL, NULL), "2 of the 3 values")
	expect_error(transform(factor(1 : 2), "log", NULL, NULL), "must be numeric")
	expect_error(transform(1 : 2, "log", c(TRUE, FALSE), NULL), "does not support censored")
	expect_error(transform(1 : 2, "log", NULL, 2 : 3), "does not support censored")
})

test_that("the scale of a model can be asked for and set aside", {
	expect_true(bartMachine:::models_log_response(logged))
	expect_false(bartMachine:::models_log_response(of_log))
	expect_false(bartMachine:::models_log_response(bartMachine:::on_modelled_scale(logged)))
	expect_identical(predict(bartMachine:::on_modelled_scale(logged), new_rt), predict(of_log, new_rt))
	expect_equal(bartMachine:::response_on_prediction_scale(logged), y_rt, tolerance = 1e-12)
	expect_identical(bartMachine:::response_on_prediction_scale(of_log), log_y)
})

test_that("the mean of y is above its median, and predictions are nearer to the truth than exp() of those of log(y)", {
	expect_true(all(predict(logged, X_rt) > exp(predict(of_log, X_rt))))
	# the average prediction is near the average response; without sigma^2 / 2 it is too small
	expect_lt(abs(mean(predict(logged, X_rt)) / mean(y_rt) - 1), 0.1)
	expect_lt(mean(exp(predict(of_log, X_rt))), mean(y_rt))
})

test_that("an integer response is modelled as its logarithm", {
	y_int = as.integer(ceiling(y_rt))
	a = fit_rt(y_int, response_transform = "log")
	expect_identical(predict(a, new_rt), predict(fit_rt(as.numeric(y_int), response_transform = "log"), new_rt))
})

test_that("a linear part, random intercepts and missing data work with it", {
	X_group = cbind(X_rt, site = factor(rep(1 : 10, length.out = n_rt)))
	new_group = cbind(new_rt, site = factor(1 : 3, levels = 1 : 10))
	more = list(random_intercepts = "site", linear_covariates = "x2")
	with_args = function(y, ...) do.call(bartMachine, c(list(X_group, y), args_rt, more, list(...)))
	a = with_args(y_rt, response_transform = "log")
	b = with_args(log_y)
	post = bartMachine:::additions_posterior(b, bartMachine:::prepare_prediction_data(b, new_group))
	expect_equal(predict(a, new_group), rowMeans(exp(post$draws + post$noise_variance / 2)), tolerance = 1e-10)
	expect_equal(calc_prediction_intervals(a, new_group), exp(calc_prediction_intervals(b, new_group)), tolerance = 1e-12)

	X_missing = X_rt
	X_missing$x2[seq(1, n_rt, by = 7)] = NA
	m = do.call(bartMachine, c(list(X_missing, y_rt, use_missing_data = TRUE, response_transform = "log"), args_rt))
	hats = predict(m, X_missing)
	expect_length(hats, n_rt)
	expect_true(all(is.finite(hats) & hats > 0))
})

test_that("diagnostics and interpretation are those of the model of log(y)", {
	expect_identical(get_var_props_over_chain(logged), get_var_props_over_chain(of_log))
	same = function(f) expect_equal(f(logged), f(of_log), ignore_attr = TRUE)
	same(function(m) check_assumption_homoskedasticity(m, tests = c("breusch_pagan", "white"), plot = FALSE)$p_value)
	same(function(m) get_projection_weights(m, new_rt, regression_kludge = TRUE))
	same(function(m) {
		set.seed(1)
		cov_importance_test(m, covariates = "x1", num_permutations = 5, plot = FALSE, verbose = FALSE)[c("observed_error_estimate", "pval")]
	})
	pd = function(m) pd_plot(m, j = "x1", verbose = FALSE)
	same(function(m) pd(m)$bart_avg_predictions_by_quantile)
	expect_identical(pd(logged)$plot$labels$y, "Partial Effect (log y)")
	expect_identical(pd(of_log)$plot$labels$y, "Partial Effect")
})

test_that("a saved, loaded, exported or imported model predicts the same, with or without additions to the sampler", {
	X_group = cbind(X_rt, site = factor(rep(1 : 10, length.out = n_rt)))
	new_group = cbind(new_rt, site = factor(1 : 3, levels = 1 : 10))
	models = list(list(logged, new_rt), list(fit_rt(y_rt, response_transform = "log", heteroskedastic = TRUE), new_rt),
		list(do.call(bartMachine, c(list(X_group, y_rt, random_intercepts = "site", linear_covariates = "x2", response_transform = "log"), args_rt)), new_group))
	for (m in models){
		file = tempfile(fileext = ".bart")
		bart_machine_save(m[[1]], file)
		loaded = bart_machine_load(file)
		rds = tempfile(fileext = ".rds")
		bart_machine_export(m[[1]], rds)
		for (other in list(loaded, bart_machine_import(rds))){
			expect_identical(other$response_transform, "log")
			expect_identical(is.null(other$additions), is.null(m[[1]]$additions))
			expect_identical(predict(other, m[[2]]), predict(m[[1]], m[[2]]))
			expect_identical(calc_credible_intervals(other, m[[2]]), calc_credible_intervals(m[[1]], m[[2]]))
			expect_identical(calc_prediction_intervals(other, m[[2]]), calc_prediction_intervals(m[[1]], m[[2]]))
		}
		again = tempfile(fileext = ".bart")
		bart_machine_save(loaded, again)
		expect_identical(readBin(again, "raw", 1e7), readBin(file, "raw", 1e7))
	}
})
