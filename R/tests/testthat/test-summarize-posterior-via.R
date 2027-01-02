# summarize_posterior_via: the prediction of a regression is the mean, the median or the mode of the posterior draws

set.seed(31)
n_sp = 120
X_sp = data.frame(x1 = runif(n_sp), x2 = runif(n_sp), g = factor(sample(c("a", "b", "c"), n_sp, TRUE)))
y_sp = 1 + 2 * X_sp$x1 + X_sp$x2 + rnorm(n_sp, 0, 0.5)
new_sp = X_sp[c(3, 50, 7, 99, 20), ]
args_sp = list(num_trees = 15, num_burn_in = 50, num_samples = 200, num_chains = 2, seed = 5, verbose = FALSE)
fit_sp = function(y, ...) do.call(bartMachine, c(list(X_sp, y), args_sp, list(...)))

#the mode by its definition, in R
mode_sp = function(x){
	bandwidth = 0.9 * min(sd(x), IQR(x) / 1.34) * length(x)^-0.2
	ends = quantile(x, c(0.01, 0.99))
	at = seq(ends[1], ends[2], length.out = 512)
	at[which.max(vapply(at, function(a) sum(exp(-0.5 * ((x - a) / bandwidth)^2)), 0))]
}

expect_summaries = function(model, new = new_sp, tolerance = 1e-9){
	draws = bart_machine_get_posterior(model, new)$y_hat_posterior_samples
	for (in_memory in c(TRUE, FALSE)){
		expect_equal(predict(model, new, summarize_posterior_via = "median", keep_in_memory = in_memory), apply(draws, 1, median), tolerance = 1e-14)
		expect_equal(predict(model, new, summarize_posterior_via = "mode", keep_in_memory = in_memory), apply(draws, 1, mode_sp), tolerance = tolerance)
	}
	expect_identical(predict(model, new), predict(model, new, summarize_posterior_via = "mean"))
}

models_sp = list(
	plain = fit_sp(y_sp),
	heteroskedastic = fit_sp(y_sp, heteroskedastic = TRUE),
	linear = fit_sp(y_sp, linear_covariates = "x2"),
	intercepts = fit_sp(y_sp, random_intercepts = "g"),
	censored = fit_sp(y_sp, censored = seq_len(n_sp) %% 5 == 0),
	errors = fit_sp(y_sp, nonparametric_errors = TRUE),
	quantile = fit_sp(y_sp, quantile = 0.8),
	log = fit_sp(exp(y_sp), response_transform = "log"),
	log_mixed = fit_sp(exp(y_sp), response_transform = "log", random_intercepts = "g", heteroskedastic = TRUE),
	soft = fit_sp(y_sp, soft_splits = TRUE)
)

test_that("every kind of regression gives the median and the mode of its draws", {
	for (name in names(models_sp)) {
		expect_summaries(models_sp[[name]])
	}
	for (name in setdiff(names(models_sp), "soft")) { #and a model that was loaded from a file
		file = tempfile(fileext = ".bart")
		bart_machine_save(models_sp[[name]], file)
		loaded = bart_machine_load(file)
		for (via in c("mean", "median", "mode")) {
			expect_identical(predict(loaded, new_sp, summarize_posterior_via = via), predict(models_sp[[name]], new_sp, summarize_posterior_via = via))
		}
		unlink(file)
	}
})

test_that("neither the number of cores nor that of the rows held in memory matters", {
	on.exit(set_bart_machine_num_cores(BART_TESTS$core_count))
	for (name in c("plain", "log", "heteroskedastic")) {
		for (via in c("median", "mode")) {
			whole = predict(models_sp[[name]], X_sp, summarize_posterior_via = via)
			for (cores in c(1, 3)) {
				invisible(capture.output(set_bart_machine_num_cores(cores)))
				bartMachine:::clear_prediction_cache()
				expect_identical(predict(models_sp[[name]], X_sp, summarize_posterior_via = via), whole)
			}
			bartMachine:::clear_prediction_cache()
			testthat::with_mocked_bindings(expect_identical(predict(models_sp[[name]], X_sp, summarize_posterior_via = via), whole),
				MAX_CACHED_DRAWS = 1000, .package = "bartMachine") #5 rows at a time, or no draws at all
		}
	}
})

test_that("bart_predict_for_test_data has the errors of these predictions", {
	for (via in c("mean", "median", "mode")) {
		test = bart_predict_for_test_data(models_sp$plain, X_sp, y_sp, summarize_posterior_via = via)
		y_hat = predict(models_sp$plain, X_sp, summarize_posterior_via = via)
		expect_identical(test$y_hat, y_hat)
		expect_equal(test$rmse, sqrt(mean((y_sp - y_hat)^2)), tolerance = 1e-12)
		of_quantile = bart_predict_for_test_data(models_sp$quantile, X_sp, y_sp, summarize_posterior_via = via)
		expect_identical(of_quantile$y_hat, predict(models_sp$quantile, X_sp, summarize_posterior_via = via))
		e = y_sp - of_quantile$y_hat
		expect_equal(of_quantile$check_loss, mean(ifelse(e > 0, 0.8 * e, -0.2 * e)), tolerance = 1e-12)
	}
})

test_that("k_fold_cv predicts so, with the same models, and its errors are those of these predictions", {
	folds = rep(1 : 3, length.out = n_sp)
	cv = function(y, via = NULL, ...) do.call(k_fold_cv, c(list(X_sp, y, folds_vec = folds), args_sp[names(args_sp) != "verbose"], if (!is.null(via)) list(summarize_posterior_via = via), list(...)))
	cases = list(list(y_sp), list(y_sp, heteroskedastic = TRUE), list(y_sp, loss_function = "log_density"), list(exp(y_sp), response_transform = "log"), list(y_sp, quantile = 0.8))
	for (case in cases) {
		mean = do.call(cv, case)
		expect_identical(do.call(cv, c(case, via = "mean")), mean)
		for (via in c("median", "mode")) {
			other = do.call(cv, c(case, via = via))
			expect_identical(names(other), names(mean))
			expect_false(identical(other$y_hat, mean$y_hat))
			expect_gt(cor(other$y_hat, mean$y_hat), 0.95)
			if (is.null(case$quantile)) expect_equal(other$rmse, sqrt(mean((case[[1]] - other$y_hat)^2)), tolerance = 1e-12)
			expect_identical(other$log_density, mean$log_density) #of the same models
		}
	}
	#the models of the folds of a model of log(y) and of a quantile are those that bartMachine() builds
	for (given in list(list(y = exp(y_sp), response_transform = "log"), list(y = y_sp, quantile = 0.8))) {
		fold_1 = do.call(bartMachine, c(list(X_sp[folds != 1, ], given$y[folds != 1]), args_sp, given[-1]))
		expect_identical(do.call(cv, c(unname(given[1]), given[-1], via = "median"))$y_hat[folds == 1], predict(fold_1, X_sp[folds == 1, ], summarize_posterior_via = "median"))
	}
	#with one draw all three are this draw
	single = function(via) k_fold_cv(X_sp, y_sp, folds_vec = folds, num_trees = 5, num_burn_in = 20, num_samples = 1, num_chains = 1, seed = 1, summarize_posterior_via = via)
	expect_identical(single("median"), single("mean"))
	expect_identical(single("mode"), single("mean"))
})

test_that("models whose predictions are probabilities take only the mean", {
	two = do.call(bartMachine, c(list(X_sp, factor(y_sp > 2.5)), args_sp))
	three = do.call(bartMachine, c(list(X_sp, cut(y_sp, c(-Inf, 2, 3, Inf), labels = c("l", "m", "h"))), args_sp))
	ordered = do.call(bartMachine, c(list(X_sp, cut(y_sp, c(-Inf, 2, 3, Inf), labels = c("l", "m", "h"), ordered_result = TRUE)), args_sp))
	for (model in list(two, three, ordered)) {
		for (via in c("median", "mode")) {
			expect_error(predict(model, new_sp, summarize_posterior_via = via), "is for regression: the predictions of this model are the posterior means of class probabilities")
			expect_error(predict(model, new_sp, type = "class", summarize_posterior_via = via), "is for regression")
			expect_error(bart_predict_for_test_data(model, X_sp, factor(y_sp > 2.5), summarize_posterior_via = via), "is for regression")
		}
		expect_identical(predict(model, new_sp, summarize_posterior_via = "mean"), predict(model, new_sp))
	}
	expect_error(k_fold_cv(X_sp, factor(y_sp > 2.5), summarize_posterior_via = "median"), "is for regression")
	expect_error(k_fold_cv(X_sp, cut(y_sp, c(-Inf, 2, 3, Inf), ordered_result = TRUE), summarize_posterior_via = "mode"), "is for regression")
	expect_error(predict(models_sp$plain, new_sp, summarize_posterior_via = "average"), "summarize_posterior_via")
	expect_error(k_fold_cv(X_sp, y_sp, summarize_posterior_via = "average"), "summarize_posterior_via")
	expect_error(bart_predict_for_test_data(models_sp$plain, X_sp, y_sp, summarize_posterior_via = NA), "summarize_posterior_via")
})

test_that("a mean that a few extreme draws rule gives one warning, for models of log(y) only", {
	#a prior of the noise that lets s^2(x) be anything
	wild = function(y, ...) fit_sp(y, heteroskedastic = TRUE, variance_prior_sd = 10, num_variance_trees = 5, ...)
	model = wild(exp(2 * y_sp), response_transform = "log")
	draws = suppressWarnings(bart_machine_get_posterior(model, X_sp)$y_hat_posterior_samples)
	scaled = draws / apply(draws, 1, max)
	num_bad = sum(!is.finite(rowSums(draws)) | rowSums(scaled)^2 / rowSums(scaled^2) < 0.1 * ncol(draws), na.rm = TRUE)
	expect_gt(num_bad, 0)
	told = function(expr){
		texts = character(0)
		value = withCallingHandlers(expr, warning = function(w){
			texts <<- c(texts, conditionMessage(w))
			invokeRestart("muffleWarning")
		})
		list(value = value, texts = texts)
	}
	mean = told(predict(model, X_sp))
	expect_length(mean$texts, 1)
	expect_match(mean$texts, paste0("The predictions of ", num_bad, " of the ", n_sp, " rows are posterior means that a few extreme draws rule"), fixed = TRUE)
	expect_match(mean$texts, "summarize_posterior_via = \"median\"", fixed = TRUE)
	expect_length(told(bart_predict_for_test_data(model, X_sp, exp(2 * y_sp)))$texts, 1)
	#the held-out error of the summary and the plot are of these means
	held_out = told(summary(model, verbose = FALSE, new_data = X_sp, new_y = exp(2 * y_sp)))
	expect_identical(held_out$texts, mean$texts)
	expect_equal(held_out$value$held_out_rmse, sqrt(mean((exp(2 * y_sp) - mean$value)^2)))
	expect_identical(told(plot_y_vs_yhat(model, X_sp, exp(2 * y_sp), prediction_intervals = TRUE, verbose = FALSE))$texts, mean$texts)
	expect_silent(summary(models_sp$log, verbose = FALSE, new_data = X_sp, new_y = exp(y_sp)))
	testthat::with_mocked_bindings(expect_identical(told(predict(model, X_sp))$texts, mean$texts), MAX_CACHED_DRAWS = 1000, .package = "bartMachine")
	for (via in c("median", "mode")) {
		expect_silent(y_hat <- predict(model, X_sp, summarize_posterior_via = via))
		expect_true(all(is.finite(y_hat)))
	}
	#once, and not for every fold
	cv = told(k_fold_cv(X_sp, exp(2 * y_sp), k_folds = 4, num_trees = 15, num_burn_in = 50, num_samples = 200, seed = 5, response_transform = "log", heteroskedastic = TRUE,
		variance_prior_sd = 10, num_variance_trees = 5))
	expect_length(cv$texts, 1)
	expect_match(cv$texts, paste("of the", n_sp, "rows"), fixed = TRUE)
	expect_silent(k_fold_cv(X_sp, exp(2 * y_sp), k_folds = 4, num_trees = 15, num_burn_in = 50, num_samples = 200, seed = 5, response_transform = "log", heteroskedastic = TRUE,
		variance_prior_sd = 10, num_variance_trees = 5, summarize_posterior_via = "median"))
	#not for a model of y, nor for a model of log(y) whose draws behave
	expect_silent(predict(wild(y_sp), X_sp))
	expect_silent(predict(models_sp$log, X_sp))
	#the means that come with the draws are the same
	post = told(bart_machine_get_posterior(model, X_sp))
	expect_identical(post$texts, mean$texts)
	expect_identical(post$value$y_hat, mean$value)
	expect_silent(bart_machine_get_posterior(models_sp$log, new_sp))
	#functions that do not use them say nothing
	expect_silent(calc_credible_intervals(model, new_sp))
})

test_that("the average of several models of log(y) gives the warning too, once", {
	#a constant noise so large that exp(sigma^2 / 2) varies by many orders of magnitude between the draws
	set.seed(2)
	y = exp(60 * rnorm(n_sp))
	arr = bartMachineArr(fit_sp(y, response_transform = "log"), R = 3)
	texts = character(0)
	average = withCallingHandlers(predict_bartMachineArr(arr, X_sp), warning = function(w){
		texts <<- c(texts, conditionMessage(w))
		invokeRestart("muffleWarning")
	})
	expect_length(texts, 1)
	expect_match(texts, paste("of the", n_sp, "rows are posterior means that a few extreme draws rule"), fixed = TRUE)
	expect_identical(average, rowMeans(vapply(arr, function(m) suppressWarnings(predict(m, X_sp)), double(n_sp))))
	#a few rows at a time
	expect_identical(testthat::with_mocked_bindings(suppressWarnings(predict_bartMachineArr(arr, X_sp)), MAX_CACHED_DRAWS = 1000, .package = "bartMachine"), average)
	expect_silent(predict_bartMachineArr(bartMachineArr(models_sp$log, R = 2), new_sp))
})

test_that("medians and modes survive draws that are huge or infinite", {
	summaries = function(draws, via) bartMachine:::bart_summarize_draws_cpp(matrix(draws, 1), NULL, NULL, via, 1L)
	set.seed(1)
	draws = exp(rnorm(1000))
	mode = summaries(draws, "mode")
	expect_equal(mode, mode_sp(draws), tolerance = 1e-9)
	for (far in c(1e97, 1e300, Inf)) {
		with_far = replace(draws, 1 : 50, far)
		expect_equal(summaries(with_far, "median"), median(with_far))
		expect_lt(abs(summaries(with_far, "mode") - mode), 0.2)
	}
	half = replace(draws, 1 : 500, Inf)
	expect_identical(summaries(half, "median"), Inf)
	expect_identical(summaries(half, "mode"), Inf)
	expect_true(is.finite(summaries(half[-1], "mode")))
	expect_identical(summaries(rep(3, 100), "mode"), 3)
	expect_true(is.nan(summaries(c(1, NaN, 3), "median")))
})
