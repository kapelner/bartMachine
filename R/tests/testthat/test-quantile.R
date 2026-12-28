#Quantile BART: the argument quantile. The latent-weight step is checked in cpp_tests/test_quantile.cpp, the posterior by calibration/stationarity/exact_check.R

quantile_data = function(n = 1000, seed = 1){
	set.seed(seed)
	X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
	#skewed noise whose sd grows with x2: the p quantile is 3 x1 - (0.5 + x2) log(1 - p)
	list(X = X, y = 3 * X$x1 + (0.5 + X$x2) * rexp(n), truth = function(p) 3 * X$x1 - (0.5 + X$x2) * log(1 - p))
}
fit_quantile = function(X, y, quantile, ..., num_trees = 20, num_burn_in = 200, num_samples = 400, seed = 7, num_chains = 2){
	build_bart_machine(X, y, quantile = quantile, num_trees = num_trees, num_burn_in = num_burn_in, num_samples = num_samples, seed = seed, num_chains = num_chains,
		verbose = FALSE, ...)
}
d = quantile_data()
small = fit_quantile(d$X[1 : 150, ], d$y[1 : 150], 0.8, num_burn_in = 50, num_samples = 100)
x_new = d$X[151 : 170, ]

test_that("the quantiles of skewed data are found, unlike by the mean", {
	at = list()
	for (p in c(0.1, 0.5, 0.9)){
		bm = fit_quantile(d$X, d$y, p)
		truth = d$truth(p)
		expect_lt(mean((bm$y_hat_train - truth)^2), (if (p == 0.9) 0.6 else 0.3) * var(truth)) #few responses are near the upper quantile
		expect_lt(abs(mean(bm$y_hat_train - truth)), if (p == 0.9) 0.25 else 0.15) #0.156 here at 0.9 (0.150 with k = 2); 0.07 on average over 3 data sets
		expect_lt(abs(bm$share_below_train - p), 0.04)
		ci = calc_credible_intervals(bm, d$X)
		expect_true(all(ci[, 1] <= bm$y_hat_train & bm$y_hat_train <= ci[, 2]))
		expect_gt(mean(ci[, 1] <= truth & truth <= ci[, 2]), 0.7)
		at[[as.character(p)]] = bm$y_hat_train
	}
	expect_gt(mean(at[["0.1"]] < at[["0.5"]] & at[["0.5"]] < at[["0.9"]]), 0.98)
	#the interval between two of them has the coverage of its probabilities in new data
	new = quantile_data(seed = 2)
	inside = predict(fit_quantile(d$X, d$y, 0.1), new$X) <= new$y & new$y <= predict(fit_quantile(d$X, d$y, 0.9), new$X)
	expect_lt(abs(mean(inside) - 0.8), 0.06)
})

test_that("predictions, draws and in-sample statistics agree", {
	X = d$X[1 : 150, ]
	y = d$y[1 : 150]
	post = bart_machine_get_posterior(small, X)
	expect_equal(post$y_hat, rowMeans(post$y_hat_posterior_samples), tolerance = 1e-12)
	expect_equal(small$y_hat_train, post$y_hat, tolerance = 1e-10)
	e = y - small$y_hat_train
	loss = function(e) mean(ifelse(e < 0, -0.2, 0.8) * e)
	expect_equal(small$residuals, e)
	expect_equal(small$check_loss_train, loss(e), tolerance = 1e-12)
	expect_equal(small$PseudoR1, 1 - loss(e) / loss(y - sort(y)[120]), tolerance = 1e-12)
	expect_equal(small$share_below_train, mean(e <= 0))
	for (name in c("L1_err_train", "L2_err_train", "rmse_train", "PseudoRsq")) expect_null(small[[name]])
	test = bart_predict_for_test_data(small, x_new, d$y[151 : 170], verbose = FALSE)
	expect_equal(test$check_loss, loss(d$y[151 : 170] - predict(small, x_new)), tolerance = 1e-12)
	expect_equal(test$e, d$y[151 : 170] - test$y_hat)
	expect_null(test$rmse)
	expect_equal(length(get_sigsqs(small)), 100)
	expect_true(all(get_sigsqs(small) > 0))
	expect_output(s <- summary(small), "0.8 quantile of y")
	expect_equal(s$check_loss, small$check_loss_train)
	expect_null(s$normality_p_val)
	g = bartMachine:::glance.bartMachine(small)
	expect_equal(g$quantile, 0.8)
	expect_true(is.na(g$rmse) && is.na(g$sigma))
	expect_s3_class(bart_machine_convergence_diagnostics(small, verbose = FALSE), "bartMachine_convergence")
	pdf(NULL)
	on.exit(dev.off())
	expect_s3_class(plot_y_vs_yhat(small, verbose = FALSE), "ggplot")
	node = extract_raw_node_data(small)[[1]]
	expect_true(is.na(node$posterior_var))
})

test_that("the seed decides the model, whatever the number of threads and the units of y", {
	cores = bart_machine_num_cores()
	on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
	X = d$X[1 : 150, ]
	y = d$y[1 : 150]
	fits = lapply(c(1, 3), function(threads){
		set_bart_machine_num_cores(threads, verbose = FALSE)
		fit_quantile(X, y, 0.3, num_burn_in = 50, num_samples = 90, num_chains = 3)
	})
	expect_identical(predict(fits[[1]], x_new), predict(fits[[2]], x_new))
	expect_identical(get_sigsqs(fits[[1]]), get_sigsqs(fits[[2]]))
	expect_false(identical(predict(fits[[1]], x_new), predict(fit_quantile(X, y, 0.3, num_burn_in = 50, num_samples = 90, num_chains = 3, seed = 8), x_new)))
	#a power of 2 changes no rounding
	expect_equal(predict(fit_quantile(X, 1024 * y, 0.3, num_burn_in = 50, num_samples = 90, num_chains = 3), x_new), 1024 * predict(fits[[1]], x_new), tolerance = 1e-10)
	#off, the model is that without the argument
	plain = function(...) build_bart_machine(X, y, num_trees = 10, num_burn_in = 20, num_samples = 50, seed = 1, num_chains = 1, verbose = FALSE, ...)
	expect_identical(predict(plain(), x_new), predict(plain(quantile = NULL), x_new))
	expect_null(plain()$additions)
})

test_that("tied responses, tiny and extreme settings give finite models", {
	y = pmax(0, d$y[1 : 150] - 2) #many zeros
	for (p in c(0.001, 0.05, 0.5, 0.999)){
		bm = fit_quantile(d$X[1 : 150, ], y, p, num_burn_in = 100, num_samples = 200)
		expect_true(all(is.finite(bart_machine_get_posterior(bm, x_new)$y_hat_posterior_samples)))
		expect_true(all(is.finite(get_sigsqs(bm)) & get_sigsqs(bm) > 0))
	}
	expect_true(all(is.finite(predict(fit_quantile(d$X[1 : 3, ], d$y[1 : 3], 0.5, num_burn_in = 20, num_samples = 20), x_new))))
})

test_that("missing data, a linear part, random intercepts and the options of the trees work with a quantile", {
	set.seed(3)
	n = 400
	X = data.frame(x1 = runif(n), x2 = runif(n), g = factor(sample(letters[1 : 4], n, TRUE)))
	b = c(a = -2, b = 0, c = 1, d = 3)
	y = 5 * X$x1 + b[as.character(X$g)] + rexp(n)
	bm = fit_quantile(X, y, 0.5, linear_covariates = "x1", random_intercepts = "g", num_burn_in = 300)
	draws = get_linear_part(bm)
	expect_lt(abs(mean(draws$beta) - 5), 0.5)
	expect_gt(cor(colMeans(draws$random_intercepts), b), 0.98)
	expect_equal(bm$y_hat_train, predict(bm, X), tolerance = 1e-10)
	new = X[1 : 2, ]
	new$g = factor("new")
	expect_true(all(is.finite(predict(bm, new))))
	file = tempfile()
	for (route in list(c(bart_machine_save, bart_machine_load), c(bart_machine_export, bart_machine_import))){
		route[[1]](bm, file)
		expect_identical(predict(route[[2]](file), X), predict(bm, X))
	}

	X_missing = d$X
	X_missing$x1[X_missing$x1 > 0.7] = NA
	bm = fit_quantile(X_missing, d$y, 0.5, use_missing_data = TRUE)
	truth = d$truth(0.5)
	expect_gt(mean(bm$y_hat_train[is.na(X_missing$x1)]), mean(bm$y_hat_train[!is.na(X_missing$x1)]) + 0.8)
	for (more in list(list(sample_k = TRUE), list(sparse = FALSE, change_any_node = TRUE), list(dispersed_starts = TRUE, thin = 2), list(num_cuts = 20))){
		bm = do.call(fit_quantile, c(list(d$X[1 : 150, ], d$y[1 : 150], 0.2, num_burn_in = 50, num_samples = 60), more))
		expect_true(all(is.finite(predict(bm, x_new))))
	}
})

test_that("a quantile model survives saveRDS, the model file and the export", {
	p = predict(small, x_new)
	ci = calc_credible_intervals(small, x_new)
	file = tempfile()
	saveRDS(small, file)
	copies = list(rds = readRDS(file))
	bart_machine_save(small, file)
	copies$saved = bart_machine_load(file)
	bart_machine_export(small, file)
	exported = readRDS(file)
	expect_identical(exported$format_version, 3L)
	copies$imported = bart_machine_import(file)
	for (name in names(copies)){
		m = copies[[name]]
		expect_identical(predict(m, x_new), p, info = name)
		expect_identical(calc_credible_intervals(m, x_new), ci, info = name)
		expect_identical(get_sigsqs(m), get_sigsqs(small), info = name)
		expect_identical(m$additions$quantile, 0.8, info = name)
		expect_error(calc_prediction_intervals(m, x_new), "does not support quantile models", info = name)
		expect_output(print(m), "0.8 quantile of y with k = 5", info = name)
		expect_identical(m$k, 5, info = name)
	}
	#the copies can be written again
	bart_machine_save(copies$imported, file)
	expect_identical(predict(bart_machine_load(file), x_new), p)
	#the reference implementation of the format
	ref = new.env()
	sys.source(system.file("export", "reference_predictor.R", package = "bartMachine"), envir = ref)
	expect_equal(ref$bart_export_predict(exported, x_new), p, tolerance = 1e-12)
	#damaged files
	for (bad in list(NULL, 0, 1.2, c(0.1, 0.9), "0.8", 0.5)){
		damaged = exported
		damaged$additions$description["quantile"] = list(bad)
		expect_error(bart_machine_import(damaged), "not the quantile")
	}
})

test_that("k is 5 by default for a quantile model and 2 for any other, and a k that is given is kept", {
	X = d$X[1 : 150, ]
	y = d$y[1 : 150]
	short = list(num_trees = 10, num_burn_in = 30, num_samples = 40, seed = 3, num_chains = 1, verbose = FALSE)
	#covr puts its counters, which name the file and line, into a default that is an expression, so the two differ when it measures the coverage
	if (!identical(Sys.getenv("R_COVR"), "true")){
		expect_identical(formals(bartMachine)$k, formals(build_bart_machine)$k)
	}
	for (build in list(bartMachine, build_bart_machine)){
		fit = function(...) do.call(build, c(list(X, y, ...), short))
		by_default = fit(quantile = 0.9)
		expect_identical(by_default$k, 5)
		expect_equal(by_default$engine_settings$k, 5)
		expect_identical(predict(by_default, x_new), predict(fit(quantile = 0.9, k = 5), x_new))
		two = fit(quantile = 0.9, k = 2)
		expect_identical(two$k, 2)
		expect_false(identical(predict(two, x_new), predict(by_default, x_new)))
		expect_output(s <- summary(two), "0.9 quantile of y with k = 2")
		expect_identical(s$prior_k, 2)
		plain = fit()
		expect_identical(plain$k, 2)
		expect_identical(fit(quantile = NULL)$k, 2)
		expect_identical(predict(plain, x_new), predict(fit(k = 2), x_new))
		#the files keep the k that was used
		file = tempfile()
		bart_machine_save(two, file)
		expect_identical(bart_machine_load(file)$k, 2)
		bart_machine_export(two, file)
		expect_identical(readRDS(file)$settings$k, 2)
		expect_identical(bart_machine_import(file)$k, 2)
	}
	#cross-validation follows the same rule
	folds = rep(1 : 2, 75)
	cv = function(...) do.call(k_fold_cv, c(list(X, y, folds_vec = folds, ...), short[names(short) != "verbose"]))$y_hat
	held_out = folds == 1
	for (given in list(list(), list(k = 2))){
		by_hand = do.call(bartMachine, c(list(X[!held_out, ], y[!held_out], quantile = 0.9), given, short))
		expect_equal(do.call(cv, c(list(quantile = 0.9), given))[held_out], predict(by_hand, X[held_out, ]))
	}
	expect_identical(cv(quantile = 0.9), cv(quantile = 0.9, k = 5))
	expect_identical(cv(), cv(k = 2))
	#the models of the wrappers and multiclass models, which take no quantile, keep 2
	expect_identical(bartMachine:::wrapper_settings(list(), X)$arguments$k, 2)
	expect_identical(do.call(bartMachine, c(list(X, factor(rep(1 : 3, 50))), short))$k, 2)
})

test_that("k_fold_cv gives the check loss", {
	X = d$X[1 : 150, ]
	y = d$y[1 : 150]
	folds = rep(1 : 3, 50)
	cv = k_fold_cv(X, y, folds_vec = folds, quantile = 0.8, num_trees = 10, num_burn_in = 50, num_samples = 50, seed = 5)
	held_out = folds == 2
	by_hand = fit_quantile(X[!held_out, ], y[!held_out], 0.8, num_trees = 10, num_burn_in = 50, num_samples = 50, seed = 5, num_chains = 1)
	expect_equal(cv$y_hat[held_out], predict(by_hand, X[held_out, ]))
	e = y - cv$y_hat
	expect_equal(cv$check_loss, mean(ifelse(e < 0, -0.2, 0.8) * e), tolerance = 1e-12)
	expect_null(cv$rmse)
	expect_identical(cv$folds, folds)
})

test_that("what a quantile model cannot do is refused", {
	X = d$X[1 : 60, ]
	y = d$y[1 : 60]
	refused = function(message, ..., y_given = y) expect_error(fit_quantile(X, y_given, ..., num_burn_in = 20, num_samples = 20), message)
	for (p in list(0, 1)) refused("strictly between 0 and 1", quantile = p)
	for (p in list(-0.1, 1.1, c(0.1, 0.9), NA_real_, "0.5")) refused("quantile", quantile = p)
	refused("censored", quantile = 0.5, censored = y > 2)
	refused("censored", quantile = 0.5, y_upper = y + 1)
	refused("heteroskedastic", quantile = 0.5, heteroskedastic = TRUE)
	refused("exp\\(\\) of the predictions", quantile = 0.5, response_transform = "log")
	refused("num_warm_start", quantile = 0.5, num_warm_start = 2)
	for (levels in list(1 : 2, 1 : 3)) refused("must be numeric", quantile = 0.5, y_given = factor(rep(levels, length.out = 60)))
	refused("must be numeric", quantile = 0.5, y_given = factor(rep(1 : 3, 20), ordered = TRUE))

	message = "does not support quantile models"
	expect_error(calc_prediction_intervals(small, x_new), "fit two models")
	expect_error(plot_y_vs_yhat(small, prediction_intervals = TRUE, verbose = FALSE), message)
	expect_error(check_assumption_error_normality(small, plot = FALSE), message)
	expect_error(check_assumption_homoskedasticity(small), message)
	expect_error(check_assumption_independence(small), message)
	expect_error(bartMachineArr(small, R = 2), message)
	expect_error(get_projection_weights(small), message)
	expect_error(investigate_var_importance(small, num_replicates = 2), message)
	expect_error(interaction_investigator(small, num_replicates = 2), message)
	expect_error(cov_importance_test(small, "x1", num_permutations = 2), message)
	expect_error(var_selection_by_permute(small, num_permutations = 2), message)
	expect_error(rmse_by_num_trees(small, num_trees = 5, num_replicates = 1), message)
	expect_error(pd_plot(small, "x1"), message)
	expect_error(bart_machine_aft_survival(small, x_new))
	expect_error(bartMachineCV(X, y, quantile = 0.5, k_folds = 2, verbose = FALSE), "check loss")
	expect_error(var_selection_by_permute_cv(small, num_permutations = 2), message)
	expect_error(bart_machine_causal(X, rep(0 : 1, 30), y, quantile = 0.5), "Unknown argument")
})

test_that("summary points to the check loss at test data, and gives no other held-out error", {
	expect_output(summary(small), "held-out check loss: bart_predict_for_test_data(), or k_fold_cv()", fixed = TRUE)
	expect_error(summary(small, new_data = x_new, new_y = d$y[151 : 170]), "check loss")
})
