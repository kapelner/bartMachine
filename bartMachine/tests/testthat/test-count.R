# bart_machine_count() and multiclass_method = "logit": log-linear BART (Murray 2021; src/bart_log_linear.h). Whether they draw from the right posterior:
# calibration/log_linear/exact_check_log_linear.R
set.seed(61)
n_count = 250
X_count = data.frame(x1 = runif(n_count), x2 = runif(n_count), g = factor(sample(c("a", "b"), n_count, TRUE)))
hours = runif(n_count, 0.5, 4)
rate_count = 0.5 + 6 * (X_count$x1 > 0.5)
y_poisson = rpois(n_count, hours * rate_count)
y_nb = rnbinom(n_count, mu = hours * rate_count, size = 1.5)
count_fit = function(y = y_poisson, ..., X = X_count) bart_machine_count(X, y, num_trees = 20, num_burn_in = 150, num_samples = 200, seed = 4, num_chains = 2, ...)
new_count = data.frame(x1 = c(0.2, 0.8), x2 = 0.5, g = factor(c("a", "b")))

test_that("a Poisson model finds the rates, with the exposures", {
	fit = count_fit(exposure = hours)
	expect_s3_class(fit, "bartMachineCount")
	expect_equal(fit$base_rate, sum(y_poisson) / sum(hours), tolerance = 1e-14)
	expect_null(fit$dispersion)
	p = predict(fit, new_count, keep_draws = TRUE)
	expect_equal(p$summary$y_hat, c(0.5, 6.5), tolerance = 0.25)
	draws = fit$base_rate * exp(bartMachine:::bart_posterior_cpp(fit$model$forest, cbind(new_count$x1, new_count$x2, c(1, 0), c(0, 1))[, seq_len(fit$model$forest$p)], 1L))
	expect_equal(p$mean_draws, draws, tolerance = 1e-12)
	expect_equal(p$summary$y_hat, rowMeans(draws), tolerance = 1e-12)
	expect_equal(p$summary$prob_zero, rowMeans(exp(-draws)), tolerance = 1e-12)
	#the exposure multiplies the mean; one number stands for all rows; the training data are predicted with their own
	ten = predict(fit, new_count, exposure = 10)$summary
	expect_equal(ten$y_hat, 10 * p$summary$y_hat, tolerance = 1e-12)
	expect_identical(predict(fit)$summary, predict(fit, X_count, exposure = hours)$summary)
	expect_equal(sum(predict(fit)$summary$y_hat), sum(y_poisson), tolerance = 0.05)
	#the ends of the prediction interval are the quantiles of the mixture of the draws' Poisson distributions
	cdf = function(q, i) mean(ppois(q, 10 * draws[i, ]))
	for (i in 1 : 2){
		expect_gte(cdf(ten$pi_lower[i], i), 0.025)
		expect_lt(cdf(ten$pi_lower[i] - 1, i), 0.025)
		expect_gte(cdf(ten$pi_upper[i], i), 0.975)
		expect_lt(cdf(ten$pi_upper[i] - 1, i), 0.975)
	}
	expect_true(all(ten$ci_lower < ten$y_hat & ten$y_hat < ten$ci_upper))
	expect_output(print(fit), "Poisson")
})

test_that("a negative binomial model finds the rates and the dispersion", {
	fit = count_fit(y_nb, family = "negative_binomial", exposure = hours)
	expect_length(fit$dispersion, 200)
	expect_equal(dim(fit$dispersion_trace), c(251L, 2L))
	expect_identical(fit$dispersion, as.vector(fit$dispersion_trace[151 : 250, ])) #the kept iterations are 150, ..., 249 (from 0)
	expect_true(quantile(fit$dispersion, 0.005) < 1.5 && 1.5 < quantile(fit$dispersion, 0.995))
	p = predict(fit, new_count, exposure = 2, keep_draws = TRUE, conf_level = 0.8)
	expect_equal(p$summary$y_hat, c(1, 13), tolerance = 0.4)
	cdf = function(q, i) mean(pnbinom(q, size = fit$dispersion, mu = p$mean_draws[i, ]))
	for (i in 1 : 2){
		expect_equal(p$summary$prob_zero[i], cdf(0, i), tolerance = 1e-10)
		expect_gte(cdf(p$summary$pi_upper[i], i), 0.9)
		expect_lt(cdf(p$summary$pi_upper[i] - 1, i), 0.9)
	}
	s = summary(fit, verbose = FALSE)
	expect_equal(s$dispersion$mean, mean(fit$dispersion), tolerance = 1e-12)
	expect_output(print(fit), "kappa")
})

test_that("count models are seeded, whatever the number of threads", {
	a = count_fit(y_nb, family = "negative_binomial")
	cores = bart_machine_num_cores()
	set_bart_machine_num_cores(2, verbose = FALSE)
	on.exit(set_bart_machine_num_cores(cores, verbose = FALSE))
	b = count_fit(y_nb, family = "negative_binomial")
	expect_identical(a$model$forest, b$model$forest)
	expect_identical(a$dispersion, b$dispersion)
	expect_identical(predict(a, new_count), predict(b, new_count))
})

test_that("count models are saved and loaded, with saveRDS and in the model file", {
	for (family in c("poisson", "negative_binomial")){
		fit = count_fit(y_nb, family = family)
		file = tempfile()
		bart_machine_save(fit, file)
		loaded = bart_machine_load(file)
		expect_s3_class(loaded, "bartMachineCount")
		expect_identical(loaded$family, family)
		expect_identical(predict(loaded, new_count, exposure = 3), predict(fit, new_count, exposure = 3))
		expect_error(predict(loaded), "new_data")
		again = tempfile()
		bart_machine_save(loaded, again)
		expect_identical(readBin(again, "raw", 1e7), readBin(file, "raw", 1e7))
		saveRDS(fit, file)
		expect_identical(predict(readRDS(file), new_count), predict(fit, new_count))
	}
})

test_that("count models take missing values, interaction constraints and an own prior", {
	X = X_count
	X$x2[1 : 9] = NA
	expect_error(count_fit(X = X), "missing")
	fit = count_fit(X = X, use_missing_data = TRUE, prior_sd = 0.7, interaction_constraints = list("x1", c("x2", "g")))
	expect_identical(fit$prior_sd, 0.7)
	expect_true(all(is.finite(predict(fit)$summary$y_hat)))
	#the default prior follows k
	expect_equal(count_fit(k = 4)$prior_sd, count_fit(k = 2)$prior_sd / 2)
})

test_that("wrong input to a count model is an error", {
	expect_error(count_fit(y_poisson + 0.5), "whole numbers")
	expect_error(count_fit(-y_poisson), "y")
	expect_error(count_fit(0 * y_poisson), "All counts are 0")
	expect_error(count_fit(exposure = -hours), "positive")
	expect_error(count_fit(exposure = hours[-1]), "exposure")
	expect_error(count_fit(family = "binomial"), "family")
	expect_error(count_fit(sample_k = TRUE), "does not support sample_k")
	expect_error(count_fit(num_warm_start = 5L), "does not support num_warm_start")
	expect_error(count_fit(dispersed_starts = TRUE), "does not support dispersed_starts")
	expect_error(count_fit(q = 0.9), "error variance")
	expect_error(predict(count_fit(), new_count, exposure = 0), "positive")
	expect_error(predict(count_fit(), new_count["x1"]), "lacks")
})

test_that("the functions for models of bartMachine() refuse count models", {
	fit = count_fit()
	calls = list(
		quote(bart_machine_get_posterior(fit, new_count)), quote(calc_credible_intervals(fit, new_count)), quote(calc_prediction_intervals(fit, new_count)),
		quote(bart_predict_for_test_data(fit, X_count, y_poisson)), quote(investigate_var_importance(fit)), quote(interaction_investigator(fit)),
		quote(cov_importance_test(fit)), quote(pd_plot(fit, "x1")), quote(plot_y_vs_yhat(fit)), quote(plot_convergence_diagnostics(fit)),
		quote(bart_machine_convergence_diagnostics(fit)), quote(check_assumption_error_normality(fit)), quote(check_assumption_homoskedasticity(fit)), quote(check_assumption_independence(fit)),
		quote(bart_machine_upgrade(fit)), quote(bartMachineArr(fit)), quote(get_cutpoints(fit)), quote(bcf_effects(fit)), quote(bart_machine_aft_survival(fit, new_count)), quote(var_selection_by_permute(fit)),
		quote(var_selection_by_permute_cv(fit)), quote(get_sigsqs(fit)), quote(get_var_counts_over_chain(fit)), quote(get_var_props_over_chain(fit)),
		quote(get_projection_weights(fit)), quote(extract_raw_node_data(fit)), quote(node_prediction_training_data_indices(fit)),
		quote(rmse_by_num_trees(fit)), quote(bart_machine_export(fit, tempfile())), quote(bart_machine_get_sd_posterior(fit, new_count)),
		quote(get_linear_part(fit)))
	for (call in calls){
		expect_error(suppressWarnings(capture.output(eval(call))), info = deparse(call))
	}
})

test_that("multiclass_method = \"logit\" recovers known class probabilities", {
	set.seed(62)
	n = 600
	X = data.frame(x1 = runif(n), x2 = runif(n))
	truth = function(X) { w = exp(cbind(3 * (X$x1 > 0.5), 2 * X$x2, 0)); w / rowSums(w) }
	y = factor(c("a", "b", "c")[apply(truth(X), 1, function(p) sample.int(3, 1, prob = p))])
	model = bartMachine(X, y, multiclass_method = "logit", num_trees = 20, num_burn_in = 200, num_samples = 200, seed = 1, num_chains = 1, verbose = FALSE,
		run_in_sample = FALSE)
	test = data.frame(x1 = runif(200), x2 = runif(200))
	expect_lt(mean(abs(predict(model, test) - truth(test))), 0.06)
	#the probabilities are the softmax of the forests
	sums = lapply(model$fit$forests, function(f) bartMachine:::bart_posterior_cpp(f, as.matrix(test), 1L))
	total = Reduce(`+`, lapply(sums, exp))
	draws = bart_machine_get_posterior(model, test)$y_hat_posterior_samples
	for (k in 1 : 3) expect_equal(unname(draws[, , k]), exp(sums[[k]]) / total, tolerance = 1e-12)
	for (bad in list(list(sample_k = TRUE), list(num_warm_start = 5L), list(dispersed_starts = TRUE), list(reference_class = "a"), list(class_order = c("a", "b")))){
		expect_error(do.call(bartMachine, c(list(X, y, multiclass_method = "logit", verbose = FALSE), bad)), "does not support|only used by")
	}
})

test_that("bartMachineCV cross-validates k for multiclass_method = \"logit\" around the paper's prior standard deviations", {
	set.seed(63)
	X = data.frame(x1 = runif(90), x2 = runif(90))
	y = factor(c("a", "b", "c")[1 + (X$x1 > 0.4) + (X$x2 > 0.6)])
	cv = bartMachineCV(X, y, multiclass_method = "logit", num_trees_cvs = 5, k_folds = 2, num_burn_in = 20, num_samples = 20, num_chains = 1, seed = 1, verbose = FALSE)
	expect_identical(cv$multiclass_method, "logit")
	expect_setequal(cv$cv_stats[, "k"], c(1, 2, 3.5))
	expect_error(bartMachineCV(X, y, multiclass_method = "logit", sample_k = TRUE, num_trees_cvs = 5, k_folds = 2, seed = 1, verbose = FALSE), "sample_k")
})
