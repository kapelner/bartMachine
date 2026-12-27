# keep_leaf_y_avg: the leaves' average responses are kept only on request (since 2.3.0), and the draws do not depend on it
set.seed(81)
n_avg = 120
X_avg = data.frame(x1 = runif(n_avg), x2 = runif(n_avg), g = factor(sample(c("a", "b", "c"), n_avg, TRUE)))
y_avg = 3 * X_avg$x1 + (X_avg$g == "b") + rnorm(n_avg, sd = 0.3)
avg_fit = function(...) bartMachine(X_avg, y_avg, num_trees = 10, num_burn_in = 40, num_samples = 60, num_chains = 2, seed = 4, verbose = FALSE, ...)
leaf_fields = function(m, g = 1){
	out = list()
	walk = function(node){
		if (node$isLeaf) out[[length(out) + 1]] <<- c(y_avg = node$y_avg, posterior_mean = node$posterior_mean, posterior_var = node$posterior_var,
			y_pred = node$y_pred)
		else { walk(node$left); walk(node$right) }
	}
	for (tree in extract_raw_node_data(m, g)) walk(tree)
	do.call(rbind, out)
}

test_that("off by default: no averages, y_avg and posterior_mean NA; on: the same draws, with the averages", {
	off = avg_fit()
	expect_null(off$fit$forest$leaf_y_avg)
	expect_null(off$keep_leaf_y_avg)
	expect_null(off$engine_settings$keep_leaf_y_avg)
	fields = leaf_fields(off)
	expect_true(all(is.na(fields[, "y_avg"])) && all(is.na(fields[, "posterior_mean"])) && all(is.finite(fields[, "posterior_var"])))
	on = avg_fit(keep_leaf_y_avg = TRUE)
	expect_true(on$keep_leaf_y_avg)
	expect_identical(on$fit$forest$bytes, off$fit$forest$bytes)
	expect_identical(on$fit$sigsqs, off$fit$sigsqs)
	expect_identical(bart_machine_get_posterior(on, X_avg)$y_hat_posterior_samples, bart_machine_get_posterior(off, X_avg)$y_hat_posterior_samples)
	arrays = bartMachine:::bart_forest_arrays_cpp(on$fit$forest)
	expect_length(on$fit$forest$leaf_y_avg, sum(arrays$split_attribute < 0L))
	fields = leaf_fields(on, 7)
	expect_true(all(is.finite(fields[, "y_avg"])) && all(is.finite(fields[, "posterior_mean"])))
	# the leaf values are draws from the normal with these moments, as in test-downstream-interface.R up to 2.2.0
	expect_lt(max(abs(fields[, "y_pred"] - fields[, "posterior_mean"]) / sqrt(fields[, "posterior_var"])), 6)
	expect_error(avg_fit(keep_leaf_y_avg = NA), "keep_leaf_y_avg")
	classes = bartMachine(X_avg, factor(y_avg > 2), num_trees = 10, num_burn_in = 40, num_samples = 60, num_chains = 2, seed = 4, verbose = FALSE,
		keep_leaf_y_avg = TRUE)
	expect_true(all(is.finite(leaf_fields(classes)[, "y_avg"])))
})

test_that("the export keeps the averages, the model file does not", {
	on = avg_fit(keep_leaf_y_avg = TRUE)
	rds = tempfile(fileext = ".rds")
	bin = tempfile(fileext = ".bart")
	on.exit(unlink(c(rds, bin)))
	exported = bart_machine_export(on, rds)
	expect_identical(exported$trees$leaf_y_avg, on$fit$forest$leaf_y_avg)
	imported = bart_machine_import(rds)
	expect_identical(imported$fit$forest$leaf_y_avg, on$fit$forest$leaf_y_avg)
	expect_identical(leaf_fields(imported, 3)[, "y_avg"], leaf_fields(on, 3)[, "y_avg"])
	expect_identical(predict(imported, X_avg), predict(on, X_avg))
	expect_null(bart_machine_export(avg_fit(), rds)$trees$leaf_y_avg)
	# the model file has the same bytes with and without the option
	bart_machine_save(on, bin)
	with_averages = readBin(bin, "raw", file.size(bin))
	bart_machine_save(avg_fit(), bin)
	expect_identical(with_averages, readBin(bin, "raw", file.size(bin)))
	expect_true(all(is.na(leaf_fields(bart_machine_load(bin))[, "y_avg"])))
	# a damaged average part is refused
	exported$trees$leaf_y_avg = exported$trees$leaf_y_avg[-1]
	expect_error(bart_machine_import(exported), "leaf_y_avg")
})

test_that("the models built on the fits, Bayesian causal forests, multiclass and augmented models take the option", {
	yh = ifelse(X_avg$x1 > 0.4, exp(y_avg / 3), 0)
	args = list(num_trees = 10, num_burn_in = 40, num_samples = 60, num_chains = 2, seed = 4)
	hurdle = do.call(bart_machine_hurdle, c(list(X = X_avg, y = yh, keep_leaf_y_avg = TRUE), args))
	expect_false(is.null(hurdle$zero_model$forest$leaf_y_avg))
	expect_false(is.null(hurdle$positive_model$forest$leaf_y_avg))
	off = do.call(bart_machine_hurdle, c(list(X = X_avg, y = yh), args))
	expect_null(off$zero_model$forest$leaf_y_avg)
	expect_identical(predict(hurdle, X_avg, keep_draws = TRUE), predict(off, X_avg, keep_draws = TRUE))
	z = rbinom(n_avg, 1, pnorm(X_avg$x1 - 0.5))
	causal = do.call(bart_machine_causal, c(list(X = X_avg, treatment = z, y = y_avg + z, keep_leaf_y_avg = TRUE), args))
	expect_false(is.null(causal$outcome_model$forest$leaf_y_avg))
	expect_identical(causal$ate_draws, do.call(bart_machine_causal, c(list(X = X_avg, treatment = z, y = y_avg + z), args))$ate_draws)
	bcf = bart_machine_bcf(X_avg[, 1:2], z, y_avg + z, num_trees = 10, num_effect_trees = 5, num_burn_in = 40, num_samples = 60, seed = 4,
		verbose = FALSE, keep_leaf_y_avg = TRUE)
	expect_false(is.null(bcf$fit$forest$leaf_y_avg))
	expect_false(is.null(bcf$propensity_model$fit$forest$leaf_y_avg))
	multi = bartMachine(X_avg, factor(cut(y_avg, 3, labels = c("l", "m", "h"))), num_trees = 10, num_burn_in = 40, num_samples = 60,
		num_chains = 2, seed = 4, verbose = FALSE, keep_leaf_y_avg = TRUE)
	expect_true(all(vapply(multi$fit$forests, function(f) length(f$leaf_y_avg) > 0, NA)))
	linear = bartMachine(X_avg, y_avg, linear_covariates = "x1", num_trees = 10, num_burn_in = 40, num_samples = 60, num_chains = 2, seed = 4,
		verbose = FALSE, keep_leaf_y_avg = TRUE)
	expect_false(is.null(linear$fit$forest$leaf_y_avg))
})
