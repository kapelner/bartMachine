# print() and summary() of every object that has a method for them, as fitted, as loaded from the model file
# (bart_machine_save / bart_machine_load, which keeps neither the training data nor the build time), as imported from the .rds
# export, and as saved by earlier versions: none may fail or warn (the helper sets warn = 2).

set.seed(83)
n_print = 120
X_print = data.frame(x1 = runif(n_print), x2 = runif(n_print), g = factor(sample(c("a", "b", "c"), n_print, TRUE)))
y_print = 3 * X_print$x1 + (X_print$g == "b") + rnorm(n_print, sd = 0.3)
print_args = list(num_trees = 10, num_burn_in = 30, num_samples = 40, num_chains = 2, seed = 5, verbose = FALSE)
print_fit = function(...) do.call(bartMachine, c(list(...), print_args))

#print, and summary if the class has its own method, give output and neither an error nor a warning
expect_prints = function(object, what){
	out = expect_no_error(capture.output(print(object)), message = paste("print of", what))
	expect_gt(length(out), 0)
	summary_method = Find(function(cl) !is.null(getS3method("summary", cl, optional = TRUE)), class(object))
	if (!is.null(summary_method)){
		out = expect_no_error(capture.output(s <- summary(object), print(s)), message = paste("summary of", what))
		expect_gt(length(out), 0)
	}
	invisible(out)
}

loaded_from_file = function(object, ...){
	file = tempfile(fileext = ".bart")
	on.exit(unlink(file))
	bart_machine_save(object, file)
	bart_machine_load(file, ...)
}

imported_from_export = function(object){
	file = tempfile(fileext = ".rds")
	on.exit(unlink(file))
	bart_machine_export(object, file)
	bart_machine_import(file)
}

#a model fitted, loaded and imported
expect_prints_three_ways = function(object, what, ...){
	expect_prints(object, paste(what, "(fitted)"))
	expect_prints(loaded_from_file(object, ...), paste(what, "(loaded)"))
	expect_prints(imported_from_export(object), paste(what, "(imported)"))
}

test_that("bartMachine models of every kind print, fitted, loaded and imported", {
	expect_prints_three_ways(print_fit(X = X_print, y = y_print), "regression")
	expect_prints_three_ways(print_fit(X = X_print, y = y_print, run_in_sample = FALSE), "regression without in-sample")
	X_missing = X_print
	X_missing$x2[c(2, 7, 30)] = NA
	expect_prints_three_ways(print_fit(X = X_missing, y = y_print, use_missing_data = TRUE), "regression with missing data")
	yc = factor(ifelse(y_print > median(y_print), "high", "low"), levels = c("high", "low"))
	expect_prints_three_ways(print_fit(X = X_print, y = yc), "classification", y_levels = levels(yc))
	yo = factor(cut(y_print, 3, labels = c("lo", "mid", "hi")), ordered = TRUE)
	expect_prints_three_ways(print_fit(X = X_print[, 1:2], y = yo), "ordinal")
	expect_prints_three_ways(print_fit(X = X_print[, 1:2], y = y_print, heteroskedastic = TRUE), "heteroskedastic")
	expect_prints_three_ways(print_fit(X = X_print[, 1:2], y = y_print, censored = runif(n_print) < 0.3), "censored")
	expect_prints_three_ways(print_fit(X = X_print, y = y_print, linear_covariates = "x1", random_intercepts = "g"),
		"linear part and random intercepts")
	y3 = factor(c("a", "b", "c")[1 + (X_print$x1 > 0.4) + (X_print$x2 > 0.6)], levels = c("a", "b", "c"))
	for (method in c("sequential", "probit_independent", "probit", "logit")){
		expect_prints_three_ways(print_fit(X = X_print[, 1:2], y = y3, multiclass_method = method), paste("multiclass", method))
	}
})

test_that("the convergence diagnostics print", {
	m = print_fit(X = X_print, y = y_print)
	expect_prints(bart_machine_convergence_diagnostics(m, num_rows = 5), "convergence diagnostics")
})

test_that("the models built on the fits print, fitted and loaded", {
	z = rbinom(n_print, 1, pnorm(X_print$x1 - 0.5))
	causal = do.call(bart_machine_causal, c(list(X = X_print, treatment = z, y = y_print + z), print_args[-6]))
	expect_prints(causal, "causal (fitted)")
	expect_prints(loaded_from_file(causal), "causal (loaded)")
	bcf = do.call(bart_machine_bcf, c(list(X = X_print[, 1:2], treatment = z, y = y_print + z, num_effect_trees = 5), print_args))
	expect_prints(bcf, "Bayesian causal forest (fitted)")
	expect_prints(loaded_from_file(bcf), "Bayesian causal forest (loaded)")
	expect_prints(imported_from_export(bcf), "Bayesian causal forest (imported)")
	expect_prints(do.call(bart_machine_causal, c(list(X = X_print[, 1:2], treatment = z, y = y_print + z, method = "bcf",
		num_effect_trees = 5), print_args[-6])), "causal of method bcf")

	time = rexp(n_print, 0.2 * exp(X_print$x1)) + 0.05
	event = rbinom(n_print, 1, 0.7)
	survival = do.call(bart_machine_survival, c(list(X = X_print, time = time, event = event, num_time_points = 5), print_args[-6]))
	expect_prints(survival, "survival (fitted)")
	expect_prints(loaded_from_file(survival), "survival (loaded)")
	cause = ifelse(event == 1, 1L + (X_print$x2 > 0.5), 0L)
	risks = do.call(bart_machine_competing_risks, c(list(X = X_print, time = time, event = cause, num_time_points = 5), print_args[-6]))
	expect_prints(risks, "competing risks (fitted)")
	expect_prints(loaded_from_file(risks), "competing risks (loaded)")
	end_time = sample(8:15, n_print, TRUE)
	event_times = lapply(seq_len(n_print), function(i) as.numeric(which(runif(end_time[i]) < 0.1 + 0.2 * X_print$x1[i])))
	recurrent = do.call(bart_machine_recurrent, c(list(X = X_print, event_times = event_times, end_time = end_time), print_args[-6]))
	expect_prints(recurrent, "recurrent (fitted)")
	expect_prints(loaded_from_file(recurrent), "recurrent (loaded)")

	yh = ifelse(X_print$x1 > 0.4, exp(y_print / 3), 0)
	hurdle = do.call(bart_machine_hurdle, c(list(X = X_print, y = yh), print_args[-6]))
	expect_prints(hurdle, "hurdle (fitted)")
	expect_prints(loaded_from_file(hurdle), "hurdle (loaded)")
	for (family in c("poisson", "negative_binomial")){
		count = do.call(bart_machine_count, c(list(X = X_print, y = floor(yh), family = family), print_args[-6]))
		expect_prints(count, paste("count,", family, "(fitted)"))
		expect_prints(loaded_from_file(count), paste("count,", family, "(loaded)"))
	}
})

test_that("models saved by bartMachine 2.2.0 and exported by 1.4.5 print", {
	old = readRDS(test_path("fixtures", "models_2.2.0.rds"))
	expect_prints(old$regression, "regression of 2.2.0")
	expect_prints(old$classification, "classification of 2.2.0")
	exports = readRDS(test_path("fixtures", "bartMachine_1.4.5_exports.rds"))
	for (name in names(exports)){
		expect_prints(bart_machine_import(exports[[name]]$exported), paste("export of 1.4.5:", name))
	}
})
