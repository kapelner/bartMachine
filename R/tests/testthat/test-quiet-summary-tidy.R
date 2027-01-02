# Quiet mode (options(bartMachine.verbose)), the list summary() returns, and tidy() / glance() of plain models (2.3.0)

set.seed(301)
n_qst = 80
X_qst = data.frame(x1 = runif(n_qst), x2 = runif(n_qst), g = factor(sample(c("a", "b"), n_qst, TRUE)))
y_qst = 3 * X_qst$x1 + rnorm(n_qst, sd = 0.3)
y_qst_class = factor(ifelse(X_qst$x1 + rnorm(n_qst, sd = 0.2) > 0.5, "high", "low"))
qst_args = list(num_trees = 10, num_burn_in = 30, num_samples = 60, num_chains = 2, seed = 11)

test_that("options(bartMachine.verbose = FALSE) silences building and predicting, and changes no result", {
	loud_out = capture.output(loud <- do.call(bartMachine, c(list(X_qst, y_qst), qst_args)))
	expect_gt(length(loud_out), 0)
	withr::local_options(bartMachine.verbose = FALSE)
	quiet_out = capture.output(quiet <- do.call(bartMachine, c(list(X_qst, y_qst), qst_args)))
	expect_identical(quiet_out, character(0))
	expect_identical(predict(quiet, X_qst), predict(loud, X_qst))
	expect_identical(capture.output(p <- predict(do.call(bartMachine, c(list(X_qst, y_qst_class), qst_args)), X_qst)), character(0))
	expect_true(all(p >= 0 & p <= 1))
	#the argument still wins over the option
	expect_gt(length(capture.output(do.call(bartMachine, c(list(X_qst, y_qst, verbose = TRUE), qst_args)))), 0)
	#output that is asked for is not silenced
	expect_gt(length(capture.output(print(quiet))), 0)
})

test_that("a quiet-mode option that is not TRUE or FALSE is an error that names it", {
	withr::local_options(bartMachine.verbose = "yes")
	expect_error(do.call(bartMachine, c(list(X_qst, y_qst), qst_args)), "verbose")
})

test_that("summary() returns the numbers it prints", {
	fit = do.call(bartMachine, c(list(X_qst, y_qst, verbose = FALSE), qst_args))
	out = capture.output(s <- summary(fit))
	expect_type(s, "list")
	expect_identical(s$pred_type, "regression")
	expect_identical(s$n, as.integer(n_qst))
	expect_identical(s$num_trees, 10)
	expect_identical(s$rmse, fit$rmse_train)
	expect_identical(s$PseudoRsq, fit$PseudoRsq)
	expect_true(any(grepl(formatC(s$rhat, format = "f", digits = 3), out, fixed = TRUE)))
	expect_true(any(grepl(round(s$sigsq_mean, 5), out, fixed = TRUE)))
	expect_true(any(grepl(round(s$normality_p_val, 5), out, fixed = TRUE)))
	expect_identical(summary(fit, verbose = FALSE), s)
	expect_identical(capture.output(print(fit)), out)   #print() prints the same, and returns the model
	expect_identical(withVisible(print(fit))$value, fit)
	cfit = do.call(bartMachine, c(list(X_qst, y_qst_class, verbose = FALSE), qst_args))
	cs = summary(cfit, verbose = FALSE)
	expect_identical(cs$confusion_matrix, cfit$confusion_matrix)
	expect_null(cs$sigsq_mean)
})

test_that("tidy() and glance() of a plain model", {
	skip_if_not_installed("generics")
	fit = do.call(bartMachine, c(list(X_qst, y_qst, verbose = FALSE), qst_args))
	td = generics::tidy(fit)
	expect_named(td, c("term", "inclusion_proportion", "count"))
	expect_setequal(td$term, fit$training_data_features_with_missing_features)
	expect_identical(td$term[1], "x1")
	expect_false(is.unsorted(rev(td$inclusion_proportion)))
	expect_equal(sum(td$inclusion_proportion), 1)
	props = get_var_props_over_chain(fit)
	expect_identical(td$inclusion_proportion, unname(props[td$term]))
	expect_equal(generics::tidy(fit, type = "trees")$count, unname(colSums(get_var_counts_over_chain(fit, type = "trees")))[match(generics::tidy(fit, type = "trees")$term, fit$training_data_features_with_missing_features)])
	gl = generics::glance(fit)
	expect_identical(nrow(gl), 1L)
	expect_named(gl, c("pred_type", "nobs", "num_predictors", "num_trees", "num_samples", "num_chains", "rhat", "sigma", "rmse", "r.squared"))
	expect_identical(gl$rmse, fit$rmse_train)
	cgl = generics::glance(do.call(bartMachine, c(list(X_qst, y_qst_class, verbose = FALSE), qst_args)))
	expect_true("misclassification_error" %in% names(cgl))
})

test_that("the summary of a heteroskedastic model gives the range of its noise, and not the constant sigma^2", {
	n = 120
	set.seed(302)
	X = data.frame(x1 = runif(n), x2 = runif(n))
	y = 50 * X$x1 + rnorm(n, sd = 2 + 10 * X$x2)
	build = function(y, ...) do.call(bartMachine, c(list(X, y, heteroskedastic = TRUE, num_variance_trees = 10, verbose = FALSE, ...), qst_args))
	noise_line = function(model) grep("noise sd", capture.output(print(model)), fixed = TRUE, value = TRUE)
	noise_of = function(s) unname(unlist(s[c("noise_sd_min", "noise_sd_median", "noise_sd_max")]))
	range_of = function(sd) c(min(sd), median(sd), max(sd))
	fit = build(y)
	sd = bart_machine_get_sd_posterior(fit, X)$sd_hat
	out = capture.output(s <- summary(fit))
	expect_identical(noise_of(s), range_of(sd))
	expect_identical(s$sigsq_mean, NA_real_)
	shown = signif(range_of(sd), 3)
	expect_identical(noise_line(fit), paste0("noise sd s(x) over 120 training rows: from ", shown[1], " to ", shown[3], ", median ", shown[2], " "))
	expect_false(any(grepl("avg sigsq", out)))
	expect_true(any(grepl("sigsq est for y beforehand", out)))

	#without the in-sample predictions: at the rows of the convergence line
	few = build(y, run_in_sample = FALSE)
	rows = bartMachine:::convergence_rows(n)
	expect_identical(noise_of(summary(few, verbose = FALSE)), range_of(sd[rows]))
	expect_match(noise_line(few), "over 50 training rows", fixed = TRUE)

	#of log(y)
	logged = build(exp(y / 50), response_transform = "log")
	expect_match(noise_line(logged), "noise sd s(x) of log(y) over 120 training rows: from", fixed = TRUE)
	expect_identical(noise_of(summary(logged, verbose = FALSE)), range_of(bart_machine_get_sd_posterior(logged, X)$sd_hat))

	#a loaded model has no training data
	file = withr::local_tempfile(fileext = ".bart")
	bart_machine_save(fit, file)
	loaded = bart_machine_load(file)
	expect_identical(noise_line(loaded), "noise sd s(x): NA (a loaded model has no training data; bart_machine_get_sd_posterior() gives it at any rows) ")
	expect_identical(noise_of(summary(loaded, verbose = FALSE)), rep(NA_real_, 3))

	skip_if_not_installed("generics")
	gl = generics::glance(fit)
	expect_identical(gl$sigma, NA_real_)
	expect_identical(noise_of(gl), noise_of(s))
})

test_that("the numbers of the noise are printed with 3 significant digits in any unit", {
	line = function(...) bartMachine:::noise_summary_line(list(num_rows = 100000, min = ..1, median = ..2, max = ..3))
	expect_identical(line(1.23456e-7, 0.123456, 1234567), "noise sd s(x) over 100000 training rows: from 1.23e-07 to 1230000, median 0.123")
})

test_that("the convergence diagnostics say that sigma^2 of a heteroskedastic model is a constant", {
	settings = c(list(X_qst, y_qst, verbose = FALSE), qst_args)
	says = function(model) any(grepl("sigsq .* NA  \\(a constant here: the noise of this model is s\\(x\\)\\)$", capture.output(bart_machine_convergence_diagnostics(model))))
	expect_true(says(do.call(bartMachine, c(settings, heteroskedastic = TRUE, num_variance_trees = 5))))
	expect_false(says(do.call(bartMachine, settings)))
})
