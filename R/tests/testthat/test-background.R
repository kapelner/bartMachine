#wait = FALSE, bart_machine_progress(), bart_machine_stop(), bart_machine_wait()

set.seed(1)
n = 150
X = data.frame(matrix(runif(n * 3), ncol = 3))
y = 5 * X[, 1] + rnorm(n, sd = 0.3)
fit = function(..., y_ = y) bartMachine(X, y_, ..., num_trees = 10, num_burn_in = 20, seed = 3, verbose = FALSE)
#far more draws than any test waits for
LONG = 2e6
quiet_stop = function(build) bart_machine_stop(build, verbose = FALSE)
until_samples = function(build, num = 5){
	give_up = Sys.time() + 60
	while (bart_machine_progress(build, verbose = FALSE)$num_samples_completed < num && Sys.time() < give_up){
		Sys.sleep(0.02)
	}
}
#what must be the same in two models with the same draws
expect_same_model = function(a, b){
	for (model in c("a", "b")){
		m = get(model)
		m$fit$id = m$time_to_build = m$stopped_early = m$chains_follow_cores = NULL
		assign(model, m)
	}
	expect_identical(a, b)
}

test_that("a model built in the background is the same as one that R waits for", {
	binary = factor(ifelse(y > 2.5, "a", "b"))
	ordinal = cut(y, c(-Inf, 1.5, 3.5, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
	for (args in list(list(num_chains = 2), list(num_chains = 2, thin = 2L, run_in_sample = FALSE), list(y_ = binary), list(y_ = ordinal), list(heteroskedastic = TRUE),
			list(linear_covariates = "X2"), list(quantile = 0.8), list(nonparametric_errors = TRUE))){
		args$num_samples = 40
		build = do.call(fit, c(args, wait = FALSE))
		expect_s3_class(build, "bartMachineBuild")
		model = bart_machine_wait(build)
		expect_s3_class(model, "bartMachine")
		expect_null(model$stopped_early)
		expect_same_model(model, do.call(fit, args))
	}
})

test_that("a stopped model is that of a shorter run, and works like any other", {
	for (args in list(list(), list(thin = 3L), list(heteroskedastic = TRUE))){
		args$num_chains = 1L
		build = do.call(fit, c(args, num_samples = LONG, wait = FALSE))
		until_samples(build)
		quiet_stop(build)
		model = bart_machine_wait(build)
		expect_true(model$stopped_early)
		num_samples = model$num_iterations_after_burn_in
		expect_gte(num_samples, 5)
		expect_lt(num_samples, LONG)
		expect_same_model(model, do.call(fit, c(args, num_samples = num_samples)))
	}
	expect_length(predict(model, X, verbose = FALSE), n)
	expect_equal(ncol(bart_machine_get_posterior(model, X, verbose = FALSE)$y_hat_posterior_samples), num_samples)
	expect_output(print(model))
	expect_output(summary(model))
	file = tempfile(fileext = ".rds")
	saveRDS(model, file)
	expect_equal(predict(readRDS(file), X, verbose = FALSE), predict(model, X, verbose = FALSE))
	unlink(file)
})

test_that("chains are left out when they are far behind", {
	num_cores = bart_machine_num_cores()
	on.exit(set_bart_machine_num_cores(num_cores, verbose = FALSE))
	set_bart_machine_num_cores(1, verbose = FALSE) #so the second chain does not start
	build = fit(num_chains = 3, num_samples = LONG, wait = FALSE)
	until_samples(build)
	quiet_stop(build)
	model = bart_machine_wait(build)
	expect_equal(model$num_chains, 1)
	expect_equal(ncol(model$fit$sigsqs), 1)
})

test_that("the progress is told", {
	build = fit(num_chains = 1, num_samples = LONG, wait = FALSE)
	until_samples(build)
	expect_output(progress <- bart_machine_progress(build, verbose = TRUE), "draws after the burn-in.* seconds")
	expect_false(progress$done)
	expect_false(progress$stopped)
	expect_gt(progress$progress, 0)
	expect_lt(progress$progress, 1)
	expect_gt(progress$time_remaining_estimate, 0)
	expect_output(print(build), "background")
	expect_silent(bart_machine_progress(build, verbose = FALSE))
	expect_output(bart_machine_stop(build, verbose = TRUE), "Stopping")
	model = bart_machine_wait(build)
	progress = bart_machine_progress(build, verbose = FALSE)
	expect_true(progress$done)
	expect_true(progress$stopped)
	expect_identical(bart_machine_wait(build), model) #again
	expect_output(bart_machine_stop(build, verbose = TRUE), "Nothing to stop")

	build = fit(num_chains = 2, num_samples = 41, wait = FALSE)
	bart_machine_wait(build)
	progress = bart_machine_progress(build, verbose = FALSE)
	expect_equal(progress$progress, 1)
	expect_equal(progress$num_samples_completed, 41)
	expect_false(progress$stopped)
	expect_true(is.na(progress$time_remaining_estimate))
})

#the numbers of a finished model that the progress of its build must end with
expected_convergence = function(model){
	diagnostics = bart_machine_convergence_diagnostics(model, verbose = FALSE)$diagnostics
	f = diagnostics[!is.na(diagnostics$row), ]
	sigsq = diagnostics[diagnostics$quantity == "sigsq", ]
	list(f = c(max(f$rhat), min(f$ess_bulk), min(f$ess_tail)), sigsq = unlist(sigsq[, c("rhat", "ess_bulk", "ess_tail")], use.names = FALSE))
}
wait_until_done = function(build) while (!bart_machine_progress(build, verbose = FALSE, convergence = FALSE)$done) Sys.sleep(0.02)

test_that("the convergence during a build ends with that of the model", {
	binary = factor(ifelse(y > 2.5, "a", "b"))
	ordinal = cut(y, c(-Inf, 1.5, 3.5, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
	cases = list(
		list(num_chains = 2), list(num_chains = 1), list(num_chains = 3, num_samples = 50, thin = 2L), list(num_chains = 4, num_samples = 17), list(y_ = binary, num_chains = 2),
		list(y_ = ordinal, num_chains = 2), list(y_ = ordinal, num_chains = 2, ordinal_link = "cloglog"), list(heteroskedastic = TRUE, num_chains = 2),
		list(quantile = 0.8, num_chains = 2), list(nonparametric_errors = TRUE, num_chains = 2), list(linear_covariates = "X2", num_chains = 2),
		list(y_ = exp(y / 5), response_transform = "log", num_chains = 2))
	for (args in cases){
		if (is.null(args$num_samples)) args$num_samples = 60
		build = do.call(fit, c(args, wait = FALSE))
		wait_until_done(build)
		before = bart_machine_progress(build, verbose = FALSE, draws = TRUE)
		model = bart_machine_wait(build)
		build$convergence = NULL #forget it, so that it comes from the model
		after = bart_machine_progress(build, verbose = FALSE, draws = TRUE)
		expected = expected_convergence(model)
		found = before$convergence$diagnostics
		expect_true(is.na(before$convergence$reason))
		#the linear covariates are standardized while the model is built, which changes the last bits
		tolerance = if (is.null(args$linear_covariates)) 1e-12 else 1e-3
		expect_equal(unlist(found[1, -1], use.names = FALSE), expected$f, tolerance = tolerance)
		has_sigsq = model$pred_type == "regression" && is.null(args$heteroskedastic)
		expect_equal(found$quantity, c("f(x)", if (has_sigsq) "sigma^2"))
		if (has_sigsq) expect_equal(unlist(found[2, -1], use.names = FALSE), expected$sigsq, tolerance = 1e-12)
		if (model$pred_type == "ordinal"){
			expect_null(before$sampling_error)
		} else {
			expect_equal(before$sampling_error, summary(model, verbose = FALSE)$sampling_error, tolerance = 1e-10)
			expect_equal(is.na(before$sampling_error), before$convergence$num_chains == 1)
			expect_equal(found$rhat[1], summary(model, verbose = FALSE)$rhat, tolerance = tolerance)
		}
		expect_equal(after, before, tolerance = tolerance)
		expect_equal(names(before$draws), c("chain", "iteration", if (has_sigsq) "sigsq", "num_leaves"))
		expect_equal(before$draws$num_leaves, as.vector(model$fit$num_leaves))
		if (has_sigsq) expect_equal(before$draws$sigsq, as.vector(model$fit$sigsqs))
	}
})

test_that("the convergence is not told while a chain has too few draws", {
	build = bartMachine(X, y, num_trees = 10, num_burn_in = LONG, num_samples = 10, num_chains = 2, verbose = FALSE, wait = FALSE)
	expect_output(progress <- bart_machine_progress(build, verbose = TRUE), "not known \\(too few draws")
	expect_true(all(is.na(progress$convergence$diagnostics$rhat)))
	quiet_stop(build)
	num_cores = bart_machine_num_cores()
	on.exit(set_bart_machine_num_cores(num_cores, verbose = FALSE))
	set_bart_machine_num_cores(1, verbose = FALSE)
	build = fit(num_chains = 2, num_samples = LONG, wait = FALSE)
	until_samples(build, 50)
	convergence = bart_machine_progress(build, verbose = FALSE)$convergence
	expect_match(convergence$reason, "chain 2")
	expect_true(is.na(bart_machine_progress(build, verbose = FALSE)$sampling_error))
	expect_true(all(is.na(convergence$diagnostics[, -1])))
	quiet_stop(build)
	model = bart_machine_wait(build) #the second chain is left out
	expect_equal(bart_machine_progress(build, verbose = FALSE)$convergence$num_chains, 1)
	expect_output(bart_machine_progress(build, verbose = TRUE), "halves of 1 chain.*Sampling error of the mean prediction: NA \\(one chain cannot show it")
})

test_that("a build can be watched, which changes nothing in it", {
	build = fit(num_chains = 2, num_samples = 20000, wait = FALSE)
	pdf(NULL)
	on.exit(dev.off())
	until_samples(build, 100)
	expect_output(progress <- bart_machine_progress(build, verbose = TRUE), "Sampling error of the mean prediction")
	watched = bart_machine_watch(build, time_delay_in_seconds = 0.1, verbose = FALSE)
	expect_true(watched$done)
	expect_equal(nrow(watched$draws), 2 * (20 + 10000 + 1))
	expect_same_model(bart_machine_wait(build), fit(num_chains = 2, num_samples = 20000))
	expect_output(bart_machine_watch(build, time_delay_in_seconds = NULL, verbose = TRUE), "Split R-hat .* 2 chains of 10000 draws")
	build = fit(y_ = factor(ifelse(y > 2.5, "a", "b")), num_chains = 1, num_samples = LONG, wait = FALSE)
	expect_false(bart_machine_watch(build, time_delay_in_seconds = NULL, verbose = FALSE)$done)
	expect_error(bart_machine_watch(build, time_delay_in_seconds = 0), "time_delay")
	quiet_stop(build)
	draws = data.frame(chain = 1L, iteration = 0 : 4999, sigsq = 1 + sin(0 : 4999), num_leaves = 20L)
	plot = bartMachine:::plot_background_draws(draws, 100, NULL)
	expect_lte(nrow(plot$data), 1000)
	draws$sigsq = NULL
	expect_match(bartMachine:::plot_background_draws(draws, 100, NULL)$labels$title, "Leaves")
})

test_that("a model stopped in its burn-in is an error, not a model", {
	build = bartMachine(X, y, num_trees = 10, num_burn_in = LONG, num_samples = 10, num_chains = 1, verbose = FALSE, wait = FALSE)
	quiet_stop(build)
	expect_error(bart_machine_wait(build), "burn-in")
})

test_that("a build that nothing refers to ends", {
	build = fit(num_chains = 1, num_samples = LONG, wait = FALSE)
	id = build$id
	rm(build)
	gc()
	expect_error(bartMachine:::bart_background_status_cpp(id), "another R session")
})

test_that("a build cannot be used in a fork or in another session", {
	build = fit(num_chains = 1, num_samples = LONG, wait = FALSE)
	file = tempfile(fileext = ".rds")
	saveRDS(build, file)
	reloaded = readRDS(file)
	reloaded$id = "of another session"
	expect_error(bart_machine_progress(reloaded), "another R session")
	unlink(file)
	if (.Platform$OS.type != "windows"){
		in_child = parallel::mclapply(1 : 2, function(i){
			message = tryCatch(bart_machine_progress(build, verbose = FALSE), error = conditionMessage)
			bartMachine:::bart_background_forget_cpp(build$id) #must not wait for a thread that is not there
			message
		}, mc.cores = 2)
		expect_match(unlist(in_child), "another process")
	}
	quiet_stop(build)
})

test_that("what cannot be built in the background is refused", {
	expect_error(k_fold_cv(X, y, k_folds = 2, wait = FALSE), "returns errors, not a model")
	expect_error(k_fold_cv(X, y, k_folds = 2, quantile = 0.5, wait = FALSE), "returns errors, not a model")
	expect_error(fit(wait = NA))
	expect_error(bart_machine_wait(fit(num_samples = 10)), "complete already")
	expect_error(bart_machine_progress(1), "build must be")
})

test_that("times are told in seconds or minutes", {
	expect_equal(bartMachine:::duration_text(0.05), "3 seconds")
	expect_equal(bartMachine:::duration_text(12.34), "12.3 minutes")
})

test_that("a stopped build has the sampling error of its model", {
	build = fit(num_chains = 2, num_samples = LONG, wait = FALSE)
	until_samples(build, 100)
	quiet_stop(build)
	wait_until_done(build)
	before = bart_machine_progress(build, verbose = FALSE)
	model = bart_machine_wait(build)
	expect_equal(before$sampling_error, summary(model, verbose = FALSE)$sampling_error)
	expect_equal(is.na(before$sampling_error), model$num_chains == 1)
})
