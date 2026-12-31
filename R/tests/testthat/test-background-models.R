#wait = FALSE of the models that have several forests or fits (test-background.R has the ordinary ones)

set.seed(1)
n = 120
X = data.frame(matrix(runif(n * 3), ncol = 3), f = factor(sample(c("u", "v", "w"), n, TRUE)))
signal = 5 * X[, 1] + rnorm(n, sd = 0.3)
classes = cut(5 * X[, 1] + rnorm(n), c(-Inf, 1.5, 3.5, Inf), labels = c("a", "b", "c"))
treatment = rbinom(n, 1, 0.3 + 0.4 * X[, 2])
time = sample(1 : 4, n, TRUE)
settings = list(num_trees = 8, num_burn_in = 20, seed = 3)
#far more draws than any test waits for, but not so many that the records of the chains take long to make
LONG = 2e5

quiet_progress = function(build) bart_machine_progress(build, verbose = FALSE)
until = function(build, reached){
	give_up = Sys.time() + 60
	while (!reached(quiet_progress(build)) && Sys.time() < give_up){
		Sys.sleep(0.01)
	}
}
stop_after_samples = function(build, num = 5){
	until(build, function(p) p$num_samples_completed >= num)
	bart_machine_stop(build, verbose = FALSE)
	bart_machine_wait(build)
}
#A stopped model. How many draws take longer than the stop needs to arrive depends on the machine: a build that was done before has all of them, rightly without a
#mark, and is repeated with four times as many. Whether a model that lacks draws is marked is for the caller to check
stopped_in_time = function(kind, num_samples, ...){
	for (attempt in 1 : 5){
		model = stop_after_samples(kind$fit(num_samples = num_samples, ..., wait = FALSE))
		if (kind$num_samples(model) < num_samples){
			return(model)
		}
		expect_null(model$stopped_early)
		num_samples = 4 * num_samples
	}
	stop("The build was done before the stop arrived, even with ", num_samples / 4, " draws.")
}
#models without what differs between two builds of the same model
comparable = function(model){
	if (is.list(model) && !is.data.frame(model)){
		model[c("id", "time_to_build", "stopped_early", "chains_follow_cores")] = NULL
		class_of_model = attributes(model)
		model = lapply(model, comparable)
		attributes(model) = class_of_model
	}
	model
}
expect_same_model = function(a, b) expect_identical(comparable(a), comparable(b))

#the kinds: a call with the settings, and where the number of draws is in the result
multiclass = function(method) list(
	fit = function(...) do.call(bartMachine, c(list(X, classes, multiclass_method = method, verbose = FALSE), modifyList(settings, list(...)))),
	num_samples = function(model) model$num_iterations_after_burn_in, num_chains = function(model) model$num_chains, print_it = summary)
wrapper = function(fit_function, ..., own = list()){
	data = list(...)
	list(fit = function(...) do.call(fit_function, c(data, own, modifyList(settings, list(...)))),
		num_samples = function(model) model$settings$num_samples, num_chains = function(model) model$settings$num_chains, print_it = print)
}
kinds = list(
	sequential = multiclass("sequential"), probit_independent = multiclass("probit_independent"), probit = multiclass("probit"), logit = multiclass("logit"),
	soft = list(fit = function(...) do.call(bartMachine, c(list(X, signal, soft_splits = TRUE, verbose = FALSE), modifyList(settings, list(...)))),
		num_samples = function(model) model$num_iterations_after_burn_in, num_chains = function(model) model$num_chains, print_it = summary),
	survival = wrapper(bart_machine_survival, X, time, rbinom(n, 1, 0.7)),
	competing_risks = wrapper(bart_machine_competing_risks, X, time, sample(0 : 2, n, TRUE)),
	recurrent = wrapper(bart_machine_recurrent, X, lapply(time, function(t) if (t > 2) c(1, 2) else numeric(0)), time),
	hurdle = wrapper(bart_machine_hurdle, X, ifelse(classes == "a", 0, abs(signal) + 0.1)),
	count = wrapper(bart_machine_count, X, rpois(n, exp(X[, 1])), own = list(family = "negative_binomial")),
	causal_without_scores = wrapper(bart_machine_causal, X, treatment, signal, own = list(propensity = FALSE)))
causal = list(
	s_learner = wrapper(bart_machine_causal, X, treatment, signal),
	bcf_method = wrapper(bart_machine_causal, X, treatment, signal, own = list(method = "bcf", num_effect_trees = 5)),
	bcf = list(fit = function(...) do.call(bart_machine_bcf, c(list(X, treatment, signal, num_effect_trees = 5, verbose = FALSE), modifyList(settings, list(...)))),
		num_samples = function(model) model$engine_settings$num_samples, num_chains = function(model) model$engine_settings$num_chains, print_it = print))

test_that("a model built in the background is the same as one that R waits for, of every kind", {
	for (kind in c(kinds, causal)){
		for (num_chains in 1 : 2){
			build = kind$fit(num_samples = 31, num_chains = num_chains, wait = FALSE)
			expect_s3_class(build, "bartMachineBuild")
			model = bart_machine_wait(build)
			expect_null(model$stopped_early)
			expect_same_model(model, kind$fit(num_samples = 31, num_chains = num_chains))
			progress = quiet_progress(build)
			expect_equal(progress$progress, 1)
			expect_equal(progress$num_samples_completed, 31)
			expect_true(progress$done)
		}
	}
})

test_that("a stopped model is that of a shorter run, of every kind", {
	for (kind in kinds){
		for (num_chains in 1 : 2){
			model = stopped_in_time(kind, LONG, num_chains = num_chains)
			expect_true(model$stopped_early)
			expect_gte(kind$num_samples(model), 2)
			expect_same_model(model, kind$fit(num_samples = kind$num_samples(model), num_chains = kind$num_chains(model)))
		}
		expect_output(kind$print_it(model))
	}
})

test_that("a causal model stopped after its propensity scores is that of a shorter run with these scores", {
	for (kind in causal){
		#the propensity model of a Bayesian causal forest is short, that of the other learner as long as its outcome model
		model = stopped_in_time(kind, if (identical(kind, causal$s_learner)) 40000 else LONG, num_chains = 1L)
		expect_true(model$stopped_early)
		expect_false(is.null(model$propensity_model))
		if (inherits(model, "bartMachineCausal")){
			expect_equal(nrow(predict(model, X[1 : 5, ])$cate), 5)
		}
		shorter = kind$fit(num_samples = kind$num_samples(model), num_chains = 1L, propensity = model$propensity)
		expect_null(shorter$propensity_model)
		model["propensity_model"] = list(NULL)
		if (!is.null(model$bcf)){
			model$bcf["propensity_model"] = list(NULL)
		}
		expect_same_model(model, shorter)
		expect_output(kind$print_it(model))
	}
})

test_that("a build stopped before there are draws is an error that says so", {
	for (kind in kinds){
		build = kind$fit(num_samples = 10, num_burn_in = LONG, wait = FALSE)
		bart_machine_stop(build, verbose = FALSE)
		expect_error(bart_machine_wait(build), "burn-in")
	}
	for (kind in causal){
		build = kind$fit(num_samples = LONG, num_burn_in = LONG, num_chains = 1L, wait = FALSE)
		bart_machine_stop(build, verbose = FALSE)
		expect_error(bart_machine_wait(build), "propensity scores")
	}
	#the propensity scores are there, but the outcome model is in its burn-in
	build = causal$bcf$fit(num_burn_in = LONG, num_samples = 10, num_chains = 1L, wait = FALSE)
	until(build, function(p) p$iterations[1, "outcome"] > 0)
	bart_machine_stop(build, verbose = FALSE)
	expect_error(bart_machine_wait(build), "burn-in")
})

test_that("the progress of several forests is told", {
	build = kinds$competing_risks$fit(num_samples = LONG, num_chains = 2, wait = FALSE)
	until(build, function(p) p$num_samples_completed > 0)
	expect_output(progress <- bart_machine_progress(build), "% of the work")
	expect_equal(dim(progress$iterations), c(2, 2))
	expect_equal(colnames(progress$iterations), c("event_1", "event_2"))
	expect_length(progress$num_iterations, 2)
	expect_gt(progress$progress, 0)
	expect_lt(progress$progress, 1)
	expect_gt(progress$time_remaining_estimate, 0)
	expect_output(print(build), "background")
	bart_machine_stop(build, verbose = FALSE)

	build = causal$s_learner$fit(num_samples = LONG, num_chains = 1L, wait = FALSE)
	until(build, function(p) p$iterations[1, 1] > 100)
	progress = quiet_progress(build)
	expect_equal(progress$num_samples_completed, 0) #none of the outcome model yet
	expect_gt(progress$progress, 0)
	expect_lt(progress$progress, 0.5)
	expect_equal(colnames(progress$iterations), c("propensity", "outcome"))

	expect_equal(colnames(quiet_progress(kinds$sequential$fit(num_samples = 10, wait = FALSE))$iterations), c("a vs later", "b vs later"))
	expect_null(dim(quiet_progress(kinds$probit$fit(num_samples = 10, wait = FALSE))$iterations))
})

test_that("a build of several forests that nothing refers to ends", {
	for (kind in list(kinds$sequential, kinds$logit, kinds$soft, kinds$hurdle, causal$s_learner, causal$bcf_method)){
		build = kind$fit(num_samples = LONG, wait = FALSE)
		id = build$id
		rm(build)
		gc()
		expect_error(bartMachine:::bart_background_status_cpp(id), "another R session")
	}
})

test_that("a failed build of the wrappers tells why", {
	build = bart_machine_hurdle(X, c(rep(0, n - 2), 1, 2), wait = FALSE) #only two positive values
	expect_error(bart_machine_wait(build), "at least 5 positive")
	expect_error(bart_machine_survival(X, time, rep(1, n), wait = NA))
})

test_that("only the builds that show their draws have a convergence, before and after they end", {
	set.seed(1)
	X = data.frame(matrix(runif(300), ncol = 3))
	y = 5 * X[, 1] + rnorm(100, sd = 0.3)
	args = list(num_trees = 10, num_burn_in = 20, num_samples = 60, num_chains = 2, seed = 3, verbose = FALSE, wait = FALSE)
	seen = do.call(bartMachine, c(list(X, y), args))
	hidden = list(do.call(bartMachine, c(list(X, factor(rep(c("a", "b", "c", "a"), 25))), args)), do.call(bartMachine, c(list(X, y, soft_splits = TRUE), args)))
	for (when in c("building", "waited for")){
		if (when == "waited for"){
			bart_machine_wait(seen)
			for (build in hidden) bart_machine_wait(build)
		}
		progress = bart_machine_progress(seen, verbose = FALSE, draws = TRUE)
		expect_type(progress$convergence, "list")
		expect_s3_class(progress$draws, "data.frame")
		expect_length(progress$num_samples_completed, 1)
		for (build in hidden){
			progress = bart_machine_progress(build, verbose = FALSE, draws = TRUE)
			expect_null(progress$convergence)
			expect_null(progress$draws)
			expect_error(bart_machine_watch(build, NULL, verbose = FALSE), "nothing to plot")
		}
	}
	expect_equal(progress$progress, 1)
})
