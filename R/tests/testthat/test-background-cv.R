#wait = FALSE of bartMachineCV()

set.seed(1)
n = 120
X = data.frame(matrix(runif(n * 3), ncol = 3))
y = 5 * X[, 1] + rnorm(n, sd = 0.3)
binary = factor(ifelse(y > 2.5, "a", "b"))
levels_of = c("a", "b", "c")
unordered = cut(y + rnorm(n), c(-Inf, 1.5, 3.5, Inf), labels = levels_of)
ordered_y = factor(unordered, ordered = TRUE)
LONG = 2e5

#a grid of two or more settings and short chains, unless told otherwise
cv = function(y_, ...) do.call(bartMachineCV, c(list(X, y_), modifyList(list(num_trees_cvs = c(4, 8), k_folds = 3, num_burn_in = 20, num_samples = 30, seed = 3), list(...))))
expect_same_cv = function(a, b){
	for (model in c("a", "b")){
		m = get(model)
		m$fit$id = m$time_to_build = m$stopped_early = m$chains_follow_cores = NULL
		assign(model, m)
	}
	expect_identical(a, b)
}
quiet_progress = function(build) bart_machine_progress(build, verbose = FALSE)
until = function(build, reached){
	give_up = Sys.time() + 60
	while (!reached(quiet_progress(build)) && Sys.time() < give_up){
		Sys.sleep(0.01)
	}
}

test_that("a cross-validation in the background gives what one that R waits for gives", {
	for (args in list(
			list(y), list(y, share_models = FALSE, num_cuts_cvs = list(NULL, 5), sparse_cvs = c(TRUE, FALSE)), list(y, sample_k_cvs = c(FALSE, TRUE), num_chains = 2),
			list(y, search = "random", search_budget = 3, alpha_cvs = c(0.5, 0.95)), list(y, search = "halving", search_budget = 3),
			list(y, search = "bayesopt", search_budget = 4), list(y, cv_chain_share = 0.5),
			list(binary), list(binary, loss_function = "Log", k_cvs = c(1, 2)), list(binary, loss_function = "misclassification", k_cvs = c(1, 2)),
			list(binary, search = "random", search_budget = 3, k_cvs = c(1, 3)),
			list(ordered_y), list(ordered_y, loss_function = "Log", k_cvs = c(1, 2)), list(ordered_y, search = "random", search_budget = 3),
			list(unordered), list(unordered, multiclass_method = "sequential", loss_function = "Log"), list(unordered, multiclass_method = "probit"),
			list(unordered, multiclass_method = "logit", loss_function = "misclassification"))){
		build = do.call(cv, c(args, wait = FALSE))
		expect_s3_class(build, "bartMachineBuild")
		model = bart_machine_wait(build)
		expect_s3_class(model, "bartMachine")
		expect_null(model$stopped_early)
		expect_same_cv(model, do.call(cv, args))
		progress = quiet_progress(build)
		expect_equal(progress$progress, 1)
		expect_equal(progress$cross_validated, 1)
		expect_equal(progress$num_samples_completed, 30)
	}
})

test_that("the folds that R draws are the same, and are drawn only once", {
	folds = function(...){
		set.seed(5)
		model = bartMachineCV(X, y, num_trees_cvs = 4, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 3, num_burn_in = 5, num_samples = 5, ...)
		list(folds = if (inherits(model, "bartMachineBuild")) bart_machine_wait(model)$folds else model$folds, next_draw = runif(1))
	}
	expect_identical(folds(wait = FALSE), folds())
})

test_that("the draws of a model can depend on the setting that is chosen", {
	#the default number of draws is 1500 if k is drawn, else 1000
	args = list(X, binary, num_trees_cvs = 4, k_cvs = 2, sample_k_cvs = c(TRUE, FALSE), k_folds = 2, num_burn_in = 5, seed = 1)
	build = do.call(bartMachineCV, c(args, wait = FALSE))
	model = bart_machine_wait(build)
	expect_null(model$stopped_early)
	expect_same_cv(model, do.call(bartMachineCV, args))
	expect_equal(quiet_progress(build)$num_samples_completed, model$num_iterations_after_burn_in)
	expect_equal(quiet_progress(build)$progress, 1)
})

test_that("a stop during the cross-validation is an error, one after it keeps its choice", {
	build = cv(y, num_samples = LONG, wait = FALSE)
	expect_lt(quiet_progress(build)$cross_validated, 1)
	bart_machine_stop(build, verbose = FALSE)
	expect_error(bart_machine_wait(build), "during the cross-validation")

	#few and short chains in the folds, so that the last model is the long one
	args = list(X, y, num_trees_cvs = c(4, 8), k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2, num_burn_in = 20, seed = 3, num_chains = 1L)
	build = do.call(bartMachineCV, c(args, num_samples = LONG, cv_chain_share = 0.001, wait = FALSE))
	until(build, function(p) p$num_samples_completed >= 5)
	bart_machine_stop(build, verbose = FALSE)
	model = bart_machine_wait(build)
	expect_true(model$stopped_early)
	expect_lt(model$num_iterations_after_burn_in, LONG)
	expect_equal(nrow(model$cv_stats), 2)
	expect_equal(model$num_trees, model$cv_stats[[1, "num_trees"]])
	#the model with the chosen setting and as many draws
	shorter = bartMachine(X, y, num_trees = model$num_trees, k = model$k, nu = 3, q = 0.9, alpha = 0.95, num_burn_in = 20, seed = 3, num_chains = 1L,
		num_samples = model$num_iterations_after_burn_in, verbose = FALSE)
	model[c("cv_stats", "cv_loss_function", "folds")] = NULL
	expect_same_cv(model, shorter)
})

test_that("mistakes in a cross-validation are found at once, and leave nothing behind", {
	expect_error(cv(y, k_cvs = -1, wait = FALSE))
	expect_error(cv(unordered, search = "random", wait = FALSE), "grid only")
	expect_error(cv(y, wait = NA))
	expect_s3_class(cv(y), "bartMachine") #no trace of the plans
	expect_error(k_fold_cv(X, y, k_folds = 2, wait = FALSE), "returns errors, not a model")
})
