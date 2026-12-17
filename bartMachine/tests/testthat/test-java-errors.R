#A failure inside one of the Java engine's worker threads (e.g. a Gibbs chain) must reach R as a clear error
#naming the chain and the original Java exception, not as a misleading NullPointerException or
#'invalid class "jobjRef" object ... got class "NULL"' error from a later call.
#
#The failures are forced with the test/debug-only Java system property bartMachine.debug.failChain
#("k" makes Gibbs chain k throw an IllegalStateException at its start, "k:oom" an OutOfMemoryError).

with_failing_chain = function(spec, code){
	rJava::.jcall("java/lang/System", "S", "setProperty", "bartMachine.debug.failChain", spec)
	on.exit(rJava::.jcall("java/lang/System", "S", "clearProperty", "bartMachine.debug.failChain"), add = TRUE)
	force(code)
}

with_num_cores = function(num_cores, code){
	old_num_cores = bart_machine_num_cores()
	suppressMessages(capture.output(set_bart_machine_num_cores(num_cores)))
	on.exit(suppressMessages(capture.output(set_bart_machine_num_cores(old_num_cores))), add = TRUE)
	force(code)
}

java_error_data = function(n = 60){
	set.seed(BART_TESTS$seed)
	X = data.frame(x1 = rnorm(n), x2 = rnorm(n))
	list(X = X, y = X$x1 + rnorm(n, sd = 0.2), y_class = factor(ifelse(X$x1 > 0, "a", "b")))
}

test_that("a failing Gibbs chain gives a clear error naming the chain", {
	d = java_error_data()
	with_num_cores(4, {
		err = with_failing_chain("2", tryCatch(
			bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 1000, verbose = FALSE),
			error = identity))
	})
	expect_s3_class(err, "error")
	msg = conditionMessage(err)
	expect_match(msg, "Java engine failed while building the model (in Gibbs chain 2 of 4)", fixed = TRUE)
	expect_match(msg, "java.lang.IllegalStateException: failure forced by bartMachine.debug.failChain", fixed = TRUE)
	expect_no_match(msg, "jobjRef|NullPointerException")
	expect_no_match(msg, "Java ran out of memory", fixed = TRUE)
})

test_that("a failing chain of a classification model and of a single-core model is reported", {
	d = java_error_data()
	with_num_cores(1, {
		expect_error(
			with_failing_chain("1", bartMachine(d$X, d$y_class, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 20, verbose = FALSE)),
			"building the model (in Gibbs chain 1 of 1): java.lang.IllegalStateException", fixed = TRUE)
	})
})

test_that("an OutOfMemoryError in a chain gives the memory hint", {
	d = java_error_data()
	with_num_cores(2, {
		err = with_failing_chain("2:oom", tryCatch(
			bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 20, verbose = FALSE),
			error = identity))
	})
	msg = conditionMessage(err)
	expect_match(msg, "(in Gibbs chain 2 of 2): java.lang.OutOfMemoryError", fixed = TRUE)
	expect_match(msg, "Java ran out of memory", fixed = TRUE)
	expect_match(msg, "-Xmx", fixed = TRUE)
})

test_that("a failing chain inside the Java cross-validation and permutation code names the fold and the chain", {
	d = java_error_data()
	with_num_cores(2, {
		bart_machine = bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 20, verbose = FALSE)
		#the fold models are built with one chain each, so chain 1 fails in every fold
		err = with_failing_chain("1", tryCatch(
			bartMachine:::bart_java_call(rJava::.jcall(bart_machine$java_bart_machine, "[D", "runKFoldCV",
				rJava::.jarray(as.integer(rep(1 : 3, length.out = nrow(d$X)))), 3L, rJava::.jarray(rep(0.05, 3))), "running the cross-validation"),
			error = identity))
		msg = conditionMessage(err)
		expect_match(msg, "Java engine failed while running the cross-validation (in cross-validation fold ", fixed = TRUE)
		expect_match(msg, " of 3 > Gibbs chain 1 of 1): java.lang.IllegalStateException", fixed = TRUE)
		expect_no_match(msg, "jobjRef|NullPointerException")

		err = with_failing_chain("1", tryCatch(
			cov_importance_test(bart_machine, covariates = "x1", num_permutation_samples = 3, plot = FALSE, verbose = FALSE),
			error = identity))
		expect_match(conditionMessage(err), "(in covariate importance permutation build ", fixed = TRUE)
	})
})

test_that("a model built after a failed build works and no Java exception is left pending", {
	d = java_error_data()
	with_num_cores(2, {
		expect_error(with_failing_chain("1", bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 20, verbose = FALSE)),
			"Gibbs chain 1 of 2", fixed = TRUE)
		bart_machine = bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 20, verbose = FALSE)
	})
	expect_length(predict(bart_machine, d$X[1 : 5, ]), 5)
	expect_null(rJava::.jgetEx())
})

test_that("bart_java_call passes R errors through unchanged and reports pending Java exceptions", {
	expect_error(bartMachine:::bart_java_call(stop("plain R problem"), "testing"), "plain R problem", fixed = TRUE)
	expect_identical(bartMachine:::bart_java_call(1 + 1, "testing"), 2)
	#a Java exception thrown by a void method is left pending by rJava; the wrapper must raise it
	expect_error(
		bartMachine:::bart_java_call(rJava::.jcall("java/lang/Thread", "V", "sleep", rJava::.jlong(-1)), "testing"),
		"Java engine failed while testing: java.lang.IllegalArgumentException", fixed = TRUE)
	expect_null(rJava::.jgetEx())
})

test_that("a nu too small for the sigsq prior gives a clear error instead of ending the R session", {
	#nu = 0.1 used to give a NullPointerException from a degenerate sigsq prior (lambda numerically zero), and
	#nu = 0.001 made the Java engine call System.exit(0), which ended the R session. Since the accurate chi-squared
	#quantile nu = 0.1 works (test-chisq-quantile.R); nu = 0.001, or nu = 0.01 with q = 0.99, still underflow
	d = java_error_data()
	for (nu_q in list(c(0.001, 0.9), c(0.01, 0.99))){
		err = tryCatch(
			bartMachine(d$X, d$y, nu = nu_q[1], q = nu_q[2], num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 10, verbose = FALSE),
			error = identity)
		expect_s3_class(err, "error")
		msg = conditionMessage(err)
		expect_match(msg, "java.lang.IllegalArgumentException: cannot compute the sigsq prior from nu", fixed = TRUE)
		expect_match(msg, "Use a larger nu", fixed = TRUE)
		expect_no_match(msg, "NullPointerException")
	}
	#the session is still usable
	bart_machine = bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 10, num_iterations_after_burn_in = 10, verbose = FALSE)
	expect_length(predict(bart_machine, d$X), nrow(d$X))
})

test_that("the Java engine never calls System.exit", {
	#the sources are in the source tree only: covr runs the tests from the installed package, whose java/ folder
	#holds just bart_java.jar
	java_dir = test_path("..", "..", "java")
	java_files = list.files(java_dir, pattern = "\\.java$", recursive = TRUE, full.names = TRUE)
	java_files = java_files[grepl("/bartMachine/", java_files, fixed = TRUE)]
	skip_if(length(java_files) == 0, "the Java sources are not available")
	uses_exit = vapply(java_files, function(f){any(grepl("System.exit(", readLines(f, warn = FALSE), fixed = TRUE))}, logical(1))
	expect_equal(basename(java_files[uses_exit]), character(0))
})
