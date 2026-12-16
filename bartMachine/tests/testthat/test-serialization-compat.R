# Models saved with serialize = TRUE must keep loading in later releases. The Java classes have fixed serialVersionUIDs
# (the values Java computed for them in 1.4.4, see Classifier.java), so this loads a small model saved by bartMachine 1.4.4.
# The fixture was made by fixtures/make_bartMachine_1.4.4_serialized.R. If this test fails with "could not be restored",
# a serialized class's UID was changed or a serialized field changed type: see the rules in Classifier.java.
# Models saved by releases before 1.4.4 (other UIDs) are converted by the lenient loader (LenientDeserializer,
# check_serialization()); their fixtures were made by fixtures/make_bartMachine_legacy_serialized.R with 1.3.6, 1.4.1
# and 1.4.3. If those tests fail with "converting it to this version failed", a field was added to a serialized class:
# see LenientDeserializer.FIELDS_SAFE_TO_DEFAULT.

load_144_fixture = function(){
	readRDS(test_path("fixtures", "bartMachine_1.4.4_serialized.rds"))
}

test_that("a regression model saved by bartMachine 1.4.4 loads and predicts", {
	skip_on_cran()
	fixture = load_144_fixture()
	bm = fixture$bm_reg
	expect_false(rJava::is.jnull(bm$java_bart_machine))
	expect_equal(predict(bm, fixture$X_new), fixture$pred_reg, tolerance = 1e-10)
	#the fixture holds the sigma^2 draws as 1.4.4's get_sigsqs returned them: the last num_iterations_after_burn_in entries of
	#the whole record (since 1.4.5 get_sigsqs returns the draws that go with the kept trees instead)
	expect_equal(tail(get_sigsqs(bm, after_burn_in = FALSE), length(fixture$sigsqs)), fixture$sigsqs)
	expect_equal(get_sigsqs(bm), as.vector(bartMachine:::get_sigsqs_by_chain(bm))[seq_len(bm$num_iterations_after_burn_in)])
	ci = calc_credible_intervals(bm, fixture$X_new)
	expect_equal(dim(ci), c(nrow(fixture$X_new), 2L))
	expect_true(all(ci[, 1] <= fixture$pred_reg & fixture$pred_reg <= ci[, 2]))
	#the reloaded model draws the interval noise directly from its own generator (1.4.4 drew it from a JVM-wide table)
	pi = calc_prediction_intervals(bm, fixture$X_new)
	expect_equal(dim(pi), c(nrow(fixture$X_new), 2L))
	expect_true(all(is.finite(pi)) && all(pi[, 1] < pi[, 2]))
	expect_equal(dim(bart_machine_get_posterior(bm, fixture$X_new)$y_hat_posterior_samples), c(nrow(fixture$X_new), 10L))
	expect_equal(ncol(get_var_counts_over_chain(bm)), 2L)
})

test_that("a classification model saved by bartMachine 1.4.4 loads and predicts", {
	skip_on_cran()
	fixture = load_144_fixture()
	bm = fixture$bm_cls
	expect_equal(predict(bm, fixture$X_new, type = "prob", verbose = FALSE), fixture$prob_cls, tolerance = 1e-10)
	expect_true(all(predict(bm, fixture$X_new, type = "class", verbose = FALSE) %in% c("no", "yes")))
	expect_equal(dim(calc_credible_intervals(bm, fixture$X_new)), c(nrow(fixture$X_new), 2L))
})

test_that("a model that was not serialized still reports that it was not serialized", {
	skip_on_cran()
	set.seed(BART_TESTS$seed)
	X = data.frame(x1 = runif(BART_TESTS$small_data_n))
	bm = bartMachine(X, X$x1, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 5, verbose = FALSE)
	tmp = tempfile(fileext = ".rds")
	on.exit(unlink(tmp))
	saveRDS(bm, tmp)
	expect_error(predict(readRDS(tmp), X), "was not serialized")
})

load_legacy_fixture = function(name){
	readRDS(test_path("fixtures", paste0("bartMachine_", name, "_serialized.rds")))
}

#forget the models converted so far, so the next use converts again (and says so)
clear_legacy_cache = function(){
	cache = bartMachine:::.bartMachine_legacy_models
	rm(list = ls(cache, all.names = TRUE), envir = cache)
}

legacy_cache_keys = function() ls(bartMachine:::.bartMachine_legacy_models, all.names = TRUE)

fingerprint_of = function(bm){
	rJava::.jcall("bartMachine/LenientDeserializer", "Ljava/lang/String;", "fingerprint",
		rJava::.jarray(rJava::.jcache(bm$java_bart_machine, update = FALSE)))
}

for (version in c("1.3.6", "1.4.3")){
	test_that(paste("models saved by bartMachine", version, "are converted and predict as they did"), {
		skip_on_cran()
		clear_legacy_cache()
		fixture = load_legacy_fixture(version)
		expect_identical(fixture$version, version)
		bm = fixture$bm_reg
		expect_true(rJava::is.jnull(bm$java_bart_machine)) #rJava cannot restore it: other serialVersionUIDs
		expect_message(pred <- predict(bm, fixture$X_new), "saved by a bartMachine version before 1.4.4.*bart_machine_upgrade")
		expect_equal(pred, fixture$pred_reg, tolerance = 1e-10)
		#converted once per session; the fixture holds the last num_iterations_after_burn_in entries of the whole record (see above)
		expect_no_message(expect_equal(tail(get_sigsqs(bm, after_burn_in = FALSE), length(fixture$sigsqs)), fixture$sigsqs))
		expect_length(get_sigsqs(bm), bm$num_iterations_after_burn_in)
		ci = calc_credible_intervals(bm, fixture$X_new)
		expect_true(all(ci[, 1] <= pred & pred <= ci[, 2]))
		expect_true(all(is.finite(calc_prediction_intervals(bm, fixture$X_new))))
		expect_equal(ncol(get_var_counts_over_chain(bm)), 2L)

		bm = fixture$bm_cls
		expect_message(prob <- predict(bm, fixture$X_new, type = "prob", verbose = FALSE), "converted for this session")
		#1.3.x computed the normal cdf with an incomplete-gamma error function, so its probabilities differ in the 8th decimal
		expect_equal(prob, fixture$prob_cls, tolerance = if (version == "1.3.6") 1e-6 else 1e-10)
		expect_true(all(predict(bm, fixture$X_new, type = "class", verbose = FALSE) %in% c("no", "yes")))
	})
}

test_that("a classification model saved by bartMachine 1.4.1 is refused, and the error leads with the reason", {
	skip_on_cran()
	fixture = load_legacy_fixture("1.4.1_classification")
	expect_identical(fixture$version, "1.4.1")
	err = tryCatch(predict(fixture$bm_cls, fixture$X_new, verbose = FALSE), error = function(e) conditionMessage(e))
	expect_match(err, "^This classification model was built by bartMachine 1.4 or 1.4.1, whose classification models were fit incorrectly")
	expect_match(err, "Please rebuild it")
	expect_error(bart_machine_upgrade(fixture$bm_cls), "^This classification model was built by bartMachine 1.4 or 1.4.1")
})

test_that("bart_machine_upgrade() saves a converted model in the current format, which then loads directly", {
	skip_on_cran()
	clear_legacy_cache()
	fixture = load_legacy_fixture("1.3.6")
	old = fixture$bm_reg
	expect_message(bm <- bart_machine_upgrade(old), "converted for this session")
	expect_true(bm$serialize)
	expect_true(rJava::is.jnull(old$java_bart_machine)) #the model passed in is left as it was
	rJava::.jcheck(silent = TRUE) #is.jnull() on a reference rJava fails to restore leaves Java's exception pending
	expect_equal(predict(bm, fixture$X_new), fixture$pred_reg, tolerance = 1e-10)

	rds_path = tempfile(fileext = ".rds")
	out_path = tempfile(fileext = ".rds")
	script_path = tempfile(fileext = ".R")
	on.exit(unlink(c(rds_path, out_path, script_path)), add = TRUE)
	saveRDS(bm, rds_path)
	#in this session: restored by rJava from the new bytes, without the lenient loader
	clear_legacy_cache()
	reloaded = readRDS(rds_path)
	expect_false(rJava::is.jnull(reloaded$java_bart_machine))
	expect_no_message(expect_equal(predict(reloaded, fixture$X_new), fixture$pred_reg, tolerance = 1e-10))
	expect_length(legacy_cache_keys(), 0L)

	#and in a fresh session
	writeLines(c(
		"options(java.parameters = c('-Xmx1g', '--add-modules=jdk.incubator.vector'))",
		sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
		"suppressMessages(library(bartMachine))",
		sprintf("bm <- readRDS(%s)", deparse(rds_path)),
		"messages <- character()",
		"restored_by_rJava <- !rJava::is.jnull(bm$java_bart_machine)",
		sprintf("pred <- withCallingHandlers(predict(bm, readRDS(%s)$X_new), message = function(m){messages <<- c(messages, conditionMessage(m)); invokeRestart('muffleMessage')})",
			deparse(test_path("fixtures", "bartMachine_1.3.6_serialized.rds"))),
		"converted <- length(ls(bartMachine:::.bartMachine_legacy_models, all.names = TRUE))",
		sprintf("saveRDS(list(pred = pred, messages = messages, restored_by_rJava = restored_by_rJava, converted = converted), %s)", deparse(out_path))
	), script_path)
	rscript = file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
	status = system2(rscript, c("--vanilla", shQuote(script_path)), stdout = FALSE, stderr = FALSE)
	expect_equal(status, 0L)
	res = readRDS(out_path)
	expect_true(res$restored_by_rJava)
	expect_length(res$messages, 0L)
	expect_identical(res$converted, 0L)
	expect_equal(res$pred, fixture$pred_reg, tolerance = 1e-10)
})

test_that("bart_machine_upgrade() makes a model built with serialize = FALSE saveable, and refuses one already unsaved", {
	skip_on_cran()
	set.seed(BART_TESTS$seed)
	X = data.frame(x1 = runif(BART_TESTS$small_data_n))
	bm = bartMachine(X, X$x1, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 5, seed = 1, verbose = FALSE)
	tmp = tempfile(fileext = ".rds")
	on.exit(unlink(tmp))
	saveRDS(bm, tmp)
	expect_error(bart_machine_upgrade(readRDS(tmp)), "was not serialized")
	upgraded = bart_machine_upgrade(bm)
	expect_true(upgraded$serialize)
	saveRDS(upgraded, tmp)
	expect_equal(predict(readRDS(tmp), X), predict(bm, X))
	expect_error(bart_machine_upgrade(list()), "bartMachine")
})

test_that("the session cache of converted models keeps only the most recently used ones", {
	skip_on_cran()
	state = bartMachine:::.bartMachine_legacy_cache_state
	limits = list(max_models = state$max_models, max_bytes = state$max_bytes)
	on.exit({state$max_models = limits$max_models; state$max_bytes = limits$max_bytes; clear_legacy_cache()}, add = TRUE)
	f136 = load_legacy_fixture("1.3.6")
	f143 = load_legacy_fixture("1.4.3")
	m_a = f136$bm_reg; m_b = f136$bm_cls; m_c = f143$bm_reg
	key = vapply(list(a = m_a, b = m_b, c = m_c), fingerprint_of, character(1))

	clear_legacy_cache()
	state$max_models = 2
	suppressMessages({predict(m_a, f136$X_new); predict(m_b, f136$X_new, verbose = FALSE)})
	expect_setequal(legacy_cache_keys(), key[c("a", "b")])
	expect_no_message(predict(m_a, f136$X_new)) #a cache hit makes m_a the most recently used
	suppressMessages(predict(m_c, f143$X_new))
	expect_setequal(legacy_cache_keys(), key[c("a", "c")]) #m_b, the least recently used, was evicted
	expect_message(expect_equal(predict(m_b, f136$X_new, verbose = FALSE), f136$prob_cls, tolerance = 1e-6), "converted") #converted again
	expect_setequal(legacy_cache_keys(), key[c("c", "b")])

	#the size limit: the most recent model is always kept
	clear_legacy_cache()
	state$max_models = 10
	state$max_bytes = 1
	suppressMessages({predict(m_a, f136$X_new); predict(m_c, f143$X_new)})
	expect_identical(legacy_cache_keys(), unname(key["c"]))
	expect_message(expect_equal(predict(m_a, f136$X_new), f136$pred_reg, tolerance = 1e-10), "converted") #evicted, so converted again
})
