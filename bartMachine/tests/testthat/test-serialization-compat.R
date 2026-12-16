# Models saved with serialize = TRUE must keep loading in later releases. The Java classes have fixed serialVersionUIDs
# (the values Java computed for them in 1.4.4, see Classifier.java), so this loads a small model saved by bartMachine 1.4.4.
# The fixture was made by fixtures/make_bartMachine_1.4.4_serialized.R. If this test fails with "could not be restored",
# a serialized class's UID was changed or a serialized field changed type: see the rules in Classifier.java.

load_144_fixture = function(){
	readRDS(test_path("fixtures", "bartMachine_1.4.4_serialized.rds"))
}

test_that("a regression model saved by bartMachine 1.4.4 loads and predicts", {
	skip_on_cran()
	fixture = load_144_fixture()
	bm = fixture$bm_reg
	expect_false(rJava::is.jnull(bm$java_bart_machine))
	expect_equal(predict(bm, fixture$X_new), fixture$pred_reg, tolerance = 1e-10)
	expect_equal(get_sigsqs(bm), fixture$sigsqs)
	ci = calc_credible_intervals(bm, fixture$X_new)
	expect_equal(dim(ci), c(nrow(fixture$X_new), 2L))
	expect_true(all(ci[, 1] <= fixture$pred_reg & fixture$pred_reg <= ci[, 2]))
	#the libraries of random draws were static in 1.4.4 so they are not in the saved model: the draws are made directly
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
