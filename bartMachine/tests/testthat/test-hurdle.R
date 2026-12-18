# bart_machine_hurdle(): the two-part model for responses with many zeros, fitted in the engine (bart_wrappers.h)
set.seed(51)
n_hurdle = 200
X_hurdle = data.frame(x1 = runif(n_hurdle), x2 = runif(n_hurdle))
y_hurdle = ifelse(runif(n_hurdle) < pnorm(3 * X_hurdle$x1 - 1.5), exp(1 + X_hurdle$x2 + rnorm(n_hurdle, sd = 0.3)), 0)
hurdle_fit = function(...) bart_machine_hurdle(X_hurdle, y_hurdle, num_trees = 20, num_burn_in = 100, num_samples = 200, seed = 9, ...)
engine_draws = function(model, x) bartMachine:::bart_posterior_cpp(model$forest, as.matrix(x), 1L)

test_that("the two parts: probit BART of y > 0, and regression of log y on the positive rows", {
	fit = hurdle_fit()
	expect_s3_class(fit, "bartMachineHurdle")
	expect_true(fit$zero_model$forest$classification)
	expect_false(fit$positive_model$forest$classification)
	expect_length(fit$positive_model$kept_sigsqs, 200L)
	#the positive part's predictions are on the log scale of y
	expect_lt(abs(mean(rowMeans(engine_draws(fit$positive_model, X_hurdle[y_hurdle > 0, ]))) - mean(log(y_hurdle[y_hurdle > 0]))), 0.1)
	expect_output(print(fit), "zeros")
})

test_that("the mean draws combine the paired draws of the two parts, and the predictive draws are seeded", {
	fit = hurdle_fit()
	new = X_hurdle[1:5, ]
	pred = predict(fit, new, keep_draws = TRUE)
	p = engine_draws(fit$zero_model, new)
	mu = engine_draws(fit$positive_model, new)
	sigsqs = fit$positive_model$kept_sigsqs
	expected = p * exp(mu + rep(sigsqs, each = 5) / 2)
	expect_equal(pred$mean_draws, expected, tolerance = 1e-12)
	expect_equal(pred$summary$y_hat, rowMeans(expected), tolerance = 1e-12)
	expect_equal(pred$summary$prob_zero, 1 - rowMeans(p))
	expect_equal(pred$summary$pi_upper, unname(apply(pred$predictive_draws, 1, quantile, 0.975)))
	expect_true(all(pred$predictive_draws >= 0))
	expect_true(all(pred$summary$ci_lower <= pred$summary$y_hat & pred$summary$y_hat <= pred$summary$ci_upper))
	expect_identical(predict(fit, new, keep_draws = TRUE)$predictive_draws, pred$predictive_draws)
	expect_false(identical(predict(fit, new, keep_draws = TRUE, seed = 2L)$predictive_draws, pred$predictive_draws))
	low = predict(fit, data.frame(x1 = 0, x2 = 0.5))$summary
	expect_identical(low$pi_lower, 0)
	expect_gt(low$prob_zero, 0.5)
	linear = hurdle_fit(log_transform = FALSE)
	lp = predict(linear, new, keep_draws = TRUE)
	expect_equal(lp$mean_draws, engine_draws(linear$zero_model, new) * engine_draws(linear$positive_model, new))
})

test_that("hurdle input errors", {
	expect_error(bart_machine_hurdle(X_hurdle, -y_hurdle), "y")
	expect_error(bart_machine_hurdle(X_hurdle, y_hurdle + 1, num_samples = 10, num_burn_in = 5), "zeros")
	expect_error(predict(hurdle_fit(), data.frame(x2 = 1)), "lacks x1")
})
