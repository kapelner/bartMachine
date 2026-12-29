# check_posterior_predictive(): statistics of simulated responses against those of the data

n_ppc = 250
set.seed(30)
X_ppc = data.frame(x1 = runif(n_ppc), x2 = runif(n_ppc))
mu_ppc = exp(0.5 + 1.2 * X_ppc$x1)
count_ppc = function(y, ...) bart_machine_count(X_ppc, y, num_trees = 20, num_burn_in = 100, num_samples = 300, num_chains = 1, seed = 1, ...)
bart_ppc = function(y, ...) bartMachine(X_ppc, y, num_trees = 20, num_burn_in = 100, num_samples = 300, num_chains = 1, seed = 1, verbose = FALSE, ...)
check_ppc = function(fit, ...) check_posterior_predictive(fit, ..., seed = 2, plot = FALSE)
p_ppc = function(t, statistic) t$p_value[t$statistic == statistic]

y_over = rnbinom(n_ppc, mu = mu_ppc, size = 0.8)
poisson_over = count_ppc(y_over)

test_that("a Poisson model of overdispersed counts lacks zeros and variance, a negative binomial one does not", {
	t = check_ppc(poisson_over)
	expect_equal(t$statistic, c("share_zeros", "variance", "skewness", "max"))
	expect_equal(t$observed, c(mean(y_over == 0), var(y_over), mean((y_over - mean(y_over))^3) / mean((y_over - mean(y_over))^2)^1.5, max(y_over)))
	expect_equal(p_ppc(t, "share_zeros"), 0)
	expect_equal(p_ppc(t, "variance"), 0)
	expect_gt(t$observed[1], t$upper[1])
	expect_true(all(check_ppc(count_ppc(y_over, family = "negative_binomial"))$p_value > 0.02))
	expect_true(all(check_ppc(count_ppc(rpois(n_ppc, mu_ppc)))$p_value > 0.02))
	#out of fold
	outside = check_ppc(poisson_over, predictions = "out_of_fold", k_folds = 3)
	expect_equal(p_ppc(outside, "share_zeros"), 0)
	expect_equal(outside$num_draws, rep(300, 4))
})

test_that("the p-value, the summaries and a user's function are what they say", {
	t = check_ppc(poisson_over, statistics = list("max", zeros = function(y) mean(y == 0), "share_zeros", function(y) sum(y > 3)))
	expect_equal(t$statistic, c("max", "zeros", "share_zeros", "statistic_4"))
	values = attr(t, "replicated")
	expect_equal(dim(values), c(300, 4))
	expect_identical(values[, "zeros"], values[, "share_zeros"])
	expect_equal(t$mean, unname(colMeans(values)))
	expect_equal(t$lower, unname(apply(values, 2, quantile, 0.025)))
	two_sided = function(v, o) min(1, 2 * min(mean(v >= o), mean(v <= o)))
	expect_equal(t$p_value, vapply(1 : 4, function(s) two_sided(values[, s], t$observed[s]), 0))
	expect_identical(check_ppc(poisson_over), check_ppc(poisson_over))
	expect_equal(check_ppc(poisson_over, num_draws = 50)$num_draws[1], 50)
	expect_equal(check_ppc(poisson_over, statistics = mean)$observed, mean(y_over))
})

test_that("the replicates of a count model use its exposures", {
	exposure = rep(c(0.5, 4), length.out = n_ppc)
	y = rpois(n_ppc, exposure * mu_ppc)
	of_long = function(y) sum(y[exposure == 4]) / sum(y)
	expect_gt(check_ppc(count_ppc(y, exposure = exposure), statistics = of_long)$p_value, 0.02)
	expect_gt(check_ppc(count_ppc(y, exposure = exposure), statistics = of_long, predictions = "out_of_fold", k_folds = 2)$p_value, 0.01)
})

test_that("regression models of every error distribution are checked on the scale of y", {
	noise = rnorm(n_ppc)
	y = 5 * X_ppc$x1 + noise
	t = check_ppc(bart_ppc(y))
	expect_equal(t$statistic, c("variance", "skewness", "min", "max"))
	expect_true(all(t$p_value > 0.02))
	y_log = exp(2 * X_ppc$x1 + noise)
	expect_equal(p_ppc(check_ppc(bart_ppc(y_log)), "min"), 0) #a normal model simulates negative responses
	in_logs = check_ppc(bart_ppc(y_log, response_transform = "log"))
	expect_equal(in_logs$observed[4], max(y_log))
	expect_gt(p_ppc(in_logs, "min"), 0.02)
	set.seed(31)
	y_skewed = 5 * X_ppc$x1 + rexp(n_ppc, 0.5)
	third = list(third = function(y) mean((y - mean(y))^3))
	expect_lt(check_ppc(bart_ppc(y_skewed), third)$p_value, 0.02)
	expect_gt(check_ppc(bart_ppc(y_skewed, nonparametric_errors = TRUE), third)$p_value, 0.02)
	y_fan = noise * (0.1 + 3 * X_ppc$x1)
	small = list(small = function(y) var(y[X_ppc$x1 < 0.2]))
	expect_lt(check_ppc(bart_ppc(y_fan), small)$p_value, 0.02)
	expect_gt(check_ppc(bart_ppc(y_fan, heteroskedastic = TRUE), small)$p_value, 0.005)
	expect_true("share_zeros" %in% check_ppc(bart_ppc(pmax(y_fan, 0)))$statistic)
})

test_that("a hurdle model reproduces the zeros that a regression cannot", {
	y = ifelse(runif(n_ppc) < 0.3, 0, exp(X_ppc$x1 + rnorm(n_ppc, 0, 0.4)))
	hurdle = bart_machine_hurdle(X_ppc, y, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1)
	expect_true(all(check_ppc(hurdle)$p_value > 0.01))
	expect_true(all(check_ppc(hurdle, predictions = "out_of_fold", k_folds = 2)$p_value > 0.005))
	expect_equal(p_ppc(check_ppc(bart_ppc(y)), "share_zeros"), 0)
})

test_that("check_posterior_predictive() draws and says what it needs", {
	with_plot_device(check_posterior_predictive(poisson_over, statistics = list("max", constant = function(y) 1), seed = 1))
	y = X_ppc$x1 + rnorm(n_ppc)
	expect_error(check_ppc(bart_ppc(factor(y > 0))), "check_calibration")
	expect_error(check_ppc(bart_ppc(y, quantile = 0.5)), "quantile")
	expect_error(check_ppc(bart_ppc(y, censored = y > 1)), "censored")
	expect_error(check_ppc(poisson_over, statistics = "median"), "statistics")
	expect_error(check_ppc(poisson_over, statistics = range), "one number")
	expect_error(check_ppc(poisson_over, statistics = 3), "functions")
	expect_error(check_ppc(poisson_over, statistics = function(y) NA_real_), "not defined")
})
