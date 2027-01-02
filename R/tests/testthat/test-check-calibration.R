# check_calibration(): out-of-fold and new-data calibration of classification models, and of the predictive distributions of the others

n_cal = 300
set.seed(20)
X_cal = data.frame(x1 = runif(n_cal), x2 = runif(n_cal), x3 = runif(n_cal))
mean_cal = 4 * X_cal$x1 + 2 * X_cal$x2
fit_cal = function(X = X_cal, y, ...) bartMachine(X, y, num_trees = 20, num_burn_in = 100, num_samples = 300, num_chains = 1, seed = 1, verbose = FALSE, ...)
check_cal = function(fit, ..., seed = 5) check_calibration(fit, ..., seed = seed, plot = FALSE)
statistic_of = function(t, test) t$statistic[t$test == test]
p_of = function(t, test) t$p_value[t$test == test]

y_normal = mean_cal + rnorm(n_cal, 0, 0.5)
fit_normal = fit_cal(y = y_normal)

test_that("the PITs and the tests of new data are those of R", {
	set.seed(21)
	new = data.frame(x1 = runif(40), x2 = runif(40), x3 = runif(40))
	new_y = 4 * new$x1 + 2 * new$x2 + rnorm(40, 0, 0.5)
	t = check_cal(fit_normal, new_data = new, new_y = new_y)
	draws = bart_machine_get_posterior(fit_normal, new, verbose = FALSE)$y_hat_posterior_samples
	sds = matrix(sqrt(bartMachine:::get_sigsqs_after_burn_in(fit_normal)), 40, 300, byrow = TRUE)
	pit = rowMeans(pnorm(new_y, draws, sds))
	expect_equal(attr(t, "pit"), pit, tolerance = 1e-10)
	x = 2 * pit - 1
	z = c(sqrt(3) * sum(x), sqrt(5) * sum(3 * x^2 - 1) / 2, sqrt(7) * sum(5 * x^3 - 3 * x) / 2) / sqrt(40)
	expect_equal(t$statistic[1 : 4], c(z, sum(z^2)), tolerance = 1e-8)
	expect_equal(t$p_value[1 : 4], c(2 * pnorm(-abs(z)), pchisq(sum(z^2), 3, lower.tail = FALSE)), tolerance = 1e-6)
	#the coverage by the size of the prediction
	predicted = predict(fit_normal, new, verbose = FALSE)
	quarter = ceiling(rank(predicted) / 10)
	inside = abs(x) <= 0.9
	groups = attr(t, "coverage_by_prediction")
	expect_equal(names(groups), c("from", "to", "n", "coverage", "lower", "upper"))
	expect_equal(groups$from, as.vector(tapply(predicted, quarter, min)), tolerance = 1e-10)
	expect_equal(groups$to, as.vector(tapply(predicted, quarter, max)), tolerance = 1e-10)
	expect_equal(groups$n, rep(10, 4))
	expect_equal(groups$coverage, as.vector(tapply(inside, quarter, mean)))
	wilson = suppressWarnings(prop.test(sum(inside[quarter == 1]), 10, correct = FALSE))$conf.int
	expect_equal(c(groups$lower[1], groups$upper[1]), as.vector(wilson), tolerance = 1e-8)
	pearson = if (all(inside)) list(statistic = 0, p.value = 1) else suppressWarnings(chisq.test(table(quarter, factor(inside, c(FALSE, TRUE))), correct = FALSE))
	expect_equal(statistic_of(t, "coverage"), as.vector(pearson$statistic), tolerance = 1e-8)
	expect_equal(p_of(t, "coverage"), pearson$p.value, tolerance = 1e-6)
	expect_equal(t$df, c(NA, NA, NA, 3, 3))
	coverage = attr(t, "coverage")
	expect_equal(coverage$coverage[coverage$level == 0.8], mean(abs(x) <= 0.8))
	#the 80% intervals of the package have the same responses
	intervals = calc_prediction_intervals(fit_cal(y = y_normal, nonparametric_errors = FALSE), new, conf_level = 0.8)
	expect_lte(abs(sum(new_y >= intervals[, 1] & new_y <= intervals[, 2]) - sum(abs(x) <= 0.8)), 1)
	expect_null(attr(t, "folds"))
	histogram = attr(t, "histogram")
	expect_equal(histogram$density, as.vector(table(cut(pit, (0 : 10) / 10))) / 4)
	expect_equal(histogram$lower[1], qbinom(0.025, 40, 0.1) / 4)
	expect_equal(histogram$upper[1], qbinom(0.975, 40, 0.1) / 4)
})

test_that("a right regression model looks calibrated out of fold, and wrong ones do not", {
	t = check_cal(fit_normal)
	expect_equal(t$test, c("location", "spread", "skewness", "omnibus", "coverage"))
	expect_gt(p_of(t, "omnibus"), 0.01)
	expect_equal(sort(unique(attr(t, "folds"))), 1 : 5)
	expect_identical(check_cal(fit_normal), t)
	#skewed errors
	skewed = check_cal(fit_cal(y = mean_cal + rexp(n_cal)))
	expect_lt(p_of(skewed, "skewness"), 1e-3)
	#the model's own predictive distributions with sigma halved and doubled
	new_y = mean_cal + rnorm(n_cal, 0, 0.5)
	scaled = function(factor){
		fit = fit_normal
		fit$fit$kept_sigsqs = fit$fit$kept_sigsqs * factor^2
		statistic_of(check_cal(fit, new_data = X_cal, new_y = new_y), "spread")
	}
	expect_gt(scaled(0.5), 4)
	expect_lt(scaled(2), -4)
})

test_that("heteroskedastic, nonparametric, logarithmic, linear and grouped models are checked by their own predictive distributions", {
	noise = rnorm(n_cal)
	y_fan = mean_cal + noise * (0.1 + 2 * X_cal$x1)
	by_spread = function(t) mean(abs(2 * attr(t, "pit") - 1)[X_cal$x1 < 0.3] < 0.5)
	constant = check_cal(fit_cal(y = y_fan))
	fan = check_cal(fit_cal(y = y_fan, heteroskedastic = TRUE))
	expect_gt(p_of(fan, "omnibus"), 0.005)
	expect_gt(abs(statistic_of(constant, "spread")), abs(statistic_of(fan, "spread")))
	expect_gt(by_spread(constant), 0.7) #too wide where the noise is small
	expect_lt(by_spread(fan), 0.7)

	set.seed(22)
	y_skewed = mean_cal + (rexp(n_cal) - 1)
	expect_gt(p_of(check_cal(fit_cal(y = y_skewed, nonparametric_errors = TRUE)), "omnibus"), 0.005)

	y_log = exp(mean_cal / 2 + noise * 0.8)
	fit_log = fit_cal(y = y_log, response_transform = "log")
	expect_gt(p_of(check_cal(fit_log), "omnibus"), 0.005)
	expect_lt(p_of(check_cal(fit_cal(y = y_log)), "omnibus"), 1e-3)
	#the same model of log(y) has the same PITs
	expect_equal(attr(check_cal(fit_log), "pit"), attr(check_cal(fit_cal(y = log(y_log))), "pit"), tolerance = 1e-6)

	g = sample(letters[1 : 15], n_cal, TRUE)
	intercept = rnorm(15, 0, 1.5)
	y_group = mean_cal + intercept[match(g, letters)] + 0.5 * noise
	fit_group = fit_cal(cbind(X_cal, g = g), y_group, random_intercepts = "g", linear_covariates = "x2")
	expect_gt(p_of(check_cal(fit_group), "omnibus"), 0.005)
	#whole groups held out: the groups are new to every model
	expect_gt(p_of(check_cal(fit_group, folds_vec = match(g, letters) %% 5L + 1L), "spread"), 1e-6)
})

test_that("the out-of-fold predictions are those of the models that bartMachine() builds from the other rows", {
	folds = rep(1 : 2, c(200, 100))
	rows = 1 : 200
	#the seed that the engine gives the model of fold 2, which is fitted to the rows of fold 1 (bart::refit_seed)
	second = (5 + 1000003 * 2) %% 2147483647
	same = function(fit, X = X_cal, y, ...){
		direct = bartMachine(X[rows, , drop = FALSE], y[rows], num_trees = 20, num_burn_in = 100, num_samples = 300, num_chains = 1, seed = second, verbose = FALSE, ...)
		held_out = bartMachine:::held_out_of_model(fit, folds, 5L)
		expect_equal(held_out$mean[-rows], predict(bartMachine:::on_modelled_scale(direct), X[-rows, , drop = FALSE], verbose = FALSE), tolerance = 1e-10)
		if (is.numeric(y)){
			new_y = y[-rows]
			t = check_calibration(direct, new_data = X[-rows, , drop = FALSE], new_y = new_y, seed = 5, plot = FALSE)
			expect_equal(held_out$scores$at_most[-rows], attr(t, "pit"), tolerance = 1e-9)
			expect_equal(held_out$scores$ln_density[-rows], attr(log_predictive_density(direct, new_data = X[-rows, , drop = FALSE], new_y = new_y), "pointwise"), tolerance = 1e-9)
		}
	}
	same(fit_normal, y = y_normal)
	same(fit_cal(y = y_normal, heteroskedastic = TRUE), y = y_normal, heteroskedastic = TRUE)
	same(fit_cal(y = y_normal, nonparametric_errors = TRUE), y = y_normal, nonparametric_errors = TRUE)
	same(fit_cal(y = y_normal, linear_covariates = "x3"), y = y_normal, linear_covariates = "x3")
	same(fit_cal(y = exp(y_normal), response_transform = "log"), y = exp(y_normal), response_transform = "log")
	same(fit_cal(y = y_normal, soft_splits = TRUE), y = y_normal, soft_splits = TRUE)
	same(fit_cal(y = factor(ifelse(y_normal > 3, "high", "low"))), y = factor(ifelse(y_normal > 3, "high", "low")))
	#a group that is in the held-out rows only is a new one, as it is for predict()
	X_groups = cbind(X_cal, g = c(rep(1 : 10, 20), rep(6 : 15, 10)))
	same(fit_cal(X_groups, y_normal, random_intercepts = "g"), X_groups, y_normal, random_intercepts = "g")
})

test_that("censored responses have uniform PITs under noninformative censoring", {
	set.seed(23)
	limit = mean_cal + rnorm(n_cal, 0.5, 1)
	fit = fit_cal(y = pmin(y_normal, limit), censored = y_normal > limit)
	t = check_cal(fit)
	expect_gt(p_of(t, "omnibus"), 0.005)
	new = X_cal[1 : 3, ]
	as_observed = attr(check_cal(fit, new_data = new, new_y = c(1, 2, 3)), "pit")
	right = attr(check_cal(fit, new_data = new, new_y = c(1, 2, 3), new_y_upper = c(1, Inf, 4)), "pit")
	expect_equal(right[1], as_observed[1])
	expect_true(all(right[2 : 3] > as_observed[2 : 3]))
	expect_error(check_cal(fit_normal, new_data = new, new_y = 1 : 3, new_y_upper = 2 : 4), "censored or y_upper")
})

test_that("count and hurdle models are checked with randomized PITs", {
	set.seed(24)
	mu = exp(0.3 + 1.2 * X_cal$x1)
	fit_count = function(y, ...) bart_machine_count(X_cal, y, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1, ...)
	right = check_cal(fit_count(rpois(n_cal, mu)))
	expect_gt(p_of(right, "omnibus"), 0.005)
	overdispersed = rnbinom(n_cal, mu = mu, size = 0.7)
	expect_gt(statistic_of(check_cal(fit_count(overdispersed)), "spread"), 4)
	expect_gt(p_of(check_cal(fit_count(overdispersed, family = "negative_binomial")), "omnibus"), 0.005)
	y_zero = ifelse(runif(n_cal) < 0.4, 0, exp(X_cal$x1 + rnorm(n_cal, 0, 0.5)))
	hurdle = bart_machine_hurdle(X_cal, y_zero, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1)
	t = check_cal(hurdle)
	expect_gt(p_of(t, "omnibus"), 0.005)
	expect_true(all(attr(t, "pit") >= 0 & attr(t, "pit") <= 1))
	expect_equal(check_cal(fit_count(overdispersed), new_data = X_cal, new_y = overdispersed, new_exposure = rep(1, n_cal))$n, rep(n_cal, 4))
})

test_that("the probabilities of classification models are checked out of fold, for every kind", {
	set.seed(25)
	n = 500
	X = data.frame(x1 = runif(n), x2 = runif(n))
	latent = 3 * X$x1 - 1.5 + rnorm(n)
	label = factor(ifelse(latent > 0, "yes", "no"), levels = c("yes", "no"))
	fit = fit_cal(X, label)
	t = check_cal(fit)
	expect_equal(t$level, c("yes", "yes"))
	expect_equal(t$test, c("location", "spread"))
	expect_true(all(t$p_value > 0.005))
	bins = attr(t, "bins")
	expect_equal(sum(bins$n), n)
	expect_equal(sum(bins$n * bins$observed), sum(label == "yes"))
	expect_equal(unname(attr(t, "calibration_error")), sum(bins$n * abs(bins$observed - bins$predicted)) / n)
	#the probabilities of a fold are those of a model of the other folds
	p = attr(t, "p_hat")[, "yes"]
	expect_equal(t$statistic[1], sum((label == "yes") - p) / sqrt(sum(p * (1 - p))))
	expect_equal(t$statistic[2], sum(((label == "yes") - p) * (1 - 2 * p)) / sqrt(sum((1 - 2 * p)^2 * p * (1 - p))))
	#responses that follow the opposite probabilities, and more extreme ones, are not calibrated
	new_y = factor(ifelse(runif(n) < pnorm(3 * X$x1 - 1.5) / 2 + 0.25, "yes", "no"), levels = c("yes", "no"))
	expect_gt(check_cal(fit, new_data = X, new_y = new_y)$statistic[2], 3)

	level = cut(latent, c(-Inf, -0.5, 0.7, Inf), labels = c("low", "mid", "high"))
	ordinal = check_cal(fit_cal(X, factor(level, ordered = TRUE)))
	multiclass = check_cal(fit_cal(X, factor(level, ordered = FALSE)))
	for (t in list(ordinal, multiclass)){
		expect_equal(t$level, rep(c("low", "mid", "high"), each = 2))
		expect_true(all(t$p_value > 0.001))
		expect_equal(rowSums(attr(t, "p_hat")), rep(1, n))
	}
	with_groups = fit_cal(cbind(X, g = rep(1 : 10, n / 10)), label, random_intercepts = "g")
	expect_true(all(check_cal(with_groups)$p_value > 0.001))
})

test_that("check_calibration() draws its plots and says what it needs", {
	with_plot_device({
		check_calibration(fit_normal, seed = 1, k_folds = 2)
		check_calibration(fit_cal(y = factor(y_normal > 3)), seed = 1, k_folds = 2, num_bins = 5)
	})
	expect_error(check_cal(fit_cal(y = y_normal, quantile = 0.5)), "share_below")
	expect_error(check_cal(fit_normal, new_data = X_cal), "together")
	expect_error(check_cal(fit_normal, new_data = X_cal, new_y = 1), "for each row")
	expect_error(check_cal(fit_normal, new_data = replace(X_cal, 1, NA), new_y = y_normal), "missing values")
	expect_error(check_cal(lm(y_normal ~ 1)), "class \"lm\"")
	expect_error(check_cal(fit_normal, folds_vec = rep(1L, n_cal)), "at least two folds")
	expect_error(check_cal(fit_normal, new_data = X_cal, new_y = y_normal, new_exposure = 1), "count models")
	file = tempfile()
	bart_machine_export(fit_normal, file)
	loaded = bart_machine_import(file)
	expect_error(check_cal(loaded), "training data")
	expect_equal(check_cal(loaded, new_data = X_cal, new_y = y_normal), check_cal(fit_normal, new_data = X_cal, new_y = y_normal), ignore_attr = TRUE)
})

test_that("a censored model takes new_y_upper also when it was loaded from a file", {
	limit = 3.5
	upper = ifelse(y_normal > limit, Inf, y_normal)
	y = pmin(y_normal, limit)
	fit = fit_cal(y = y, censored = y_normal > limit)
	for (write in list(bart_machine_export, bart_machine_save)){
		file = tempfile()
		write(fit, file)
		loaded = if (identical(write, bart_machine_save)) bart_machine_load(file) else bart_machine_import(file)
		expect_equal(check_cal(loaded, new_data = X_cal, new_y = y, new_y_upper = upper), check_cal(fit, new_data = X_cal, new_y = y, new_y_upper = upper), ignore_attr = TRUE)
		expect_equal(log_predictive_density(loaded, X_cal, y, new_y_upper = upper, seed = 1), log_predictive_density(fit, X_cal, y, new_y_upper = upper, seed = 1), ignore_attr = TRUE)
		expect_error(check_cal(loaded, new_data = X_cal, new_y = y, new_y_upper = y - 1), "must not be below")
	}
	expect_error(check_cal(fit_normal, new_data = X_cal, new_y = y_normal, new_y_upper = y_normal), "built with censored")
})

test_that("the log predictive density is that of R, and prefers the right model", {
	set.seed(26)
	new = X_cal[1 : 30, ]
	new_y = mean_cal[1 : 30] + rnorm(30, 0, 0.5)
	lpd = function(fit, ...) log_predictive_density(fit, ..., seed = 3)
	draws = bart_machine_get_posterior(fit_normal, new, verbose = FALSE)$y_hat_posterior_samples
	sds = matrix(sqrt(bartMachine:::get_sigsqs_after_burn_in(fit_normal)), 30, 300, byrow = TRUE)
	by_hand = log(rowMeans(dnorm(new_y, draws, sds)))
	t = lpd(fit_normal, new_data = new, new_y = new_y)
	expect_equal(attr(t, "pointwise"), by_hand, tolerance = 1e-10)
	expect_equal(unlist(t), c(log_density = sum(by_hand), se = sqrt(30) * sd(by_hand), mean = mean(by_hand), n = 30))
	better = function(right, wrong){
		a = lpd(right)
		b = lpd(wrong)
		expect_identical(attr(a, "folds"), attr(b, "folds"))
		d = attr(a, "pointwise") - attr(b, "pointwise")
		expect_gt(sum(d), 2 * sqrt(n_cal) * sd(d))
	}
	y_fan = mean_cal + rnorm(n_cal) * (0.1 + 2 * X_cal$x1)
	better(fit_cal(y = y_fan, heteroskedastic = TRUE), fit_cal(y = y_fan))
	y_log = exp(mean_cal / 2 + rnorm(n_cal, 0, 0.5))
	better(fit_cal(y = y_log, response_transform = "log"), fit_cal(y = y_log)) #both on the scale of y
	counts = rnbinom(n_cal, mu = exp(1 + X_cal$x1), size = 1)
	fit_count = function(...) bart_machine_count(X_cal, counts, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1, ...)
	better(fit_count(family = "negative_binomial"), fit_count())
	#for classes, minus the log loss
	label = factor(ifelse(mean_cal + rnorm(n_cal) > 3, "yes", "no"))
	t = lpd(fit_cal(y = label))
	p = attr(check_calibration(fit_cal(y = label), folds_vec = attr(t, "folds"), seed = 3, plot = FALSE), "p_hat")
	expect_equal(attr(t, "pointwise"), log(p[cbind(1 : n_cal, match(as.character(label), colnames(p)))]), tolerance = 1e-12)
	expect_error(lpd(fit_cal(y = y_normal, quantile = 0.2)), "quantile")
})

test_that("the density of nonparametric errors integrates to 1 and matches its distribution function", {
	fit = fit_cal(y = mean_cal + (rexp(n_cal) - 1), nonparametric_errors = TRUE)
	grid = seq(-30, 60, length.out = 9001)
	x = bartMachine:::prepare_prediction_data(fit, X_cal[rep(1, length(grid)), ])
	s = bartMachine:::regression_scores(fit, x, grid)
	density = exp(s$ln_density)
	expect_equal(sum(density) * 0.01, 1, tolerance = 2e-3)
	expect_equal(max(abs(cumsum(density) * 0.01 - s$at_most)), 0, tolerance = 0.02)
	interval = calc_prediction_intervals(fit, X_cal[1, ], conf_level = 0.9)
	inside = grid >= interval[1] & grid <= interval[2]
	expect_equal(range(s$at_most[inside]), c(0.05, 0.95), tolerance = 0.02)
})

test_that("the coverage by the size of the prediction finds noise that grows with the mean, which the other tests can miss", {
	set.seed(24)
	y_grows = mean_cal + rnorm(n_cal) * (0.2 + 0.5 * mean_cal)
	constant = check_cal(fit_cal(y = y_grows))
	expect_lt(p_of(constant, "coverage"), 1e-3)
	shares = attr(constant, "coverage_by_prediction")$coverage
	expect_gt(shares[1], shares[4] + 0.1)
	varying = check_cal(fit_cal(y = y_grows, heteroskedastic = TRUE))
	expect_gt(p_of(varying, "coverage"), 0.01)

	#the arguments change nothing else
	other = check_cal(fit_normal, num_groups = 3, coverage_level = 0.8)
	t = check_cal(fit_normal)
	expect_equal(nrow(attr(other, "coverage_by_prediction")), 3)
	expect_equal(attr(other, "coverage_level"), 0.8)
	expect_identical(other$p_value[1 : 4], t$p_value[1 : 4])
	expect_identical(attr(other, "pit"), attr(t, "pit"))
	expect_equal(sum(attr(other, "coverage_by_prediction")$coverage) / 3, attr(t, "coverage")$coverage[80])
	one = check_cal(fit_normal, num_groups = 1)
	expect_true(is.na(p_of(one, "coverage")))
	expect_error(check_cal(fit_normal, num_groups = 0), "num_groups")
	expect_error(check_cal(fit_normal, coverage_level = 1), "coverage_level")

	#a model of log(y) gives its groups in the unit of y
	fit_log = fit_cal(y = exp(y_normal / 4), response_transform = "log")
	groups = attr(check_cal(fit_log), "coverage_by_prediction")
	expect_true(all(groups$from > 0.5 & groups$to < 2 * max(exp(y_normal / 4))))

	#it is printed below the tests, and remains a data frame
	expect_output(print(constant), "share of the responses in the 90% prediction interval, by the size of the prediction:\n +from +to +n coverage lower upper")
	expect_s3_class(constant, "data.frame")
	expect_equal(nrow(constant[constant$p_value < 2, ]), 5)
	expect_length(ggplot2::ggplot_build(attr(constant, "plot"))$layout$layout$PANEL, 3)
})
