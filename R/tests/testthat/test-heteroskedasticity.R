# check_assumption_homoskedasticity(): the score tests against R's lm and pchisq, and the three tests on data with and without heteroskedasticity

set.seed(304)
n_het = 200
X_het = data.frame(x1 = runif(n_het), x2 = runif(n_het), g = factor(sample(c("a", "b"), n_het, TRUE)))
mean_het = 5 * X_het$x1 + 3 * X_het$x2
y_fan = mean_het + rnorm(n_het, 0, 0.05 + 2.5 * X_het$x1^2)
y_flat = mean_het + rnorm(n_het, 0, 1)
het_args = list(num_trees = 20, num_burn_in = 50, num_samples = 100, num_chains = 1, seed = 3, verbose = FALSE)
fit_fan = do.call(bartMachine, c(list(X_het, y_fan), het_args))
fit_flat = do.call(bartMachine, c(list(X_het, y_flat), het_args))

test_that("the score tests are n R^2 of lm() of the squared residuals, with pchisq() p-values", {
	t = check_assumption_homoskedasticity(fit_fan, tests = c("breusch_pagan", "white"), residuals = "in_sample")
	expect_identical(t$test, c("breusch_pagan", "white"))
	u = attr(t, "residuals")^2
	expect_equal(attr(t, "residuals"), fit_fan$y - fit_fan$y_hat)
	Z = bartMachine:::training_predictors(fit_fan)
	r2 = summary(lm(u ~ Z))$r.squared
	expect_equal(t$statistic[1], n_het * r2, tolerance = 1e-10)
	expect_identical(t$df[1], qr(cbind(1, Z))$rank - 1)
	expect_equal(t$p_value[1], pchisq(n_het * r2, t$df[1], lower.tail = FALSE), tolerance = 1e-8)
	yh = fit_fan$y_hat
	r2w = summary(lm(u ~ yh + I(yh^2)))$r.squared
	expect_equal(t$statistic[2], n_het * r2w, tolerance = 1e-10)
	expect_equal(t$p_value[2], pchisq(n_het * r2w, 2, lower.tail = FALSE), tolerance = 1e-8)
})

test_that("the three tests find the heteroskedasticity of a fan and not where there is none", {
	fan = check_assumption_homoskedasticity(fit_fan, num_permutations = 19, seed = 1)
	expect_named(fan, c("test", "statistic", "df", "p_value", "n"))
	expect_identical(fan$test, c("breusch_pagan", "white", "bart"))
	expect_true(all(fan$p_value[1 : 2] < 0.01))   #small, short fits: in-sample residuals of 20 trees
	expect_identical(fan$p_value[3], 1 / 20)   #the smallest p-value with 19 permutations
	flat = check_assumption_homoskedasticity(fit_flat, num_permutations = 19, seed = 1)
	expect_true(all(flat$p_value > 0.05))
})

test_that("out-of-fold residuals are reproducible with a seed and differ from the in-sample ones", {
	a = check_assumption_homoskedasticity(fit_fan, tests = "white", residuals = "out_of_fold", seed = 2)
	b = check_assumption_homoskedasticity(fit_fan, tests = "white", residuals = "out_of_fold", seed = 2)
	expect_identical(a, b)
	expect_false(isTRUE(all.equal(attr(a, "residuals"), fit_fan$y - fit_fan$y_hat)))
})

test_that("the residual plot shows the residuals that are tested", {
	for (residuals in c("in_sample", "out_of_fold")){
		for (hetero_plot in c("yhats", "ys")){
			t = check_assumption_homoskedasticity(fit_fan, tests = "white", residuals = residuals, seed = 2, hetero_plot = hetero_plot, plot = FALSE)
			shown = attr(t, "plot")$data
			tested = attr(t, "residuals")
			expect_identical(shown$residual, tested)
			expect_equal(shown$x, if (hetero_plot == "ys") fit_fan$y else fit_fan$y - tested)
		}
	}
	#a model without in-sample predictions has out-of-fold residuals to show
	no_in_sample = do.call(bartMachine, c(list(X_het, y_fan), het_args, run_in_sample = FALSE))
	t = check_assumption_homoskedasticity(no_in_sample, tests = "white", residuals = "out_of_fold", seed = 2, plot = FALSE)
	expect_identical(attr(t, "plot")$data$residual, attr(t, "residuals"))
	expect_length(attr(t, "residuals"), n_het)
})

test_that("check_assumption_homoskedasticity() refuses what it cannot test", {
	y_class = factor(ifelse(y_flat > median(y_flat), "a", "b"))
	cfit = do.call(bartMachine, c(list(X_het, y_class), het_args))
	expect_error(check_assumption_homoskedasticity(cfit), "for regression models")
	expect_error(check_assumption_homoskedasticity(fit_fan, tests = "levene"), "tests")
	expect_error(check_assumption_homoskedasticity(fit_fan, residuals = "out_of_fold", k_folds = 500), "k_folds must be at most")
	expect_equal(attr(check_assumption_homoskedasticity(fit_fan, tests = "white"), "residuals"), fit_fan$y - fit_fan$y_hat)   #in-sample by default
})

test_that("sigma^2 of a heteroskedastic model is the constant that the help says, and what refuses such a model names the way out", {
	hfit = do.call(bartMachine, c(list(X_het, y_fan), het_args, heteroskedastic = TRUE))
	expect_equal(get_sigsqs(hfit), rep(diff(range(y_fan))^2, hfit$num_iterations_after_burn_in))
	expect_error(investigate_var_importance(hfit, plot = FALSE), "without heteroskedastic = TRUE", fixed = TRUE)
	expect_error(pd_plot(hfit, 1), "without heteroskedastic = TRUE", fixed = TRUE)
	expect_error(pd_plot(do.call(bartMachine, c(list(X_het, y_fan), het_args, linear_covariates = names(X_het)[1])), 1), "nonparametric_errors = TRUE.$")
})
