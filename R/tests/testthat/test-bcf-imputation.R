# bart_machine_bcf(impute = TRUE), and covariates with the name of a column that a model adds
set.seed(52)
n_im = 80
X_im = data.frame(x1 = runif(n_im), x2 = rnorm(n_im), b = factor(sample(c("no", "yes"), n_im, TRUE)))
X_im$x3 = X_im$x1 + rnorm(n_im, 0, 0.05)
X_im$g = factor(c("low", "mid", "high")[cut(X_im$x1, 3)])
z_im = rep(0:1, n_im / 2)
y_im = X_im$x1 + z_im * (1 + X_im$x2) + rnorm(n_im, 0, 0.2)
few = list(num_trees = 10, num_burn_in = 20, num_samples = 30, num_chains = 1, seed = 4)
bcf_im = function(X, ...) do.call(bart_machine_bcf, c(list(X = X, treatment = z_im, y = y_im, num_effect_trees = 5, verbose = FALSE, ...), few))
with_missing = X_im
with_missing$x3[1:15] = NA
with_missing$b[10:20] = NA
with_missing$g[30:40] = NA

test_that("the models that impute do not keep the training data", {
	size = function(n){
		X = as.data.frame(matrix(rnorm(n * 20), n))
		X$text = rep(c("u", "v"), n / 2)
		X$text[n] = NA
		for (j in 1:4) X[j, j] = NA
		m = do.call(bart_machine_bcf, c(list(X = X, treatment = rep(0:1, n / 2), y = rnorm(n), num_effect_trees = 2, verbose = FALSE), few))
		new = X[c(1:4, n), ]
		new$text[2] = "w" #not in the training data
		expect_length(suppressWarnings(bcf_effects(m, new))$cate, 5)
		length(serialize(m$imputation, NULL))
	}
	expect_lt(size(6000), 1.5 * size(600)) #the trees of both have about the same size. The data alone would be 10 times as large
})

test_that("missing covariates are imputed from the other covariates, never from the treatment or the response", {
	m = bcf_im(with_missing)
	filled = bartMachine:::bcf_training_covariates(m)
	expect_false(anyNA(filled))
	expect_identical(filled$x1, X_im$x1)
	observed = !is.na(with_missing$x3)
	expect_identical(filled$x3[observed], X_im$x3[observed])
	expect_lt(mean(abs(filled$x3[!observed] - X_im$x3[!observed])), 0.15) #x3 is x1 with little noise; its mean absolute deviation is about 0.25
	expect_gt(mean(filled$g[30:40] == X_im$g[30:40]), 0.7) #g is made of x1
	# by the model that the documentation promises
	by_hand = bartMachine(with_missing[observed, -4], X_im$x3[observed], num_samples = 250, use_missing_data = TRUE, seed = 4, num_chains = 1, verbose = FALSE)
	expect_identical(filled$x3[!observed], predict(by_hand, with_missing[!observed, -4], verbose = FALSE))
	# the same imputations with another response and the other treatment
	other = do.call(bart_machine_bcf, c(list(X = with_missing, treatment = 1 - z_im, y = rev(y_im)^3, num_effect_trees = 5, verbose = FALSE), few))
	expect_identical(bartMachine:::bcf_training_covariates(other), filled)
	# and the fit is that of the imputed data
	expect_identical(bcf_im(filled)$cate_draws, m$cate_draws)
	expect_output(print(m), "missing values imputed: 11 of b, 15 of x3, 11 of g")
})

test_that("a factor of two levels is imputed by the level that the others point to, whatever its levels are called", {
	for (levels in list(c("0", "1"), c("no", "yes"), c("b", "a"))){
		X = data.frame(x1 = X_im$x1, f = factor(levels[1 + (X_im$x1 > 0.5)], levels = levels))
		truth = X$f
		X$f[1:20] = NA
		filled = bartMachine:::bcf_training_covariates(bcf_im(X))$f
		expect_gt(mean(as.character(filled[1:20]) == as.character(truth[1:20])), 0.85, label = paste("share of right imputations of", levels[1], "and", levels[2]))
	}
})

test_that("new data are imputed by the same models", {
	m = bcf_im(with_missing)
	expect_equal(bcf_effects(m, with_missing[1:20, ])$cate_draws, m$cate_draws[1:20, ], tolerance = 1e-12)
	new = X_im[1:3, ]
	new$x3[2] = NA
	expect_true(all(is.finite(bcf_effects(m, new)$cate)))
	new$x2[2] = NA
	expect_error(bcf_effects(m, new), "x2\" has missing values here and had none")
	file = tempfile()
	on.exit(unlink(file))
	bart_machine_save(m, file)
	loaded = bart_machine_load(file)
	expect_identical(bcf_effects(loaded, X_im[1:5, ])$cate_draws, bcf_effects(m, X_im[1:5, ])$cate_draws)
	expect_error(bcf_effects(loaded, new), "no models to impute")
	causal = do.call(bart_machine_causal, c(list(X = with_missing, treatment = z_im, y = y_im, method = "bcf", num_effect_trees = 5), few))
	expect_equal(causal$cate_draws, m$cate_draws, tolerance = 1e-12)
	expect_true(all(is.finite(predict(causal, with_missing[1:20, ])$cate$estimate)))
	expect_s3_class(check_causal_assumptions(causal, plot = FALSE, k_folds = 2, seed = 1), "bartMachine_check")
})

test_that("the training rows have the same effects as new data, also with estimated propensity scores", {
	for (seed in 1:12){
		set.seed(seed)
		X = data.frame(a = runif(60), b = rnorm(60))
		z = rbinom(60, 1, pnorm(X$a - 0.5))
		m = bart_machine_bcf(X, z, X$a + z * (1 + X$b) + rnorm(60, 0, 0.3), num_trees = 10, num_effect_trees = 5, num_burn_in = 20, num_samples = 20, num_chains = 1, seed = seed, verbose = FALSE)
		expect_identical(unname(m$propensity), unname(predict(m$propensity_model, X, verbose = FALSE)))
		expect_equal(unname(bcf_effects(m, X)$cate_draws), unname(m$cate_draws), tolerance = 1e-12)
	}
})

test_that("what cannot be imputed is said, and the simple cases", {
	expect_error(bcf_im(cbind(X_im, m = NA_real_)), "only missing values")
	expect_error(bcf_im(with_missing, impute = FALSE), "impute = TRUE")
	X = X_im
	X$one = c(NA, rep(7, n_im - 1))
	X$level = factor(c(NA, rep("only", n_im - 1)))
	X$text = c(NA, rep(c("u", "v"), length.out = n_im - 1))
	filled = bartMachine:::bcf_training_covariates(bcf_im(X))
	expect_identical(filled$one[1], 7)
	expect_identical(as.character(filled$level[1]), "only")
	expect_true(filled$text[1] %in% c("u", "v"))
	single = bcf_im(data.frame(x1 = replace(X_im$x1, 1:5, NA)))
	expect_equal(bartMachine:::bcf_training_covariates(single)$x1[1:5], rep(mean(X_im$x1[-(1:5)]), 5), tolerance = 1e-12)
	expect_silent(bcf_im(X_im))
})

test_that("a covariate with the name of a column that the model adds is renamed in the trees, with a warning", {
	named = function(name, more = NULL) setNames(data.frame(X_im$x1, X_im$x2), c(name, if (is.null(more)) "x2" else more))
	time = rep(1:4, n_im / 4)
	event_times = lapply(time, function(t) if (t > 2) 1 else numeric(0))
	models = list(
		time = function(X) do.call(bart_machine_survival, c(list(X = X, time = time, event = z_im == 1), few)),
		time_since = function(X) do.call(bart_machine_recurrent, c(list(X = X, event_times = event_times, end_time = time), few)),
		treatment = function(X) do.call(bart_machine_causal, c(list(X = X, treatment = z_im, y = y_im), few)),
		propensity_score = function(X) do.call(bart_machine_causal, c(list(X = X, treatment = z_im, y = y_im), few)),
		propensity = function(X) bcf_im(X))
	draws = function(m, X) if (inherits(m, "bartMachineBCF")) bcf_effects(m, X)$cate_draws else {
		p = if (inherits(m, "bartMachineRecurrent")) predict(m, X, event_times = event_times[1:5], end_time = time[1:5])$expected_events else predict(m, X)
		unlist(Filter(is.numeric, p))
	}
	for (name in names(models)){
		X = named(name)
		expect_warning(m <- models[[name]](X), paste0("\"", name, "\" is called \"x_", name, "\""), fixed = TRUE)
		plain = models[[name]](named("x1")) # the name changes nothing but the name
		new = X[1:5, ]
		expect_identical(draws(m, new), draws(plain, named("x1")[1:5, ]), info = name)
		file = tempfile()
		bart_machine_save(m, file)
		expect_identical(draws(bart_machine_load(file), new), draws(m, new), info = name)
		unlink(file)
	}
	# a taken name, and a model without the column
	expect_warning(m <- models$time(named("time", "x_time")), "x_x_time")
	expect_identical(m$features, c("x_x_time", "x_time"))
	expect_silent(do.call(bart_machine_causal, c(list(X = named("propensity_score"), treatment = z_im, y = y_im, propensity = FALSE), few)))
	expect_silent(do.call(bart_machine_hurdle, c(list(X = named("time"), y = pmax(y_im - 0.5, 0)), few)))
	# a factor has other names in the trees: nothing to rename
	expect_silent(models$time(setNames(X_im[c("g", "x2")], c("time", "x2"))))
	file = tempfile()
	m = suppressWarnings(models$propensity(named("propensity")))
	bart_machine_export(m, file)
	expect_identical(draws(bart_machine_import(file), named("propensity")[1:5, ]), draws(m, named("propensity")[1:5, ]))
	unlink(file)
})
