#The additions to the sampler of 2.3.0: linear part, random intercepts, censoring, ordinal responses, heteroskedastic BART

additions_data = function(n = 300, seed = 1){
	set.seed(seed)
	X = data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n), g = factor(sample(letters[1 : 6], n, TRUE)))
	effects = c(a = -1, b = -0.5, c = 0, d = 0.5, e = 1, f = 0)
	f = 4 * X$x1 + sin(2 * pi * X$x2)
	list(X = X, f = f, effects = effects, y = f + effects[as.character(X$g)] + rnorm(n, 0, 0.3))
}

test_that("the linear part recovers the slope and enters every prediction", {
	d = additions_data()
	bm = build_bart_machine(d$X[, 1 : 3], d$y - d$effects[as.character(d$X$g)], linear_covariates = "x1", num_trees = 20, num_burn_in = 200,
		num_samples = 400, seed = 1, num_chains = 1, verbose = FALSE)
	beta = get_linear_part(bm)$beta
	expect_equal(dim(beta), c(400L, 1L))
	expect_lt(abs(mean(beta) - 4), 1.5)
	post = bart_machine_get_posterior(bm, d$X[1 : 20, 1 : 3])
	expect_equal(post$y_hat, rowMeans(post$y_hat_posterior_samples), tolerance = 1e-10)
	expect_equal(predict(bm, d$X[1 : 20, 1 : 3]), post$y_hat)
	expect_equal(bm$y_hat_train[1 : 20], post$y_hat, tolerance = 1e-10)
	ci = calc_credible_intervals(bm, d$X[1 : 20, 1 : 3])
	pi = calc_prediction_intervals(bm, d$X[1 : 20, 1 : 3])
	expect_true(all(ci[, 1] < post$y_hat & post$y_hat < ci[, 2]))
	expect_true(all(pi[, 1] < ci[, 1] & ci[, 2] < pi[, 2]))
	file = tempfile(fileext = ".rds")
	bart_machine_export(bm, file)
	expect_equal(readRDS(file)$format_version, 2L)
	imported = bart_machine_import(file)
	expect_equal(predict(imported, d$X[1 : 20, 1 : 3]), post$y_hat)
	expect_equal(calc_prediction_intervals(imported, d$X[1 : 20, 1 : 3]), pi)
	expect_error(k_fold_cv(d$X[, 1 : 3], d$y, k_folds = 2, linear_covariates = "x1", verbose = FALSE), "does not support")
	expect_error(build_bart_machine(d$X, d$y, linear_covariates = "nope", verbose = FALSE), "does not have")
	expect_error(build_bart_machine(d$X, d$y, linear_covariates = "g", verbose = FALSE), "must be numeric")
})

test_that("random intercepts are estimated, and new groups get none", {
	d = additions_data(400)
	bm = build_bart_machine(d$X, d$y, random_intercepts = "g", num_trees = 20, num_burn_in = 200, num_samples = 400, seed = 2,
		num_chains = 1, verbose = FALSE)
	draws = get_linear_part(bm)
	expect_null(draws$beta)
	expect_equal(colnames(draws$random_intercepts), letters[1 : 6])
	b = colMeans(draws$random_intercepts)
	#identified up to the mean, which the trees absorb
	expect_gt(cor(b, d$effects), 0.95)
	expect_true(all(draws$tau_sq > 0))
	new = d$X[1 : 3, ]
	new$g = factor(c("a", "zz", "e"))
	p = predict(bm, new)
	expect_length(p, 3)
	pi = calc_prediction_intervals(bm, new)
	expect_gt(pi[2, 2] - pi[2, 1], pi[1, 2] - pi[1, 1])
	expect_error(predict(bm, d$X[1 : 3, 1 : 3]), "groups of the random intercepts")
})

test_that("classification with a linear part works through the latent variables", {
	d = additions_data(300)
	yc = factor(ifelse(d$f + rnorm(300) > 2, "yes", "no"), levels = c("yes", "no"))
	bm = build_bart_machine(d$X[, 1 : 3], yc, linear_covariates = "x1", num_trees = 20, num_burn_in = 200, num_samples = 300, seed = 3,
		num_chains = 1, verbose = FALSE)
	p = predict(bm, d$X[, 1 : 3])
	expect_true(all(p > 0 & p < 1))
	expect_gt(cor(p, pnorm(d$f - 2)), 0.8)
	expect_gt(mean(get_linear_part(bm)$beta), 0)
	expect_error(calc_prediction_intervals(bm, d$X[1 : 3, 1 : 3]), "Prediction intervals are for regression")
})

test_that("the experimental half-Cauchy prior of the random intercepts is off by default and pulls a small variance less upwards", {
	d = additions_data(400)
	no_groups = d$f + rnorm(400, 0, 0.3)
	fit = function(y, prior = NULL){
		old = options(bartMachine.experimental_group_prior = prior)
		on.exit(options(old))
		build_bart_machine(d$X, y, random_intercepts = "g", num_trees = 20, num_burn_in = 200, num_samples = 400, seed = 2, num_chains = 1, verbose = FALSE)
	}
	today = fit(no_groups)
	half_cauchy = fit(no_groups, "half-cauchy")
	expect_null(today$additions$group$prior)
	#without the step that rescales the standard deviation and the intercepts together: other draws of the same posterior
	plain = fit(no_groups, "half-cauchy-plain")
	expect_false(identical(get_linear_part(plain)$tau_sq, get_linear_part(half_cauchy)$tau_sq))
	expect_lt(median(get_linear_part(plain)$tau_sq), 0.5 * median(get_linear_part(today)$tau_sq))
	expect_identical(half_cauchy$additions$group$prior, "half-cauchy")
	expect_null(bartMachine:::additions_for_engine(today$additions, structure(matrix(0, 6, 1), groups = 0 : 5), NULL)$group_half_cauchy)
	expect_identical(get_linear_part(fit(no_groups))$tau_sq, get_linear_part(today)$tau_sq)
	expect_lt(median(get_linear_part(half_cauchy)$tau_sq), 0.5 * median(get_linear_part(today)$tau_sq))
	#large differences between the groups are found with it too, also for two classes and for an ordinal response
	y = d$f + 3 * d$effects[as.character(d$X$g)]
	b = get_linear_part(fit(y + rnorm(400, 0, 0.3), "half-cauchy"))$random_intercepts
	expect_gt(cor(colMeans(b), d$effects[colnames(b)]), 0.98)
	for (response in list(factor(ifelse(y + rnorm(400) > median(y), "yes", "no"), levels = c("yes", "no")), cut(y + rnorm(400), quantile(y, c(0, 0.3, 0.7, 1)) + c(-9, 0, 0, 9), ordered_result = TRUE))){
		b = get_linear_part(fit(response, "half-cauchy"))$random_intercepts
		expect_gt(cor(colMeans(b), d$effects[colnames(b)]), 0.85)
	}
	expect_error(fit(no_groups, "half-normal"), "experimental_group_prior")
})

test_that("the functions that predict at the training rows have the linear covariates and the groups", {
	d = additions_data(120)
	models = list(
		linear = list(X = d$X[, 1 : 3], y = d$y, linear_covariates = c("x1", "x3")),
		intercepts = list(X = d$X, y = d$y, random_intercepts = "g"),
		both = list(X = d$X, y = d$y, linear_covariates = "x1", random_intercepts = "g"),
		classification = list(X = d$X, y = factor(ifelse(d$y > median(d$y), "yes", "no")), linear_covariates = "x1", random_intercepts = "g"))
	for (name in names(models)){
		bm = do.call(build_bart_machine, c(models[[name]], list(num_trees = 10, num_burn_in = 50, num_samples = 200, seed = 3, num_chains = 2, verbose = FALSE)))
		X = models[[name]]$X
		conv = bart_machine_convergence_diagnostics(bm, verbose = FALSE)
		expect_equal(sum(!is.na(conv$diagnostics$row)), 50, info = name)
		#f(x) with the linear part and the intercepts: the R-hat of the draws at the rows of the data as the user gave them
		rows = c(1, 60, 120)
		conv = bart_machine_convergence_diagnostics(bm, rows = rows, verbose = FALSE)
		draws = bart_machine_get_posterior(bm, X[rows, ])$y_hat_posterior_samples
		if (name == "classification") draws = qnorm(draws)
		layout = bartMachine:::kept_draws_chain_layout(bm)
		expected = vapply(1 : 3, function(i) bartMachine:::convergence_stats(bartMachine:::kept_draws_to_chains(draws[i, ], layout))[["rhat"]], 0)
		at_rows = conv$diagnostics[!is.na(conv$diagnostics$row), ]
		expect_equal(at_rows$rhat[match(rows, at_rows$row)], expected, tolerance = 1e-3, info = name)
		if (name == "classification") next
		#the bars are the intervals at the training data
		p = plot_y_vs_yhat(bm, credible_intervals = TRUE, verbose = FALSE)
		expect_equal(unname(p$data$lower), unname(calc_credible_intervals(bm, X)[, 1]), info = name)
		expect_equal(dim(get_projection_weights(bm, regression_kludge = TRUE)), c(120L, 120L), info = name)
	}
})

test_that("right-censored responses are imputed above their censoring times", {
	set.seed(4)
	n = 400
	X = data.frame(x1 = runif(n), x2 = runif(n))
	log_t = 1 + 2 * X$x1 + rnorm(n, 0, 0.3)
	log_c = runif(n, 1, 4)
	y = pmin(log_t, log_c)
	censored = log_t > log_c
	bm = build_bart_machine(X, y, censored = censored, num_trees = 20, num_burn_in = 200, num_samples = 400, seed = 4, num_chains = 1,
		verbose = FALSE)
	naive = build_bart_machine(X, y, num_trees = 20, num_burn_in = 200, num_samples = 400, seed = 4, num_chains = 1, verbose = FALSE)
	truth = 1 + 2 * X$x1
	expect_lt(sqrt(mean((predict(bm, X) - truth)^2)), 0.6 * sqrt(mean((predict(naive, X) - truth)^2)))
	expect_error(build_bart_machine(X, y, censored = censored, y_upper = y + 1, verbose = FALSE), "not both")
	expect_error(build_bart_machine(X, y, y_upper = y - 1, verbose = FALSE), "below")
	#interval censoring: every response known only to the unit interval around it
	lo = floor(log_t)
	bm_interval = build_bart_machine(X, lo, y_upper = lo + 1, num_trees = 20, num_burn_in = 200, num_samples = 300, seed = 5,
		num_chains = 1, verbose = FALSE)
	expect_lt(sqrt(mean((predict(bm_interval, X) - truth)^2)), 0.5)
})

test_that("ordinal responses give class probabilities and ordered cutpoints", {
	set.seed(6)
	n = 400
	X = data.frame(x1 = runif(n), x2 = runif(n))
	z = 3 * X$x1 + rnorm(n)
	y = cut(z, c(-Inf, 0.5, 1.5, 2.5, Inf), labels = c("low", "mid", "high", "top"), ordered_result = TRUE)
	bm = build_bart_machine(X, y, num_trees = 20, num_burn_in = 300, num_samples = 300, seed = 6, num_chains = 1, verbose = FALSE)
	expect_equal(bm$pred_type, "ordinal")
	expect_output(summary(bm), "for ordinal")
	p = predict(bm, X[1 : 10, ])
	expect_equal(dim(p), c(10L, 4L))
	expect_equal(unname(rowSums(p)), rep(1, 10), tolerance = 1e-10)
	cls = predict(bm, X, type = "class")
	expect_true(is.ordered(cls))
	expect_gt(mean(as.integer(cls) == as.integer(y)), 0.45)
	cuts = get_cutpoints(bm)
	expect_equal(ncol(cuts), 3L)
	expect_true(all(cuts[, 1] == 0 & cuts[, 2] > 0 & cuts[, 3] > cuts[, 2]))
	#the gaps of the true model are 1 on the scale of the noise
	expect_lt(abs(mean(cuts[, 2]) - 1), 0.5)
	expect_error(get_cutpoints(build_bart_machine(X, z, num_trees = 5, num_burn_in = 5, num_samples = 5, verbose = FALSE)), "not an ordinal")
})

test_that("the cloglog link of ordinal models fits cloglog data, survives export and is refused where it does not apply", {
	set.seed(16)
	n = 400
	X = data.frame(x1 = runif(n), x2 = runif(n))
	f = 3 * X$x1 - 1
	cuts = c(-Inf, 0, 1, 2, Inf)
	z = f + log(-log(1 - runif(n)))  #P(z <= c) = 1 - exp(-exp(c - f))
	y = cut(z, cuts, labels = c("a", "b", "c", "d"), ordered_result = TRUE)
	bm = build_bart_machine(X, y, ordinal_link = "cloglog", num_trees = 20, num_burn_in = 300, num_samples = 300, seed = 16, num_chains = 1,
		verbose = FALSE)
	expect_equal(bm$additions$ordinal_link, "cloglog")
	p = predict(bm, X)
	expect_equal(unname(rowSums(p)), rep(1, n), tolerance = 1e-10)
	truth = sapply(1 : 4, function(k) (1 - exp(-exp(cuts[k + 1] - f))) - (1 - exp(-exp(cuts[k] - f))))
	expect_lt(sqrt(mean((p - truth)^2)), 0.1)
	cutpoints = get_cutpoints(bm)
	expect_true(all(cutpoints[, 1] == 0 & cutpoints[, 3] > cutpoints[, 2]))
	#the latent mean grows with the level, as for the probit link
	latent = bart_machine_get_posterior(bm, X)$y_hat
	expect_gt(mean(latent[y == "d"]), mean(latent[y == "a"]))
	file = tempfile(fileext = ".rds")
	bart_machine_export(bm, file)
	expect_equal(predict(bart_machine_import(file), X[1 : 5, ]), p[1 : 5, ])
	model_file = tempfile(fileext = ".bart")
	bart_machine_save(bm, model_file)
	expect_equal(predict(bart_machine_load(model_file), X[1 : 5, ]), p[1 : 5, ])
	expect_error(build_bart_machine(X, f, ordinal_link = "cloglog", verbose = FALSE), "ordered factors")
	expect_error(build_bart_machine(X, y, ordinal_link = "logit", verbose = FALSE))
	expect_error(build_bart_machine(cbind(X, x3 = runif(n)), y, ordinal_link = "cloglog", linear_covariates = "x3", num_trees = 5, num_burn_in = 5,
		num_samples = 5, verbose = FALSE), "cloglog")
})

test_that("heteroskedastic BART follows the noise level", {
	set.seed(7)
	n = 600
	X = data.frame(x1 = runif(n), x2 = runif(n))
	s = 0.1 + X$x2
	y = 4 * X$x1 + rnorm(n, 0, s)
	bm = build_bart_machine(X, y, heteroskedastic = TRUE, num_variance_trees = 20, num_trees = 20, num_burn_in = 300, num_samples = 300,
		seed = 7, num_chains = 1, verbose = FALSE)
	new = data.frame(x1 = 0.5, x2 = c(0.05, 0.5, 0.95))
	sd_post = bart_machine_get_sd_posterior(bm, new)
	expect_equal(dim(sd_post$sd_posterior_samples), c(3L, 300L))
	expect_true(all(diff(sd_post$sd_hat) > 0))
	expect_lt(abs(sd_post$sd_hat[3] - 1.05), 0.4)
	pi = calc_prediction_intervals(bm, new)
	widths = pi[, 2] - pi[, 1]
	expect_gt(widths[3], 3 * widths[1])
	expect_error(bart_machine_get_sd_posterior(build_bart_machine(X, y, num_trees = 5, num_burn_in = 5, num_samples = 5, verbose = FALSE), new),
		"heteroskedastic")
})

test_that("models with additions do not depend on the number of cores", {
	d = additions_data(150)
	build = function() build_bart_machine(d$X, d$y, linear_covariates = "x1", random_intercepts = "g", heteroskedastic = TRUE,
		num_variance_trees = 5, num_trees = 10, num_burn_in = 20, num_samples = 40, seed = 8, num_chains = 2, verbose = FALSE)
	set_bart_machine_num_cores(1)
	a = build()
	set_bart_machine_num_cores(2)
	b = build()
	set_bart_machine_num_cores(1)
	expect_identical(a$fit$forest$value, b$fit$forest$value)
	expect_identical(a$fit$augmentation_draws, b$fit$augmentation_draws)
	expect_identical(a$fit$second_forest$value, b$fit$second_forest$value)
})

test_that("a model without additions still exports as version 1", {
	d = additions_data(60)
	bm = build_bart_machine(d$X[, 1 : 3], d$y, num_trees = 5, num_burn_in = 10, num_samples = 10, seed = 9, verbose = FALSE)
	file = tempfile(fileext = ".rds")
	bart_machine_export(bm, file)
	expect_equal(readRDS(file)$format_version, 1L)
	expect_null(readRDS(file)$additions)
})

test_that("ordinal and heteroskedastic models survive export and import", {
	set.seed(10)
	n = 200
	X = data.frame(x1 = runif(n), x2 = runif(n))
	y = cut(3 * X$x1 + rnorm(n), c(-Inf, 1, 2, Inf), labels = c("a", "b", "c"), ordered_result = TRUE)
	bm = build_bart_machine(X, y, num_trees = 10, num_burn_in = 50, num_samples = 50, seed = 10, verbose = FALSE)
	file = tempfile(fileext = ".rds")
	bart_machine_export(bm, file)
	expect_equal(predict(bart_machine_import(file), X[1 : 5, ]), predict(bm, X[1 : 5, ]))
	het = build_bart_machine(X, 3 * X$x1 + rnorm(n, 0, 0.1 + X$x2), heteroskedastic = TRUE, num_variance_trees = 5, num_trees = 10,
		num_burn_in = 50, num_samples = 50, seed = 11, verbose = FALSE)
	bart_machine_export(het, file)
	imported = bart_machine_import(file)
	expect_equal(bart_machine_get_sd_posterior(imported, X[1 : 5, ]), bart_machine_get_sd_posterior(het, X[1 : 5, ]))
})

test_that("Bayesian causal forests find the treatment effect", {
	set.seed(12)
	n = 400
	X = data.frame(x1 = runif(n), x2 = runif(n))
	pi = pnorm(X$x1 - 0.5)
	z = rbinom(n, 1, pi)
	tau = 1 + 2 * X$x2
	y = 3 * X$x1 + tau * z + rnorm(n, 0, 0.5)
	bcf = bart_machine_bcf(X, z, y, propensity = pi, num_trees = 50, num_effect_trees = 20, num_burn_in = 300, num_samples = 300, seed = 12,
		num_chains = 1, verbose = FALSE)
	expect_s3_class(bcf, "bartMachineBCF")
	expect_lt(abs(mean(bcf$ate_draws) - mean(tau)), 0.3)
	expect_gt(cor(bcf$cate, tau), 0.7)
	new = data.frame(x1 = 0.5, x2 = c(0.1, 0.9))
	e = bcf_effects(bcf, new, propensity = c(0.5, 0.5))
	expect_equal(dim(e$cate_draws), c(2L, 300L))
	expect_gt(e$cate[2], e$cate[1])
	expect_true(all(e$intervals[, 1] <= e$cate & e$cate <= e$intervals[, 2]))
	expect_error(bcf_effects(bcf, new), "propensity")
	expect_output(print(bcf), "ATE")
	expect_error(bart_machine_bcf(X, rep(1, n), y, verbose = FALSE), "both values")
})
