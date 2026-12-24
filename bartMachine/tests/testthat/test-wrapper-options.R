# cov_prior_vec, interaction_constraints, use_missing_data and missing_indicators in the models built on the fits (bart_wrappers.h,
# WrapperOptions): each model checked against the bartMachine() fit of the same data with the same settings and seed
set.seed(61)
n_wo = 100
X_wo = data.frame(x1 = runif(n_wo), x2 = runif(n_wo))
X_wo_na = X_wo
X_wo_na$x1[seq(1, n_wo, by = 7)] = NA
small_wo = list(num_trees = 15, num_burn_in = 60, num_samples = 120, num_chains = 2L)
direct_wo = function(X, y, ...) do.call(bartMachine, c(list(X = X, y = y), small_wo, list(run_in_sample = FALSE, verbose = FALSE, ...)))
wrap_wo = function(f, ...) do.call(f, c(list(...), small_wo))
expect_same_model = function(wrapper_model, bart_machine){
	for (part in c("tree_start", "split_attribute", "value", "missing_right")){
		expect_identical(wrapper_model$forest[[part]], bart_machine$fit$forest[[part]])
	}
	expect_identical(wrapper_model$kept_sigsqs, bart_machine$fit$kept_sigsqs)
}

test_that("survival: weights and constraints extend to time, which joins every group, as a bartMachine fit of the person-time records", {
	time = round(rexp(n_wo, 0.3 * exp(X_wo$x2)), 1) + 0.1
	event = rbinom(n_wo, 1, 0.7)
	fit = wrap_wo(bart_machine_survival, X = X_wo, time = time, event = event, num_time_points = 6, seed = 7,
		cov_prior_vec = c(1, 0.5), interaction_constraints = list("x1", 2))
	pt = fit$person_time
	records = data.frame(X_wo[pt$subject, ], time = fit$times[pt$time_position], row.names = NULL)
	bm = direct_wo(records, factor(pt$y, levels = c(1, 0)), seed = 7, cov_prior_vec = c(1, 0.5, 1),
		interaction_constraints = list(c("x1", "time"), c("x2", "time")))
	expect_same_model(fit$models[[1]], bm)
	#the added column's weight can be given too, and a group can name it
	named = wrap_wo(bart_machine_survival, X = X_wo, time = time, event = event, num_time_points = 6, seed = 7,
		cov_prior_vec = c(1, 0.5, 2), interaction_constraints = list(c("x1", "time"), "x2"))
	bm_named = direct_wo(records, factor(pt$y, levels = c(1, 0)), seed = 7, cov_prior_vec = c(1, 0.5, 2),
		interaction_constraints = list(c("x1", "time"), "x2"))
	expect_same_model(named$models[[1]], bm_named)
	expect_identical(fit$settings$interaction_constraints, list("x1", 2))
	#competing risks take them in every model
	cause = ifelse(event == 1, ifelse(X_wo$x1 > 0.5, 1L, 2L), 0L)
	risks = wrap_wo(bart_machine_competing_risks, X = X_wo, time = time, event = cause, num_time_points = 6, seed = 7,
		interaction_constraints = list("x1", "x2"))
	expect_same_model(risks$models[[1]], direct_wo(records, factor(risks$person_time$y == 1, levels = c(TRUE, FALSE)), seed = 7,
		interaction_constraints = list(c("x1", "time"), c("x2", "time"))))
	expect_length(risks$models, 2L)
})

test_that("recurrent events: the three added columns join every group", {
	end_time = sample(10:20, n_wo, replace = TRUE)
	event_times = lapply(seq_len(n_wo), function(i) which(runif(end_time[i]) < pnorm(-1.5 + X_wo$x1[i])))
	fit = wrap_wo(bart_machine_recurrent, X = X_wo, event_times = event_times, end_time = end_time, seed = 3,
		interaction_constraints = list("x1"), cov_prior_vec = c(2, 1))
	pt = fit$person_time
	records = data.frame(X_wo[pt$subject, ], time = fit$times[pt$time_position], num_previous = pt$num_previous,
		time_since = pt$time_since, row.names = NULL)
	bm = direct_wo(records, factor(pt$y, levels = c(1, 0)), seed = 3, cov_prior_vec = c(2, 1, 1, 1, 1),
		interaction_constraints = list(c("x1", "time", "num_previous", "time_since")))
	expect_same_model(fit$models[[1]], bm)
})

test_that("causal effects: the response model takes treatment and propensity_score, the propensity model the covariates only", {
	z = rbinom(n_wo, 1, pnorm(X_wo$x1 - 0.5))
	y = X_wo$x1 + z * (1 + X_wo$x2) + rnorm(n_wo, sd = 0.3)
	#sparse = FALSE is the default of the causal model
	#treatment in a group of its own and everything else in another: a response additive in the treatment, so the same effect for all
	fit = wrap_wo(bart_machine_causal, X = X_wo, treatment = z, y = y, seed = 5, interaction_constraints = list(c("x1", "x2", "propensity_score"), "treatment"))
	design = data.frame(X_wo, treatment = z, propensity_score = fit$propensity)
	bm = direct_wo(design, y, seed = 5, sparse = FALSE, interaction_constraints = list(c("x1", "x2", "propensity_score"), "treatment"))
	expect_same_model(fit$outcome_model, bm)
	expect_equal(apply(fit$cate_draws, 2, sd), rep(0, ncol(fit$cate_draws)), tolerance = 1e-10)
	#by default the treatment joins every group, so the effects can vary
	free = wrap_wo(bart_machine_causal, X = X_wo, treatment = z, y = y, seed = 5, interaction_constraints = list("x1", "x2"), cov_prior_vec = c(1, 3))
	expect_same_model(free$outcome_model, direct_wo(data.frame(X_wo, treatment = z, propensity_score = free$propensity), y, seed = 5, sparse = FALSE,
		interaction_constraints = list(c("x1", "treatment", "propensity_score"), c("x2", "treatment", "propensity_score")), cov_prior_vec = c(1, 3, 1, 1)))
	expect_gt(max(apply(free$cate_draws, 2, sd)), 0)
	#without the propensity score there is one added column
	none = wrap_wo(bart_machine_causal, X = X_wo, treatment = z, y = y, propensity = FALSE, seed = 5, cov_prior_vec = c(1, 3, 0.5))
	expect_same_model(none$outcome_model, direct_wo(data.frame(X_wo, treatment = z), y, seed = 5, sparse = FALSE, cov_prior_vec = c(1, 3, 0.5)))
	expect_error(wrap_wo(bart_machine_causal, X = X_wo, treatment = z, y = y, propensity = FALSE, interaction_constraints = list(c("x1", "propensity_score"))),
		"propensity_score")
})

test_that("missing covariate values: the models, the propensity model and the records carry them, and predictions accept them", {
	z = rbinom(n_wo, 1, 0.5)
	y = X_wo$x2 + z + rnorm(n_wo, sd = 0.3)
	expect_error(bart_machine_causal(X_wo_na, z, y), "use_missing_data")
	fit = wrap_wo(bart_machine_causal, X = X_wo_na, treatment = z, y = y, propensity = FALSE, seed = 5, use_missing_data = TRUE)
	bm = direct_wo(data.frame(X_wo_na, treatment = z), y, seed = 5, sparse = FALSE, use_missing_data = TRUE)
	expect_same_model(fit$outcome_model, bm)
	with_score = wrap_wo(bart_machine_causal, X = X_wo_na, treatment = z, y = y, seed = 5, use_missing_data = TRUE, missing_indicators = TRUE)
	expect_identical(with_score$features, c("x1", "x2", "M_x1"))
	expect_false(anyNA(with_score$propensity))
	expect_false(anyNA(with_score$cate$estimate))
	expect_equal(predict(with_score, X_wo_na[1:10, ])$cate$estimate, with_score$cate$estimate[1:10])
	#hurdle: the part of zeros is the classification of y > 0 with the missingness indicator
	y_h = ifelse(runif(n_wo) < X_wo$x2, exp(X_wo$x2 + rnorm(n_wo, sd = 0.3)), 0)
	hurdle = wrap_wo(bart_machine_hurdle, X = X_wo_na, y = y_h, seed = 9, use_missing_data = TRUE, missing_indicators = TRUE)
	expect_same_model(hurdle$zero_model, direct_wo(X_wo_na, factor(y_h > 0, levels = c(TRUE, FALSE)), seed = 9, use_missing_data = TRUE,
		missing_indicators = TRUE))
	expect_identical(hurdle$features, c("x1", "x2", "M_x1"))
	p = predict(hurdle, X_wo_na[1:7, ])$summary
	expect_false(anyNA(p$y_hat))
	draws = bartMachine:::bart_posterior_cpp(hurdle$zero_model$forest, cbind(as.matrix(X_wo_na[1:7, ]), M_x1 = is.na(X_wo_na$x1[1:7])), 1L)
	expect_equal(p$prob_zero, 1 - rowMeans(draws))
	#survival with missing values: the records repeat them
	time = round(rexp(n_wo, 0.3), 1) + 0.1
	event = rbinom(n_wo, 1, 0.7)
	surv = wrap_wo(bart_machine_survival, X = X_wo_na, time = time, event = event, num_time_points = 5, seed = 7, use_missing_data = TRUE)
	pt = surv$person_time
	records = data.frame(X_wo_na[pt$subject, ], time = surv$times[pt$time_position], row.names = NULL)
	expect_same_model(surv$models[[1]], direct_wo(records, factor(pt$y, levels = c(1, 0)), seed = 7, use_missing_data = TRUE))
	expect_false(anyNA(predict(surv, X_wo_na[1:5, ])$survival))
	#a model fitted without missing values does not predict at them
	complete = wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, seed = 9)
	expect_error(predict(complete, X_wo_na[1:3, ]), "use_missing_data")
})

test_that("errors in the new arguments", {
	y_h = ifelse(runif(n_wo) < 0.5, exp(rnorm(n_wo)), 0)
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, cov_prior_vec = c(1, 2, 3)), "cov_prior_vec")
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, cov_prior_vec = c(1, -2)), "cov_prior_vec")
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, interaction_constraints = list("x3")), "x3")
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, interaction_constraints = list(3)), "numbers among 1, ..., 2")
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, interaction_constraints = "x1"), "list")
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, interaction_constraints = list(character())), "empty")
	expect_error(wrap_wo(bart_machine_hurdle, X = X_wo, y = y_h, use_missing_data = NA), "use_missing_data")
})
