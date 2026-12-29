# check_survival_predictions(): the concordance index, the Brier score and survival by risk group

n_surv = 250
set.seed(40)
X_surv = data.frame(x1 = runif(n_surv), x2 = runif(n_surv), g = sample(c("a", "b"), n_surv, TRUE), stringsAsFactors = FALSE)
event_surv = rexp(n_surv, exp(2.5 * X_surv$x1 - 1))
censoring_surv = rexp(n_surv, 0.3)
time_surv = ceiling(3 * pmin(event_surv, censoring_surv)) / 3
had_surv = as.integer(event_surv <= censoring_surv)
fit_surv = function(X = X_surv, ...) bart_machine_survival(X, time_surv, had_surv, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1, ...)
model_surv = fit_surv()
check_surv = function(fit, ...) check_survival_predictions(fit, ..., seed = 2, plot = FALSE)
measure = function(e, name) e$summary$estimate[e$summary$measure == name]

test_that("a survival model with a useful covariate discriminates, beats Kaplan-Meier and is calibrated out of fold", {
	e = check_surv(model_surv)
	expect_s3_class(e, "bartMachine_check")
	expect_gt(measure(e, "concordance"), 0.6)
	expect_lt(measure(e, "integrated_brier"), measure(e, "integrated_brier_km"))
	expect_equal(e$risk_groups$observed[4], sum(had_surv))
	expect_equal(sum(e$risk_groups$expected[1 : 3]), e$risk_groups$expected[4])
	expect_true(all(e$risk_groups$p_value > 0.001))
	expect_equal(sort(unique(e$folds)), 1 : 5)
	expect_equal(dim(e$survival), c(n_surv, nrow(e$brier)))
	expect_true(all(diff(t(e$survival)) <= 1e-12))
	#the first group has the highest risk
	last = e$curves[e$curves$time == max(e$curves$time), ]
	expect_true(all(diff(last$predicted) > 0))
	expect_identical(check_surv(model_surv)$summary, e$summary)
	expect_output(print(e), "risk groups")
	#a covariate that says nothing does not discriminate
	noise = check_surv(fit_surv(X_surv["x2"]))
	expect_lt(abs(measure(noise, "concordance") - 0.5), 0.1)
	expect_lt(measure(noise, "scaled_brier"), 0.05)
})

test_that("the measures of new data are those of the survival package", {
	skip_if_not_installed("survival")
	at = model_surv$times[c(1, 3, 6, 9)]
	e = check_surv(model_surv, new_data = X_surv, new_time = time_surv, new_event = had_surv == 1, times = at, num_groups = 2)
	expect_null(e$folds)
	S = unname(predict(model_surv, X_surv)$survival[, c(1, 3, 6, 9)])
	expect_equal(e$survival, S)
	area = as.vector((cbind(1, S[, -4]) + S) %*% diff(c(0, at))) / 2
	reference = survival::concordance(survival::Surv(time_surv, had_surv) ~ area)
	expect_equal(measure(e, "concordance"), unname(reference$concordance), tolerance = 1e-12)
	expect_equal(e$summary$upper[1] - e$summary$estimate[1], qnorm(0.975) * sqrt(reference$var), tolerance = 0.03) #the infinitesimal jackknife
	#the Kaplan-Meier estimate of the group with the highest risk
	high = area <= sort(area)[n_surv / 2]
	km = summary(survival::survfit(survival::Surv(time_surv[high], had_surv[high]) ~ 1, conf.type = "log-log"), times = at, extend = TRUE)
	first = e$curves[e$curves$group == levels(e$curves$group)[1], ]
	expect_equal(first$observed, km$surv, tolerance = 1e-10)
	expect_equal(first$lower, km$lower, tolerance = 1e-8)
	expect_equal(first$at_risk, km$n.risk)
	expect_equal(first$predicted, colMeans(S[high, ]), tolerance = 1e-10)
	#the Brier score, by a proportional hazards model that survival::brier() can score: its predictions in place of ours
	subjects = data.frame(time = time_surv, status = had_surv, x1 = X_surv$x1)
	cox = do.call(survival::coxph, list(survival::Surv(time, status) ~ x1, data = subjects, ties = "breslow")) #the data in the call, where brier() looks for them
	b = survival::brier(cox, times = at)
	curves = t(summary(survival::survfit(cox, newdata = subjects), times = at, extend = TRUE)$surv)
	ours = bartMachine:::bart_survival_checks_cpp(curves, at, time_surv, had_surv, rep(1, n_surv), rep(1, n_surv), 2L, 0.95)$brier
	expect_equal(ours$brier, unname(b$brier), tolerance = 1e-8)
	expect_equal(ours$scaled_brier, unname(b$rsquared), tolerance = 1e-8)
})

test_that("predictions for another population are not calibrated", {
	set.seed(41)
	later = ceiling(3 * rexp(n_surv, exp(2.5 * X_surv$x1 - 1) / 3)) / 3
	e = check_surv(model_surv, new_data = X_surv, new_time = later, new_event = rep(1, n_surv))
	expect_lt(e$risk_groups$statistic[4], -4) #fewer events than expected
})

test_that("a coarse grid stays that of the model in every fold, and accelerated failure time models are checked", {
	e = check_surv(fit_surv(num_time_points = 6), k_folds = 3)
	expect_true(all(e$brier$time %in% fit_surv(num_time_points = 6)$times))
	expect_gt(measure(e, "concordance"), 0.6)
	set.seed(42)
	event = exp(1 - 2 * X_surv$x1 + rnorm(n_surv, 0, 0.5))
	limit = exp(rnorm(n_surv, 1, 1))
	aft = bartMachine(X_surv, log(pmin(event, limit)), censored = event > limit, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1, verbose = FALSE)
	e = check_surv(aft)
	expect_gt(measure(e, "concordance"), 0.6)
	expect_true(all(e$risk_groups$p_value > 0.001))
	expect_equal(e$risk_groups$observed[4], sum(event <= limit))
})

test_that("check_survival_predictions() draws and says what it needs", {
	with_plot_device(check_survival_predictions(model_surv, k_folds = 2, seed = 1))
	expect_equal(nrow(check_surv(model_surv, k_folds = 2, num_groups = 1)$risk_groups), 1)
	expect_error(check_surv(model_surv, new_data = X_surv), "together")
	expect_error(check_surv(model_surv, new_data = X_surv, new_time = time_surv, new_event = rep(0, n_surv)), "no events")
	expect_error(check_surv(model_surv, times = c(3, 1)), "sorted")
	expect_error(check_surv(bartMachine(X_surv, time_surv, num_trees = 5, num_burn_in = 5, num_samples = 10, verbose = FALSE)), "censored")
	risks = bart_machine_competing_risks(X_surv, time_surv, had_surv * (1 + (X_surv$x2 > 0.5)), num_trees = 5, num_burn_in = 5, num_samples = 10, num_chains = 1)
	expect_error(check_surv(risks), "competing risks")
	expect_error(check_calibration(model_surv), "check_survival_predictions")
})
