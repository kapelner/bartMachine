# bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent(): person-time expansions fitted in the engine
# (bart_wrappers.h; study: calibration/study_wrappers.R)
set.seed(41)
n_surv = 120
X_surv = data.frame(x1 = runif(n_surv), x2 = rbinom(n_surv, 1, 0.5))
true_time = rexp(n_surv, rate = 0.2 * exp(1.5 * X_surv$x2))
censor_time = runif(n_surv, 2, 10)
time_surv = round(pmin(true_time, censor_time), 1) + 0.1
event_surv = as.integer(true_time <= censor_time)
surv_fit = function(...) bart_machine_survival(X_surv, time_surv, event_surv, num_time_points = 8, num_trees = 20, num_burn_in = 100,
	num_samples = 200, seed = 7, ...)
engine_draws = function(model, x) bartMachine:::bart_posterior_cpp(model$forest, as.matrix(x), 1L)

test_that("the person-time records: one per subject and grid time at risk, the event at the last", {
	fit = surv_fit()
	K = length(fit$times)
	expect_identical(K, 8L)
	expect_identical(fit$times, unique(quantile(time_surv, (1:8) / 8, type = 1, names = FALSE)))
	pt = fit$person_time
	position = findInterval(time_surv, fit$times, left.open = TRUE) + 1L
	expect_identical(nrow(pt), sum(position))
	expect_identical(as.integer(table(factor(pt$subject, levels = seq_len(n_surv)))), position)
	last = pt[!duplicated(pt$subject, fromLast = TRUE), ]
	expect_identical(last$y, event_surv)
	expect_identical(fit$models[[1]]$forest$p, 3L) #x1, x2, time
	all_times = bart_machine_survival(X_surv[1:30, ], time_surv[1:30], event_surv[1:30], num_trees = 5, num_burn_in = 10, num_samples = 20, seed = 1)
	expect_identical(all_times$times, sort(unique(time_surv[1:30])))
})

test_that("survival curves, medians and RMST agree with the posterior draws of the hazards", {
	fit = surv_fit()
	K = length(fit$times)
	new = X_surv[1:3, ]
	pred = predict(fit, new, keep_draws = TRUE)
	expect_identical(dim(pred$survival), c(3L, K))
	x = cbind(as.matrix(new[rep(1:3, each = K), ]), time = rep(fit$times, 3))
	h = engine_draws(fit$models[[1]], x)
	S = apply(1 - h[1:K, ], 2, cumprod) #first row, K x G
	expect_equal(unname(pred$survival[1, ]), rowMeans(S))
	expect_equal(unname(pred$survival_lower[1, ]), unname(apply(S, 1, quantile, 0.025)))
	widths = diff(c(0, fit$times))
	expect_equal(pred$rmst_draws[1, ], colSums(rbind(1, S[-K, ]) * widths))
	expect_equal(pred$rmst$estimate[1], mean(colSums(rbind(1, S[-K, ]) * widths)))
	medians = apply(S, 2, function(s) if (any(s <= 0.5)) fit$times[which(s <= 0.5)[1]] else Inf)
	expect_identical(pred$median_draws[1, ], medians)
	expect_identical(pred$median_survival$estimate[1], unname(quantile(medians, 0.5, type = 1)))
	expect_true(all(diff(t(pred$survival)) <= 0))
	expect_equal(predict(fit, new, rmst_horizon = fit$times[3], keep_draws = TRUE)$rmst_draws[1, ], colSums(rbind(1, S[1:2, ]) * widths[1:3]))
	by_group = predict(fit, data.frame(x1 = 0.5, x2 = c(0, 1)))
	expect_gt(by_group$rmst$estimate[1], by_group$rmst$estimate[2]) #x2 = 1 has the higher hazard
	expect_identical(nrow(predict(fit)$rmst), as.integer(n_surv))
	expect_output(print(fit), "person-time records")
})

test_that("hazard ratios: the ratio of the average hazards", {
	fit = surv_fit()
	hr = bart_machine_hazard_ratio(fit, transform(X_surv, x2 = 1), transform(X_surv, x2 = 0))
	expect_identical(nrow(hr), length(fit$times) + 1L)
	expect_identical(hr$time[nrow(hr)], "average")
	expect_gt(hr$estimate[nrow(hr)], 1) #the true ratio is exp(1.5) = 4.5
	same = bart_machine_hazard_ratio(fit, X_surv, X_surv)
	expect_equal(same$estimate, rep(1, nrow(same)))
})

test_that("competing risks: a model per event type, cumulative incidences that add up with survival to 1", {
	cause = ifelse(event_surv == 1, ifelse(X_surv$x1 > 0.5, 1L, 2L), 0L)
	fit = bart_machine_competing_risks(X_surv, time_surv, cause, num_time_points = 8, num_trees = 20, num_burn_in = 100, num_samples = 200, seed = 7)
	expect_length(fit$models, 2L)
	pred = predict(fit, X_surv[1:4, ])
	expect_identical(dim(pred$incidence), c(4L, length(fit$times), 2L))
	expect_equal(pred$survival + pred$incidence[, , 1] + pred$incidence[, , 2], matrix(1, 4, length(fit$times)), ignore_attr = TRUE)
	high = predict(fit, data.frame(x1 = c(0.9, 0.1), x2 = 0))
	expect_gt(high$incidence[1, length(fit$times), 1], high$incidence[2, length(fit$times), 1]) #cause 1 where x1 > 0.5
	expect_identical(sort(unique(pred$average_incidence$event)), 1:2)
	expect_error(bart_machine_competing_risks(X_surv, time_surv, event_surv), "two types")
	expect_error(bart_machine_competing_risks(X_surv, time_surv, event_surv * 2L, num_samples = 10, num_burn_in = 5), "every event code")
})

#num_time_points came before ... once, so that R completed nu, an argument of the fits, to it
small_surv = list(num_trees = 5, num_burn_in = 10, num_samples = 20, seed = 1)
cause_surv = ifelse(event_surv == 1, 1L + (X_surv$x1 > 0.5), 0L)
events_surv = lapply(time_surv, function(t) if (t > 2) c(1, 2) else numeric(0))
small_fits = list(
	bart_machine_survival = function(...) do.call(bart_machine_survival, c(list(X_surv, time_surv, event_surv, ...), small_surv)),
	bart_machine_competing_risks = function(...) do.call(bart_machine_competing_risks, c(list(X_surv, time_surv, cause_surv, ...), small_surv)),
	bart_machine_recurrent = function(...) do.call(bart_machine_recurrent, c(list(X_surv, events_surv, time_surv, ...), small_surv)))
for (f in names(small_fits)){
	fit = small_fits[[f]]
	test_that(paste0(f, "(): nu is the prior's, not the number of time points"), {
		default = fit()
		with_nu = fit(nu = 10)
		expect_gt(length(default$times), 10)
		expect_identical(with_nu$times, default$times)
		expect_identical(default$settings$nu, 3)
		expect_identical(with_nu$settings$nu, 10)
		expect_identical(with_nu$models, default$models) #probit models have no noise variance, so its prior changes nothing
		both = fit(nu = 10, num_time_points = 6)
		expect_length(both$times, 6)
		expect_identical(both$settings$nu, 10)
	})
	test_that(paste0(f, "(): num_time_points by position is an error"), {
		expect_error(fit(6), "conf_level")
		expect_error(fit(6, 0.9), "must be named")
		expect_error(fit(0.9, 6), "must be named")
	})
}

test_that("the settings of the models hand nu to the engine", {
	expect_identical(bartMachine:::wrapper_settings(list(nu = 10), X_surv, "time")$options$nu, 10)
})

test_that("no function that passes ... on to the fits has an argument before ... that a name of bartMachine() would be completed to", {
	#the exported functions whose ... goes to a fit
	passes_on = c("bartMachineCV", "build_bart_machine_cv", "k_fold_cv", "linearity_test", "bart_machine_causal", "bart_machine_survival",
		"bart_machine_competing_risks", "bart_machine_recurrent", "bart_machine_hurdle")
	fit_arguments = setdiff(names(formals(bartMachine)), "...")
	for (f in passes_on){
		arguments = names(formals(getExportedValue("bartMachine", f)))
		before_dots = arguments[seq_len(match("...", arguments) - 1L)]
		passed = setdiff(fit_arguments, arguments) #a full name of one of the function's own arguments is matched first
		taken = before_dots[vapply(before_dots, function(a) any(startsWith(a, passed)), NA)]
		expect_identical(taken, character(0), info = f)
	}
})

test_that("survival input errors", {
	expect_error(bart_machine_survival(X_surv, -time_surv, event_surv), "time")
	expect_error(bart_machine_survival(X_surv, time_surv, event_surv + 1L), "event")
	expect_error(bart_machine_survival(cbind(X_surv, time = 1), time_surv, event_surv, num_samples = 10, num_burn_in = 5), "time")
	expect_error(bart_machine_survival(X_surv, time_surv[-1], event_surv), "time")
	expect_error(bart_machine_survival(transform(X_surv, x1 = NA), time_surv, event_surv), "missing")
})

test_that("recurrent events: records with the history, intensities and expected numbers of events", {
	set.seed(43)
	n = 80
	X = data.frame(x = runif(n))
	end_time = sample(20:40, n, replace = TRUE)
	event_times = lapply(seq_len(n), function(i) which(runif(end_time[i]) < pnorm(-2 + 1.5 * X$x[i])))
	fit = bart_machine_recurrent(X, event_times, end_time, num_trees = 20, num_burn_in = 100, num_samples = 200, seed = 3)
	expect_s3_class(fit, "bartMachineRecurrent")
	expect_identical(fit$models[[1]]$forest$p, 4L) #x, time, num_previous, time_since
	pt = fit$person_time
	first = pt$subject == 1
	expect_identical(pt$num_previous[first], c(0L, head(cumsum(pt$y[first]), -1)))
	expect_identical(sum(pt$y), sum(lengths(event_times)))
	pred = predict(fit)
	expect_identical(nrow(pred$records), nrow(pt))
	expect_identical(nrow(pred$expected_events), as.integer(n))
	last = !duplicated(pred$records$subject, fromLast = TRUE)
	expect_equal(pred$records$cumulative[last], pred$expected_events$estimate)
	expect_equal(pred$records$cumulative[first], cumsum(pred$records$intensity[first]))
	expect_gt(cor(pred$expected_events$estimate, X$x), 0.3) #more events where x is high
	expect_output(print(fit), "recurrent events")
	expect_error(bart_machine_recurrent(X, lapply(event_times, function(e) e + 100), end_time, num_samples = 10, num_burn_in = 5), "event times")
	expect_error(bart_machine_hazard_ratio(fit, X, X), "survival")
})
