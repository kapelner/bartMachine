# check_causal_assumptions(): overlap, balance and the sensitivity to an unmeasured confounder

n_causal = 400
set.seed(50)
X_causal = data.frame(x1 = rnorm(n_causal), x2 = rnorm(n_causal), g = factor(sample(c("a", "b", "c"), n_causal, TRUE)), b = rbinom(n_causal, 1, 0.4))
z_causal = rbinom(n_causal, 1, pnorm(0.9 * X_causal$x1 + 0.5 * (X_causal$g == "b")))
y_causal = 2 * X_causal$x1 + X_causal$x2 + 1.5 * z_causal + rnorm(n_causal)
effect_of = function(X = X_causal, z = z_causal, y = y_causal, ...) bart_machine_causal(X, z, y, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1, ...)
model_causal = effect_of()
check_c = function(object, ...) check_causal_assumptions(object, ..., seed = 2, plot = FALSE)

test_that("weighting by the out-of-fold scores balances the covariates", {
	e = check_c(model_causal)
	expect_s3_class(e, "bartMachine_check")
	b = e$balance
	expect_equal(b$covariate, c("x1", "x2", "b", "g_a", "g_b", "g_c"))
	expect_gt(b$difference[1], 0.8)
	expect_lt(abs(b$weighted_difference[1]), 0.35)
	expect_true(is.na(b$variance_ratio[3]))
	#by hand
	p = e$propensity
	w = ifelse(z_causal == 1, 1 / p, 1 / (1 - p))
	expect_equal(e$weights, w)
	x1 = X_causal$x1
	pooled = sqrt((var(x1[z_causal == 1]) + var(x1[z_causal == 0])) / 2)
	expect_equal(b$difference[1], (mean(x1[z_causal == 1]) - mean(x1[z_causal == 0])) / pooled)
	expect_equal(b$weighted_difference[1], (weighted.mean(x1[z_causal == 1], w[z_causal == 1]) - weighted.mean(x1[z_causal == 0], w[z_causal == 0])) / pooled)
	o = e$overlap
	expect_equal(o$n, c(sum(z_causal), sum(1 - z_causal)))
	expect_equal(o$effective_n[1], sum(w[z_causal == 1])^2 / sum(w[z_causal == 1]^2))
	expect_equal(sum(o$flagged), model_causal$num_flagged)
	expect_equal(o$outside[1], sum(p[z_causal == 1] > max(p[z_causal == 0]) | p[z_causal == 1] < min(p[z_causal == 0])))
	expect_identical(check_c(model_causal)$balance, b)
	#no confounding: balanced from the start
	random = check_c(effect_of(z = rep(0 : 1, n_causal / 2)))
	expect_true(all(abs(random$balance$difference) < 0.3))
	#the treated keep the weight 1 for the ATT
	expect_true(all(check_c(model_causal, estimand = "ATT")$weights[z_causal == 1] == 1))
})

test_that("the benchmarks are the coefficients of linear regressions, and their product is the bias of leaving a covariate out", {
	e = check_c(model_causal, propensity = "model")
	expect_equal(e$propensity, as.numeric(model_causal$propensity))
	m = e$benchmarks
	full = lm(y_causal ~ z_causal + x1 + x2 + b + g, X_causal)
	expect_equal(m$effect[1], unname(coef(full)["x1"]) * sd(X_causal$x1) / sd(y_causal), tolerance = 1e-8)
	expect_equal(m$difference[1], unname(coef(lm(x1 ~ z_causal + x2 + b + g, X_causal))["z_causal"]) / sd(X_causal$x1), tolerance = 1e-8)
	without = lm(y_causal ~ z_causal + x2 + b + g, X_causal)
	expect_equal(m$bias[1], unname(coef(without)["z_causal"] - coef(full)["z_causal"]), tolerance = 1e-8)
	#a level of a factor, against all others
	level = as.numeric(X_causal$g == "b")
	expect_equal(m$difference[5], unname(coef(lm(level ~ z_causal + x1 + x2 + b, X_causal))["z_causal"]) / sd(level), tolerance = 1e-8)
})

test_that("the sensitivity table gives the bias that explains the effect away, and it is right for a hidden confounder", {
	s = check_c(model_causal)$sensitivity
	expect_equal(s$estimate, model_causal$estimates$estimate)
	expect_equal(s$bias_estimate, s$estimate)
	expect_equal(s$bias_interval, s$lower) #a clearly positive effect
	expect_equal(s$strength_estimate^2 * sd(y_causal), abs(s$estimate))
	none = check_c(effect_of(y = 2 * X_causal$x1 + rnorm(n_causal, 0, 3)))$sensitivity
	expect_equal(none$bias_interval[1], 0)
	#x1 is left out: subtracting gamma delta recovers the effect of 1.5
	hidden = effect_of(X_causal[c("x2", "g", "b")])
	gamma = 2
	delta = unname(coef(lm(x1 ~ z_causal + x2 + b + g, X_causal))["z_causal"])
	expect_gt(hidden$estimates$estimate[1], 2.5)
	expect_equal(hidden$estimates$estimate[1] - gamma * delta, 1.5, tolerance = 0.25)
})

test_that("given scores, binary responses, causal forests and models without scores are checked", {
	p = pnorm(0.9 * X_causal$x1 + 0.5 * (X_causal$g == "b"))
	given = check_c(effect_of(propensity = p))
	expect_equal(given$propensity, p)
	expect_output(print(given), "as given to the model")
	expect_equal(check_c(model_causal, propensity = p)$balance, given$balance)
	binary = check_c(effect_of(y = y_causal > 1))
	expect_equal(nrow(binary$sensitivity), 3)
	bcf = check_c(effect_of(method = "bcf"))
	expect_equal(bcf$balance$difference, check_c(model_causal)$balance$difference)
	expect_error(check_c(effect_of(propensity = FALSE), propensity = "model"), "propensity = FALSE")
	expect_length(check_c(effect_of(propensity = FALSE), k_folds = 2)$propensity, n_causal)
	X_missing = X_causal
	X_missing$x2[1 : 20] = NA
	holes = check_c(effect_of(X_missing, use_missing_data = TRUE), k_folds = 2)
	expect_equal(holes$balance$mean_treated[2], mean(X_missing$x2[z_causal == 1], na.rm = TRUE))
	with_plot_device(check_causal_assumptions(model_causal, seed = 1, k_folds = 2))
	expect_error(check_c(model_causal, propensity = rep(1, n_causal)), "above 0 and below 1")
	expect_error(check_c(model_causal, propensity = "scores"), "propensity must be")
	file = tempfile()
	bart_machine_save(model_causal, file)
	expect_error(check_c(bart_machine_load(file)), "training data")
})
