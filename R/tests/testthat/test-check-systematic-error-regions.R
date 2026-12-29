# check_systematic_error_regions(): regions of systematic held-out error, and check_extrapolation(): rows far from the training data

n_reg = 400
set.seed(60)
X_reg = data.frame(x1 = runif(n_reg), x2 = runif(n_reg), x3 = runif(n_reg), g = factor(sample(c("a", "b"), n_reg, TRUE)))
fit_reg = function(X, y, ...) bartMachine(X, y, num_trees = 20, num_burn_in = 100, num_samples = 200, num_chains = 1, seed = 1, verbose = FALSE, ...)
regions_of = function(fit, ...) check_systematic_error_regions(fit, ..., seed = 4, plot = FALSE)
y_reg = 2 * X_reg$x1 + rnorm(n_reg)
right_reg = fit_reg(X_reg, y_reg)

test_that("a right model has no region of systematic error, and new data that break it do", {
	t = regions_of(right_reg)
	expect_gt(min(t$p_value), 0.02)
	expect_equal(sum(t$n), n_reg)
	expect_true(all(t$n >= 20))
	e = attr(t, "errors")
	at = attr(t, "region_of_record")
	expect_equal(t$mean_error, as.vector(tapply(e, at, mean)))
	expect_equal(t$statistic, as.vector(tapply(e, at, function(v) mean(v) / (sd(v) / sqrt(length(v))))))
	expect_equal(t$share_of_mse, t$n * t$mean_error^2 / sum(e^2))
	expect_identical(regions_of(right_reg), t)

	corner = X_reg$x2 > 0.7 & X_reg$g == "b"
	t = regions_of(right_reg, new_data = X_reg, new_y = 2 * X_reg$x1 + 3 * corner + rnorm(n_reg))
	expect_equal(t$p_value[1], 1 / 200)
	expect_match(t$region[1], "x2 > 0\\.[67]")
	expect_match(t$region[1], "g_b = 1|g_a = 0")
	expect_equal(t$mean_error[1], 3, tolerance = 0.25)
	expect_null(attr(t, "folds"))
	#an error that is the same everywhere is systematic too, whatever the regions
	expect_equal(regions_of(right_reg, new_data = X_reg, new_y = 2 * X_reg$x1 + 1 + rnorm(n_reg))$p_value[1], 1 / 200)
	#noise that grows with x2 is not
	expect_gt(min(regions_of(right_reg, new_data = X_reg, new_y = predict(right_reg, X_reg, verbose = FALSE) + rnorm(n_reg) * (0.1 + 3 * X_reg$x2))$p_value), 0.02)
})

test_that("the first split is that of rpart", {
	skip_if_not_installed("rpart")
	t = regions_of(right_reg, new_data = X_reg, new_y = y_reg + 2 * (X_reg$x3 > 0.4), max_depth = 1, min_size = 20)
	e = attr(t, "errors")
	tree = rpart::rpart(e ~ x1 + x2 + x3 + g, cbind(X_reg, e = e), control = rpart::rpart.control(maxdepth = 1, minbucket = 20, minsplit = 40, cp = 0, xval = 0))
	expect_equal(sort(t$n), sort(tree$frame$n[tree$frame$var == "<leaf>"]))
	expect_equal(sort(t$mean_error), sort(tree$frame$yval[tree$frame$var == "<leaf>"]))
	expect_match(t$region[1], as.character(signif(tree$splits[1, "index"], 4)), fixed = TRUE)
})

test_that("a predictor that the model lacks, classes, logarithms, counts and hurdle models", {
	label = factor(ifelse(X_reg$x1 + rnorm(n_reg, 0, 0.3) > 0.5, "yes", "no"), levels = c("yes", "no"))
	fit = fit_reg(X_reg, label)
	expect_gt(min(regions_of(fit)$p_value), 0.02)
	flipped = factor(ifelse(X_reg$x2 > 0.5, "yes", as.character(label)), levels = c("yes", "no"))
	t = regions_of(fit, new_data = X_reg, new_y = flipped)
	expect_equal(t$p_value[1], 1 / 200)
	expect_gt(t$mean_error[1], 0) #"yes" is more frequent than predicted
	in_logs = regions_of(fit_reg(X_reg, exp(y_reg), response_transform = "log"))
	expect_lt(sd(attr(in_logs, "errors")), 1.5) #on the scale of log(y)
	counts = rpois(n_reg, exp(X_reg$x1))
	count = bart_machine_count(X_reg, counts, num_trees = 20, num_burn_in = 100, num_samples = 100, num_chains = 1, seed = 1)
	expect_gt(min(regions_of(count, k_folds = 2)$p_value), 0.005)
	expect_equal(regions_of(count, new_data = X_reg, new_y = counts * (1 + 3 * (X_reg$x3 > 0.5)))$p_value[1], 1 / 200)
	hurdle = bart_machine_hurdle(X_reg, ifelse(counts == 0, 0, exp(y_reg / 4)), num_trees = 20, num_burn_in = 100, num_samples = 100, num_chains = 1, seed = 1)
	expect_equal(sum(regions_of(hurdle, k_folds = 2)$n), n_reg)
	#linear covariates are looked at too, and missing values have a side
	X_missing = X_reg
	X_missing$x2[X_reg$x3 > 0.6] = NA
	fit = fit_reg(X_missing, y_reg, use_missing_data = TRUE, linear_covariates = "x1")
	t = regions_of(fit, new_data = X_missing, new_y = y_reg + 4 * is.na(X_missing$x2) + 4 * (X_reg$x1 > 0.7), max_depth = 3)
	expect_true(any(grepl("missing", t$region)))
	expect_true(any(grepl("x1 >", t$region)))
})

test_that("a variable that the model was not given is found with search_in only", {
	set.seed(62)
	y = 2 * X_reg$x1 + 3 * (X_reg$x3 > 0.6) + rnorm(n_reg)
	without = fit_reg(X_reg[c("x1", "x2")], y)
	expect_gt(min(regions_of(without)$p_value), 0.02)
	t = regions_of(without, search_in = X_reg)
	expect_equal(t$p_value[1], 1 / 200)
	expect_match(t$region[1], "x3")
	expect_error(regions_of(without, search_in = X_reg[1 : 3, ]), "a row for each")
})

test_that("check_systematic_error_regions() draws and says what it needs", {
	with_plot_device(check_systematic_error_regions(right_reg, k_folds = 2, seed = 1))
	expect_error(regions_of(fit_reg(X_reg, factor(X_reg$x1 > 0.3 & X_reg$x2 > 0.2, labels = c("a", "b")), linear_covariates = "x1"), new_y = 1), "together")
	expect_error(regions_of(fit_reg(X_reg, cut(X_reg$x1, 3))), "multiclass")
	expect_error(regions_of(fit_reg(X_reg, y_reg, censored = y_reg > 2)), "censored")
	expect_error(regions_of(fit_reg(X_reg, y_reg, quantile = 0.5)), "quantile")
})

test_that("rows far from the training data are flagged, in the predictors that the model uses", {
	new = data.frame(x1 = c(0.5, 4, 0.5, 0.2), x2 = c(0.5, 0.5, 0.5, NA), x3 = c(0.5, 0.5, 1.4, 0.5), g = factor(c("a", "a", "b", "b")))
	expect_error(check_extrapolation(right_reg, new), "missing values")
	t = check_extrapolation(right_reg, new[1 : 3, ], plot = FALSE)
	expect_equal(t$outside, c("", "x1", "x3"))
	expect_equal(t$flagged[1 : 2], c(FALSE, TRUE))
	#by hand
	x = cbind(X_reg$x1, X_reg$x2, X_reg$x3, X_reg$g == "a", X_reg$g == "b") * 1
	w = attr(t, "weights")
	expect_equal(sum(w), 1)
	a = t(t(x) / apply(x, 2, sd) * w)
	d = as.matrix(dist(a))
	average = sum(d) / (n_reg * (n_reg - 1))
	diag(d) = Inf
	training = apply(d, 1, min) / average
	expect_equal(attr(t, "training"), unname(training), tolerance = 1e-10)
	fence = quantile(training, 0.75) + 1.5 * IQR(training)
	expect_equal(attr(t, "threshold"), max(training[training <= fence]), tolerance = 1e-10)
	second = colSums((t(a) - c(4, 0.5, 0.5, 1, 0) / apply(x, 2, sd) * w)^2)
	expect_equal(t$dissimilarity[2], sqrt(min(second)) / average, tolerance = 1e-10)
	expect_equal(t$nearest[2], which.min(second))
	#rows of the same distribution are rarely flagged
	set.seed(61)
	same = data.frame(x1 = runif(200), x2 = runif(200), x3 = runif(200), g = factor(sample(c("a", "b"), 200, TRUE)))
	expect_lt(mean(check_extrapolation(right_reg, same, plot = FALSE)$flagged), 0.15)
	expect_equal(check_extrapolation(right_reg, X_reg[1 : 5, ], plot = FALSE)$dissimilarity, rep(0, 5))
})

test_that("check_extrapolation() takes missing values, classes and linear covariates, and draws", {
	X_missing = X_reg
	X_missing$x2[1 : 50] = NA
	fit = fit_reg(X_missing, y_reg, use_missing_data = TRUE, linear_covariates = "x3")
	new = data.frame(x1 = c(NA, 0.5), x2 = c(NA, NA), x3 = c(9, 0.5), g = factor(c("a", "b")))
	t = check_extrapolation(fit, new, plot = FALSE)
	expect_equal(t$outside, c("x3", ""))
	expect_false(anyNA(t$flagged))
	with_plot_device(t <- check_extrapolation(fit_reg(X_reg, cut(X_reg$x1, 3)), X_reg[1 : 9, ]))
	expect_equal(nrow(t), 9)
	expect_equal(sum(attr(t, "weights")), 1)
	expect_error(check_extrapolation(lm(y_reg ~ 1), X_reg), "bartMachine")
})
