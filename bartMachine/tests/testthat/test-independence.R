# check_assumption_independence(): the statistics against R (Box.test, anova(lm()), Moran's I by hand), and the tests on dependent and independent noise

set.seed(305)
n_ind = 200
time_ind = sample(n_ind)
school_ind = rep(1 : 20, each = 10)
coords_ind = cbind(lat = runif(n_ind), lon = runif(n_ind))
X_ind = data.frame(x1 = runif(n_ind), x2 = runif(n_ind))
ar_ind = as.numeric(stats::arima.sim(list(ar = 0.7), n_ind))
ind_args = list(num_trees = 20, num_burn_in = 50, num_samples = 100, num_chains = 1, seed = 2, verbose = FALSE)
fit_dependent = do.call(bartMachine, c(list(X_ind, 3 * X_ind$x1 + ar_ind[time_ind] + 1.5 * rnorm(20)[school_ind]), ind_args))
fit_independent = do.call(bartMachine, c(list(X_ind, 3 * X_ind$x1 + rnorm(n_ind)), ind_args))

test_that("the statistics are those of Box.test, the Durbin-Watson formula, anova(lm()) and Moran's I", {
	t = check_assumption_independence(fit_dependent, order = time_ind, groups = school_ind, coordinates = coords_ind, tests = c("ljung_box",
		"durbin_watson", "groups", "morans_i"), max_lag = 5, k_neighbors = 6, seed = 1, plot = FALSE)
	expect_identical(t$test, c("ljung_box", "durbin_watson", "groups", "morans_i"))
	expect_identical(t$structure, c("order", "order", "groups", "coordinates"))
	e = attr(t, "residuals")
	expect_equal(e, fit_dependent$y - fit_dependent$y_hat)
	e_ordered = e[order(time_ind)]
	b = Box.test(e_ordered, lag = 5, type = "Ljung-Box")
	expect_equal(t$statistic[1], unname(b$statistic), tolerance = 1e-10)
	expect_equal(t$p_value[1], b$p.value, tolerance = 1e-8)
	expect_identical(t$df[1], 5)
	expect_equal(t$statistic[2], sum(diff(e_ordered)^2) / sum(e_ordered^2), tolerance = 1e-12)
	g = factor(school_ind)
	a = anova(lm(e ~ g))
	n0 = (n_ind - sum(table(g)^2) / n_ind) / (nlevels(g) - 1)
	expect_equal(t$statistic[3], (a[1, 3] - a[2, 3]) / (a[1, 3] + (n0 - 1) * a[2, 3]), tolerance = 1e-10)
	D = as.matrix(dist(coords_ind))
	diag(D) = Inf
	W = matrix(0, n_ind, n_ind)
	for (i in seq_len(n_ind)) W[i, order(D[i, ], seq_len(n_ind))[1 : 6]] = 1
	W = pmax(W, t(W))
	z = e - mean(e)
	expect_equal(t$statistic[4], n_ind / sum(W) * sum(W * outer(z, z)) / sum(z^2), tolerance = 1e-10)
})

test_that("dependence along an order and within groups is found, and independent noise passes", {
	dep = check_assumption_independence(fit_dependent, order = time_ind, groups = school_ind, bart_permutations = 19, seed = 1, plot = FALSE)
	expect_identical(dep$test, c("ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups"))
	expect_true(all(dep$p_value[dep$test %in% c("ljung_box", "durbin_watson", "groups")] < 0.01))
	ind = check_assumption_independence(fit_independent, order = time_ind, groups = school_ind, coordinates = coords_ind, bart_permutations = 19, seed = 1, plot = FALSE)
	expect_true(all(ind$p_value > 0.01))
})

test_that("the structure can be named columns of the training data, and the results are reproducible with a seed", {
	X_named = data.frame(X_ind, school = factor(school_ind))
	fit_named = do.call(bartMachine, c(list(X_named, 3 * X_ind$x1 + rnorm(n_ind)), ind_args))
	a = check_assumption_independence(fit_named, groups = "school", tests = "groups", seed = 4, plot = FALSE)
	b = check_assumption_independence(fit_named, groups = school_ind, tests = "groups", seed = 4, plot = FALSE)
	expect_equal(a, b, ignore_attr = "plot")
	expect_identical(attr(a, "plot")$groups$data, attr(b, "plot")$groups$data)
})

test_that("check_assumption_independence() says what it needs", {
	expect_error(check_assumption_independence(fit_independent), "Give the structure")
	expect_error(check_assumption_independence(fit_independent, groups = school_ind[-1]), "must have a value for each of the 200 training rows")
	expect_error(check_assumption_independence(fit_independent, groups = "school"), "names no column")
	expect_error(check_assumption_independence(fit_independent, order = time_ind, tests = "groups"), "need groups")
	expect_error(check_assumption_independence(fit_independent, groups = rep(1, n_ind)), "at least two groups")
})

test_that("the plots show what the tests measure: the autocorrelations, the group means and Moran's I as a slope", {
	t = check_assumption_independence(fit_dependent, order = time_ind, groups = school_ind, coordinates = coords_ind, tests = c("ljung_box",
		"groups", "morans_i"), max_lag = 5, k_neighbors = 6, seed = 1, plot = FALSE)
	plots = attr(t, "plot")
	expect_named(plots, c("order", "groups", "coordinates"))
	e = attr(t, "residuals")
	r = plots$order$data$autocorrelation
	expect_equal(r, as.vector(acf(e[order(time_ind)], lag.max = 5, plot = FALSE)$acf)[-1], tolerance = 1e-10)
	expect_equal(n_ind * (n_ind + 2) * sum(r^2 / (n_ind - 1 : 5)), t$statistic[1], tolerance = 1e-10)
	g = factor(school_ind)
	by_lm = confint(lm(e ~ 0 + g))
	shown = plots$groups$data
	expect_false(is.unsorted(shown$avg))
	expect_equal(cbind(shown$lower, shown$upper), unname(by_lm[paste0("g", shown$group), ]), tolerance = 1e-10)
	expect_equal(unname(coef(lm(spatial_lag ~ residual, plots$coordinates$data))[2]), t$statistic[3], tolerance = 1e-10)
	expect_match(plots$order$labels$title, "ljung-box")
	expect_no_match(plots$order$labels$title, "durbin")
})

test_that("a plot is drawn for each structure tested, and none with plot = FALSE", {
	pages = function(...){
		file = tempfile(fileext = ".pdf")
		pdf(file, compress = FALSE)
		on.exit(unlink(file))
		tryCatch(check_assumption_independence(fit_dependent, order = time_ind, groups = school_ind, coordinates = coords_ind, seed = 1, ...), finally = dev.off())
		if (file.exists(file)) sum(grepl("/Type /Page ", readLines(file, warn = FALSE), fixed = TRUE, useBytes = TRUE)) else 0
	}
	expect_equal(pages(tests = c("durbin_watson", "groups", "morans_i")), 3)
	expect_equal(pages(tests = "groups"), 1)
	expect_equal(pages(tests = "groups", plot = FALSE), 0)
	expect_error(check_assumption_independence(fit_dependent, groups = school_ind, plot = "yes"), "plot")
})

test_that("the plots of extreme structures can be drawn: tied coordinates, a row per group, many groups", {
	draw = function(...) with_plot_device(print(attr(check_assumption_independence(fit_independent, ..., seed = 1, plot = FALSE), "plot")[[1]]))
	tied = cbind(rep(1 : 20, 10), rep(1 : 2, each = 100))
	t = check_assumption_independence(fit_independent, coordinates = tied, tests = "morans_i", k_neighbors = 4, seed = 1, plot = FALSE)
	expect_equal(unname(coef(lm(spatial_lag ~ residual, attr(t, "plot")$coordinates$data))[2]), t$statistic, tolerance = 1e-10)
	expect_no_error(draw(coordinates = tied, tests = "morans_i"))
	expect_no_error(draw(coordinates = cbind(seq_len(n_ind)), tests = "morans_i", k_neighbors = 1))
	expect_no_error(draw(groups = seq_len(n_ind), tests = "groups"))
	expect_no_error(draw(groups = rep(1 : 100, 2), tests = "groups"))
	expect_no_error(draw(order = time_ind, tests = "ljung_box", max_lag = 1))
})
