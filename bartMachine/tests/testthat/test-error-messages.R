# The error messages that an agent or a user triggers name the argument to change and say how (2.3.0 audit)

set.seed(302)
n_err = 40
X_err = data.frame(x1 = runif(n_err), x2 = runif(n_err))
y_err = X_err$x1 + rnorm(n_err, sd = 0.1)
err_args = list(num_trees = 5, num_burn_in = 10, num_samples = 20, verbose = FALSE)
fit_err = function(...) do.call(build_bart_machine, c(list(...), err_args))

test_that("errors about the training data name X, y or Xy and say what to do", {
	expect_error(fit_err(), "Give the training data as X")
	expect_error(fit_err(X = X_err, y = y_err, Xy = cbind(X_err, y = y_err)), "Give X and y, or Xy, not both")
	expect_error(fit_err(X = X_err, y = as.character(y_err)), "y must be numeric or a factor; this one is character")
	expect_error(fit_err(X = X_err, y = y_err[-1]), "y has 39 values but X has 40 rows")
	y_na = y_err; y_na[3] = NA
	expect_error(fit_err(X = X_err, y = y_na), "y has 1 missing values: drop those rows")
	y_inf = y_err; y_inf[2] = Inf
	expect_error(fit_err(X = X_err, y = y_inf), "y has infinite values")
	expect_error(fit_err(X = X_err, y = y_err, mh_prob_steps = c(1, 0, 1)), "mh_prob_steps")
})

test_that("errors of plots and intervals name the function or argument", {
	fit = fit_err(X = X_err, y = y_err)
	expect_error(plot_y_vs_yhat(fit, credible_intervals = TRUE, prediction_intervals = TRUE), "credible_intervals or prediction_intervals")
	y_class = factor(ifelse(y_err > median(y_err), "a", "b"))
	cfit = fit_err(X = X_err, y = y_class)
	expect_error(predict(cfit, X_err, type = "probability"), "'type'")   #checkmate names it
	new_y = factor(c(rep("a", 20), rep("z", 20)))
	expect_error(bart_predict_for_test_data(cfit, X_err, new_y), "new_y has levels the model was not trained on: z")
})

test_that("variable importance of a multiclass model with one predictor works (a vapply collapsed to a vector)", {
	set.seed(303)
	X1 = data.frame(x = runif(60))
	y3 = factor(c("a", "b", "c")[pmin(3, 1 + floor(3 * X1$x))])
	m = bartMachine(X1, y3, num_trees = 10, num_burn_in = 30, num_samples = 40, seed = 1, verbose = FALSE)
	imp = investigate_var_importance(m, num_replicates = 2, plot = FALSE, verbose = FALSE)
	expect_identical(names(imp$avg_var_props), "x")
	expect_identical(dim(imp$by_forest), c(3L, 1L))
})
