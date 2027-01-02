#' Tests of Constant Noise Variance
#'
#' @description
#' Tests whether the noise of a regression model has the same variance everywhere, as \code{\link{bartMachine}} assumes (unless
#' \code{heteroskedastic = TRUE}). Three tests, which look for different kinds of non-constant variance:
#' \describe{
#'   \item{\code{"breusch_pagan"}}{Koenker's studentized form of the Breusch-Pagan test: \eqn{nR^2} of the least-squares regression of the
#'     squared residuals on the predictors (after dummification), \eqn{\chi^2} with as many degrees of freedom as predictors under constant
#'     variance. It is robust to non-normal noise, and it sees variance that changes linearly with the predictors.}
#'   \item{\code{"white"}}{The special form of White's test: the same with the fitted values and their squares in place of the predictors,
#'     \eqn{\chi^2_2}. It sees variance that grows or shrinks with the mean, such as a fan in the residual plot (\code{plot = TRUE}),
#'     and stays cheap with many predictors.}
#'   \item{\code{"bart"}}{A permutation test: a BART model of the squared residuals on the predictors is compared, by its pseudo-\eqn{R^2}, with
#'     the same model fitted to permuted squared residuals (\code{\link{cov_importance_test}} without covariates). It sees variance that
#'     depends on the predictors nonlinearly or through interactions, which the first two can miss, and costs \code{num_permutations} fits.}
#' }
#'
#' @details
#' By default the tests use the model's in-sample residuals, at no extra cost. Under constant variance they reject at about their level
#' (2.3.0's calibration, \code{calibration/heteroskedasticity/} in the repository: at 5\%, Breusch-Pagan 4.5-5.0\%, White 6.5-7.5\% and the BART
#' test 4.3\%). \code{residuals = "out_of_fold"} uses instead those of models fitted, with the settings of \code{bart_machine}, to the
#' other folds of the training data. They reject too often (8-10.5\% at 5\%): the fold models predict worse at the edges of the data, which
#' makes the variance of their residuals change with the predictors even when the noise's does not. The two score tests are computed by the engine,
#' their \eqn{p}-values from its own \eqn{\chi^2} distribution, so that they are the same in every language and on every platform.
#'
#' Choosing between \code{heteroskedastic = FALSE} and \code{TRUE} by one of these tests uses the data twice; see the vignette (section
#' "Heteroskedastic BART") for what the choice changes.
#'
#' @section If the variance is not constant:
#' Try \code{heteroskedastic = TRUE} first: it keeps the scale of \code{y} and lets the variance depend on any predictor. If \code{y} is
#' positive and right-skewed, also try a model of \code{log(y)}. It can predict much better when effects and noise are multiplicative, and
#' clearly worse when the mean is additive on the scale of \code{y}, even if the spread grows with the mean; these tests cannot tell the two
#' cases apart.
#'
#' Compare the models out of sample, on the scale of \code{y}: errors on the scales of \code{y} and \code{log(y)} are not comparable. For a
#' model of \code{log(y)} with constant variance, \code{exp} of a prediction estimates the conditional median of \code{y}. The conditional mean
#' is the average over the posterior draws of \eqn{\exp(f(x) + \sigma^2 / 2)}, with the draws of \eqn{f(x)} from
#' \code{\link{bart_machine_get_posterior}} and those of \eqn{\sigma^2} from \code{\link{get_sigsqs}}. The ends of a prediction interval are
#' transformed with \code{exp}. Variable importance, interactions and covariate tests are then about \code{log(y)}.
#'
#' @param bart_machine A regression model of class ``bartMachine'' that has its training data.
#' @param tests Which tests to run: any of \code{"breusch_pagan"}, \code{"white"} and \code{"bart"}.
#' @param residuals \code{"in_sample"} (the default) or \code{"out_of_fold"}.
#' @param k_folds The number of folds for out-of-fold residuals.
#' @param num_permutations For the \code{"bart"} test: the number of permuted fits.
#' @param num_trees For the \code{"bart"} test: the number of trees of the models of the squared residuals.
#' @param seed The seed of the folds and of the \code{"bart"} test; \code{NULL} draws one from \proglang{R}'s random number generator.
#' @param hetero_plot The residual plot: against the fitted values (\code{"yhats"}, the default) or the actual values (\code{"ys"}).
#' @param plot If \code{TRUE}, draws the residual plot on the active device: a spread that grows or shrinks along it is the plain sign
#'   of non-constant variance. It shows the residuals that are tested: with \code{residuals = "out_of_fold"}, those against the
#'   out-of-fold fitted values.
#' @param verbose If \code{TRUE}, prints progress.
#'
#' @return A data frame with a row per test and the columns \code{test}, \code{statistic} (\eqn{nR^2}, or the pseudo-\eqn{R^2} of the BART
#'   model of the squared residuals), \code{df} (\code{NA} for \code{"bart"}), \code{p_value} and \code{n} (the rows used: the regression of \code{"breusch_pagan"} leaves out rows with missing predictors), with the
#'   attributes \code{"residuals"}, the residuals tested, and \code{"plot"}, the residual plot (a \pkg{ggplot2} object). A small \code{p_value} is evidence that the variance is not constant, and that
#'   \code{heteroskedastic = TRUE} may give better intervals.
#'
#' @references
#' Koenker R (1981). A Note on Studentizing a Test for Heteroscedasticity. \emph{Journal of Econometrics}, 17(1), 107--112.
#' \doi{10.1016/0304-4076(81)90062-2}
#'
#' White H (1980). A Heteroskedasticity-Consistent Covariance Matrix Estimator and a Direct Test for Heteroskedasticity.
#' \emph{Econometrica}, 48(4), 817--838. \doi{10.2307/1912934}
#'
#' @seealso \code{\link{check_assumption_error_normality}}, \code{\link{check_assumption_independence}}, \code{\link{cov_importance_test}}, \code{\link{bartMachine}} (\code{heteroskedastic})
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' y = 3 * X$x1 + rnorm(300, 0, 0.1 + 2 * X$x1)
#' fit = bartMachine(X, y, seed = 1, verbose = FALSE)
#' check_assumption_homoskedasticity(fit, num_permutations = 50, seed = 1)
#' }
#' @export
check_assumption_homoskedasticity = function(bart_machine, tests = c("breusch_pagan", "white", "bart"), residuals = "in_sample", k_folds = 5,
		num_permutations = 50, num_trees = 20, seed = NULL, hetero_plot = "yhats", plot = TRUE, verbose = FALSE){
	assert_class(bart_machine, "bartMachine")
	assert_subset(tests, c("breusch_pagan", "white", "bart"), empty.ok = FALSE)
	assert_choice(residuals, c("out_of_fold", "in_sample"))
	assert_int(k_folds, lower = 2)
	assert_int(num_permutations, lower = 1)
	assert_int(num_trees, lower = 1)
	assert_int(seed, null.ok = TRUE)
	assert_choice(hetero_plot, c("yhats", "ys"))
	assert_flag(plot)
	assert_flag(verbose)
	check_model(bart_machine)
	if (bart_machine$pred_type != "regression"){
		stop("check_assumption_homoskedasticity() is for regression models.", call. = FALSE)
	}
	stop_if_sampler_additions(bart_machine, "check_assumption_homoskedasticity()")
	need_training_data(bart_machine, "check_assumption_homoskedasticity()")
	seed = seed_or_from_r(seed)
	y = bart_machine$y
	if (residuals == "in_sample"){
		if (is.null(bart_machine$y_hat)){
			stop("The model has no in-sample predictions (it was built with run_in_sample = FALSE): use residuals = \"out_of_fold\".", call. = FALSE)
		}
		fitted = bart_machine$y_hat
	} else {
		if (k_folds > bart_machine$n){
			stop("k_folds must be at most the number of rows, ", bart_machine$n, ".", call. = FALSE)
		}
		if (verbose){
			cat("out-of-fold predictions from", k_folds, "folds\n")
		}
		folds_vec = bart_random_folds_cpp(as.integer(bart_machine$n), as.integer(k_folds), seed)
		folds = match(folds_vec, sort(unique(folds_vec)))   #1, ..., k, as cross_validate_grid gives them
		quantile = bart_sigsq_prior_quantiles_cpp(bart_machine$nu, bart_machine$q)
		fitted = as.numeric(bart_cross_validate_cpp(training_predictors(bart_machine), engine_response(bart_machine),
			refit_settings(bart_machine, one_chain = TRUE), prior_variance_settings(bart_machine), as.integer(folds), as.integer(k_folds),
			cbind(bart_machine$k, bart_machine$nu, quantile, bart_machine$alpha, bart_machine$num_trees), TRUE,
			as.integer(bart_machine_num_cores()), verbose))
	}
	e = y - fitted
	rows = list()
	if (any(c("breusch_pagan", "white") %in% tests)){
		z = if ("breusch_pagan" %in% tests) training_predictors(bart_machine) else matrix(numeric(0), nrow = length(e), ncol = 0)
		score = bart_heteroskedasticity_cpp(z, as.numeric(e), as.numeric(fitted), as.integer(bart_machine_num_cores()))
		for (test in intersect(c("breusch_pagan", "white"), tests)){
			s = score[[test]]
			rows[[test]] = data.frame(test = test, statistic = s[["statistic"]], df = s[["df"]], p_value = s[["p_value"]], n = as.integer(s[["n"]]),
				stringsAsFactors = FALSE)
		}
	}
	if ("bart" %in% tests){
		if (verbose){
			cat("BART model of the squared residuals and", num_permutations, "permuted fits\n")
		}
		#short chains: the permuted fits have the same settings as this one, so the test's level does not depend on them
		squares_model = build_bart_machine(bart_machine$X, e^2, num_trees = num_trees, num_burn_in = 100, num_samples = 200, seed = seed,
			num_chains = 1, verbose = FALSE,
			use_missing_data = isTRUE(bart_machine$use_missing_data), missing_indicators = isTRUE(bart_machine$use_missing_data_dummies_as_covars))
		permuted = cov_importance_test(squares_model, covariates = NULL, num_permutations = num_permutations, plot = FALSE, verbose = FALSE)
		rows[["bart"]] = data.frame(test = "bart", statistic = permuted$observed_error_estimate, df = NA_real_, p_value = permuted$pval,
			n = as.integer(length(e)), stringsAsFactors = FALSE)
	}
	out = do.call(rbind, unname(rows[intersect(c("breusch_pagan", "white", "bart"), tests)]))
	rownames(out) = NULL
	attr(out, "residuals") = e
	attr(out, "plot") = residual_plot(y, fitted, hetero_plot)
	if (plot){
		print(attr(out, "plot"))
	}
	out
}
