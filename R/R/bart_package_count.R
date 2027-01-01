##count regression with log-linear BART (Murray 2021): fitted and summarized in the engine (src/bart_log_linear.h, and fit_count and count_at in
##src/bart_wrappers.h)

COUNT_FAMILIES = c("poisson", "negative_binomial")

#' Poisson and Negative Binomial Regression for Counts
#'
#' @description
#' Fits a response of counts (0, 1, 2, ...) with log-linear BART (Murray 2021): the logarithm of the rate is a sum of trees. Response i has the
#' mean \eqn{e_i \mu_0 f(x_i)}{e_i mu_0 f(x_i)}, where \eqn{e_i} is its \code{exposure} (the time or the population the events were counted in),
#' \eqn{\mu_0 = \sum y_i / \sum e_i}{mu_0 = sum(y) / sum(e)} the overall rate and \eqn{\log f} the sum of trees. It is Poisson, or negative
#' binomial with the variance mean + mean\eqn{^2 / \kappa}{^2 / kappa}, for counts that vary more than Poisson ones.
#'
#' @details
#' \strong{Prior.} \eqn{\log f(x)} has the prior mean 0, so the prior is centered at the overall rate, and the standard deviation \code{prior_sd}:
#' the rate is within the factor \code{exp(2 * prior_sd)} of the overall rate with probability about 0.95. By default it is \eqn{R / k}, where
#' \eqn{R} is the largest distance of an observed rate from the overall one on the log scale (at least 0.2; a zero stands as a count of 1/2, and a count
#' above its expectation is compared with at least the mean count, so that a short exposure does not widen the prior). With \code{k = 2} this
#' is the default that Murray (2021) suggests, with rates below the overall one considered too. Each of the \eqn{m} trees contributes a
#' leaf value whose exponential has a gamma distribution, with the shape and rate for which the leaf value has the mean 0 and the variance
#' \code{prior_sd}\eqn{^2 / m}. This is conjugate, so the leaf values are integrated out of every Metropolis-Hastings step. Murray (2021) uses
#' the even mixture of this gamma distribution and that of its reciprocal instead, which is symmetric on the log scale but needs Bessel functions. The
#' skewness of the gamma's log is \eqn{-}\code{prior_sd}\eqn{/m} for the sum of trees, so the two priors nearly agree unless there are
#' only a few trees.
#'
#' \strong{Dispersion.} For the negative binomial, \eqn{\kappa / (1 + \kappa)}{kappa / (1 + kappa)} has the prior Beta(\code{dispersion_prior[1]},
#' \code{dispersion_prior[2]}); Murray's choice, the default (5, 3), has the mode 1 and 95\% of its mass between 0.4 and 9. The Poisson model
#' is the limit of a large \eqn{\kappa}. Given the trees, \eqn{\kappa} is drawn by slice sampling, and given both, a gamma variable for every
#' record makes the trees' update the same as the Poisson model's.
#'
#' Zero-inflated counts, which Murray (2021) also treats, are not available; see \code{\link{bart_machine_hurdle}} for a positive continuous response with
#' many zeros.
#'
#' The model has a class of its own. It has \code{predict}, \code{print} and \code{summary} methods, and \code{\link{bart_machine_save}} and
#' \code{\link{bart_machine_load}} (as \code{\link{saveRDS}}) take it. The functions for models of \code{\link{bartMachine}}, such as
#' \code{\link{investigate_var_importance}}, \code{\link{pd_plot}}, \code{\link{k_fold_cv}} or \code{\link{bart_machine_convergence_diagnostics}},
#' do not and stop with an error.
#'
#' @param X A data frame of covariates; without missing values unless \code{use_missing_data = TRUE}.
#' @param y The counts: whole numbers, not negative and not all 0.
#' @param family \code{"poisson"} (the default) or \code{"negative_binomial"}.
#' @param exposure The exposure of every row, a positive number each; \code{NULL} (the default): 1 for all.
#' @param prior_sd The prior standard deviation of the logarithm of the rate; \code{NULL} (the default): from the counts and \code{k}, see Details.
#' @param dispersion_prior Two positive numbers, the prior of the dispersion of the negative binomial, see Details.
#' @param conf_level The posterior probability of the intervals.
#' @param ... Arguments of \code{\link{bartMachine}}: \code{num_trees}, \code{num_burn_in}, \code{num_samples}, \code{alpha}, \code{beta},
#'   \code{k}, \code{mh_prob_steps}, \code{num_chains}, \code{thin}, \code{num_cuts}, \code{change_any_node}, \code{sparse},
#'   \code{mem_cache_for_speed}, \code{seed}, \code{cov_prior_vec}, \code{interaction_constraints}, \code{use_missing_data},
#'   \code{missing_indicators} and \code{keep_leaf_y_avg}.
#' @param wait If \code{FALSE}, the function returns at once and the model is built in the background: see \code{\link{bart_machine_progress}}.
#'
#' @return An object of class \code{bartMachineCount}: a list with the engine's \code{model} (its \code{forest} gives \eqn{\log f(x)}), its
#'   \code{features}, \code{base_rate} (\eqn{\mu_0}{mu_0}), \code{prior_sd} as used, \code{dispersion} (negative binomial: the posterior draws of
#'   \eqn{\kappa}{kappa}), \code{dispersion_trace} (\eqn{\kappa}{kappa} in every iteration, a column per chain) and the data and settings. See
#'   \code{\link{predict.bartMachineCount}}.
#'
#' @references
#' Murray JS (2021). Log-Linear Bayesian Additive Regression Trees for Multinomial Logistic and Count Regression Models. \emph{Journal of the
#' American Statistical Association}, 116(534), 756--769. \doi{10.1080/01621459.2020.1813587}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' hours = runif(n, 1, 5)
#' y = rpois(n, hours * exp(1 + sin(6 * X$x1)))
#' model = bart_machine_count(X, y, exposure = hours, seed = 1)
#' predict(model, data.frame(x1 = c(0.2, 0.8), x2 = 0.5), exposure = c(1, 1))$summary
#'
#' y = rnbinom(n, mu = hours * exp(1 + sin(6 * X$x1)), size = 2)
#' model = bart_machine_count(X, y, family = "negative_binomial", exposure = hours, seed = 1)
#' summary(model)
#' }
#' @export
bart_machine_count = function(X, y, family = "poisson", exposure = NULL, prior_sd = NULL, dispersion_prior = c(5, 3), conf_level = 0.95, ...,
		wait = TRUE){
	assert_flag(wait)
	dots = list(...)
	no_effect = intersect(names(dots), c("q", "nu", "s_sq_y", "sig_sq_est", "impute_for_lm"))
	if (length(no_effect)){
		stop(paste(no_effect, collapse = ", "), if (length(no_effect) > 1) " are" else " is", " for the error variance of a regression, which a count model does not have.", call. = FALSE)
	}
	stop_log_linear_settings(dots, "A count model")
	X = own_data(X)
	settings = wrapper_settings(dots, X, own_defaults = list(sample_k = FALSE))
	columns = wrapper_columns(X, allow_missing = settings$arguments$use_missing_data)
	assert_numeric(y, lower = 0, finite = TRUE, any.missing = FALSE, len = nrow(X))
	if (any(y != floor(y))){
		stop("y must have whole numbers: it is a response of counts.", call. = FALSE)
	}
	if (all(y == 0)){
		stop("All counts are 0, so there is nothing to model.", call. = FALSE)
	}
	assert_choice(family, COUNT_FAMILIES)
	assert_number(prior_sd, lower = .Machine$double.eps, finite = TRUE, null.ok = TRUE)
	assert_numeric(dispersion_prior, lower = .Machine$double.eps, finite = TRUE, any.missing = FALSE, len = 2)
	assert_number(conf_level, lower = 0, upper = 1)
	fit = bart_count_fit_cpp(columns, nrow(X), as.numeric(y), count_exposure(exposure, nrow(X)), settings$options, family == "negative_binomial",
		if (is.null(prior_sd)) NaN else prior_sd, as.numeric(dispersion_prior), as.integer(bart_machine_num_cores()), background = !wait)
	complete = function(fit, built) structure(list(model = fit$model, features = fit$features, family = family, base_rate = bart_exp_cpp(fit$ln_base_rate), ln_base_rate = fit$ln_base_rate,
		prior_sd = fit$prior_sd, dispersion = if (family == "poisson") NULL else fit$dispersion, dispersion_trace = fit$dispersion_trace,
		dispersion_prior = dispersion_prior, X = X, y = y, exposure = exposure, conf_level = conf_level, settings = settings_as_built(settings$arguments, built),
		num_rows = length(y)), class = "bartMachineCount")
	complete_or_background(wait, fit, complete)
}

##private: the exposures as the engine takes them: none, or a positive number per row
count_exposure = function(exposure, n, what = "exposure"){
	if (is.null(exposure)){
		return(double(0))
	}
	assert_numeric(exposure, finite = TRUE, any.missing = FALSE, len = n, .var.name = what)
	if (any(exposure <= 0)){
		stop(what, " must be positive.", call. = FALSE)
	}
	as.numeric(exposure)
}

##private: stops for the settings of bartMachine() that the log-linear models (counts, multiclass_method = "logit") do not have
stop_log_linear_settings = function(args, what){
	used = c(if (isTRUE(args$sample_k)) "sample_k", if (isTRUE(args$num_warm_start > 0)) "num_warm_start", if (isTRUE(args$dispersed_starts)) "dispersed_starts")
	if (length(used)){
		stop(what, " does not support ", paste(used, collapse = ", "), ".", call. = FALSE)
	}
}

#' Predictions of a Count Model
#'
#' @description
#' The posterior of the expected count at rows of covariates, and the posterior predictive distribution of a new count. Computed by the engine.
#'
#' @param object An object of class \code{bartMachineCount}.
#' @param new_data A data frame with the covariates; by default those the model was fitted to.
#' @param exposure The exposure of every row of \code{new_data}, or one number for all. By default 1, so that the expected count is the rate per
#'   unit of exposure; for the training data (without \code{new_data}) the exposures of the fit.
#' @param conf_level The posterior probability of the credible and prediction intervals.
#' @param keep_draws If \code{TRUE}, also \code{mean_draws}, the draws of the expected count, a row per row of \code{new_data}.
#' @param ... Ignored.
#'
#' @return A list with \code{summary}, a data frame with a row per row of \code{new_data}: \code{y_hat}, the posterior mean of the expected count,
#'   \code{ci_lower} and \code{ci_upper}, its credible interval, \code{pi_lower} and \code{pi_upper}, the prediction interval of a new count, and
#'   \code{prob_zero}, the probability that it is 0. The prediction interval is that of the posterior predictive distribution itself (the
#'   average of the Poisson or negative binomial distributions of the draws), without simulation: its ends are the smallest counts whose distribution
#'   functions reach \code{(1 - conf_level) / 2} and \code{(1 + conf_level) / 2}. Counts are whole numbers, so it covers at least
#'   \code{conf_level}, and more for small counts.
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' y = rpois(300, exp(1 + X$x1))
#' model = bart_machine_count(X, y, seed = 1)
#' predict(model, data.frame(x1 = c(0.2, 0.8), x2 = 0.5), exposure = 10, conf_level = 0.9)$summary
#' }
#' @export
predict.bartMachineCount = function(object, new_data = object$X, exposure = NULL, conf_level = object$conf_level, keep_draws = FALSE, ...){
	if (missing(new_data) && nrow(object$X) == 0){
		stop("This model was loaded from a file, which holds no training data: give new_data.", call. = FALSE)
	}
	if (is.null(exposure) && missing(new_data)){
		exposure = object$exposure
	}
	columns = wrapper_new_columns(object, new_data)
	if (length(exposure) == 1){
		exposure = rep(exposure, nrow(new_data))
	}
	assert_number(conf_level, lower = 0, upper = 1)
	assert_flag(keep_draws)
	p = bart_count_predict_cpp(object$model, object$ln_base_rate, as.numeric(object$dispersion), object$features, columns, nrow(new_data),
		count_exposure(exposure, nrow(new_data)), conf_level, keep_draws, as.integer(bart_machine_num_cores()))
	out = list(summary = data.frame(y_hat = p$mean$mean, ci_lower = p$mean$lower, ci_upper = p$mean$upper, pi_lower = p$pi_lower, pi_upper = p$pi_upper,
		prob_zero = p$prob_zero))
	if (keep_draws){
		out$mean_draws = p$mean_draws
	}
	out
}

#' @rdname predict.bartMachineCount
#' @param x An object of class \code{bartMachineCount}.
#' @export
print.bartMachineCount = function(x, ...){
	cat("bartMachine count model (", if (x$family == "poisson") "Poisson" else "negative binomial", "): n = ", x$num_rows, ", overall rate ",
		signif(x$base_rate, 4), "\n", sep = "")
	cat("log(rate): ", x$settings$num_trees, " trees, prior sd ", signif(x$prior_sd, 3), ", ", x$settings$num_samples, " posterior samples\n", sep = "")
	if (x$family == "negative_binomial"){
		s = dispersion_summary(x)
		cat("dispersion kappa (variance = mean + mean^2 / kappa): posterior mean ", signif(s$mean, 3), ", ", round(100 * x$conf_level), "% interval ",
			signif(s$lower, 3), " to ", signif(s$upper, 3), "\n", sep = "")
	}
	invisible(x)
}

#' @rdname predict.bartMachineCount
#' @param verbose If \code{FALSE}, \code{summary} prints nothing.
#' @return \code{summary} prints the model and returns, invisibly, a list with \code{family}, \code{n}, \code{base_rate}, \code{prior_sd},
#'   \code{num_trees}, \code{num_samples} and, for the negative binomial, \code{dispersion}: the posterior mean and interval of \eqn{\kappa}{kappa}.
#' @export
summary.bartMachineCount = function(object, verbose = TRUE, ...){
	assert_flag(verbose)
	if (verbose){
		print(object)
	}
	invisible(list(family = object$family, n = object$num_rows, base_rate = object$base_rate, prior_sd = object$prior_sd,
		num_trees = object$settings$num_trees, num_samples = object$settings$num_samples,
		dispersion = if (object$family == "negative_binomial") dispersion_summary(object)))
}

dispersion_summary = function(object){
	s = bart_summarize_rows_cpp(matrix(object$dispersion, nrow = 1), object$conf_level, 1L)
	list(mean = s$mean, lower = s$lower, upper = s$upper)
}
