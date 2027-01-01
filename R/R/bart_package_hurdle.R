##zero-inflated, semicontinuous and hurdle responses: the two-part model, fitted and summarized in the engine (src/bart_wrappers.h:
##fit_hurdle, hurdle_at)

#' Two-Part (Hurdle) Model for Responses with Many Zeros
#'
#' @description
#' Fits a response that is zero for many rows and positive otherwise, such as an amount spent or an area burnt, by two BART models, as in
#' the two-part models of \cite{Linero, Sinha and Lipsitz (2020)}: probit classification of whether \eqn{y > 0}, with probability
#' \eqn{p(x)}, and regression of \eqn{\log y} (or of \eqn{y}) on the rows with \eqn{y > 0}, with mean \eqn{\mu(x)} and error variance
#' \eqn{\sigma^2}. Each pair of posterior draws gives a draw of the mean response \eqn{E(y | x) = p(x) \exp(\mu(x) + \sigma^2 / 2)} (log
#' scale) or \eqn{p(x) \mu(x)}, and a draw from the posterior predictive distribution: zero with probability \eqn{1 - p(x)}, and otherwise
#' log-normal (or normal). Fitted and summarized by the engine.
#'
#' @details
#' The likelihood is a product of the two parts, which share no parameters, so their posteriors are independent and the \eqn{g}-th draws of
#' the two are paired. Both models get the arguments in \code{...}; with \code{seed}, the model of zeros has that seed and the positive part
#' one derived from it.
#'
#' @param X A data frame of covariates; without missing values unless \code{use_missing_data = TRUE}.
#' @param y The response, non-negative, with some zeros and at least 5 positive values.
#' @param log_transform If \code{TRUE} (the default), the positive part is modelled on the log scale, so predictions are positive.
#' @param conf_level The posterior probability of the intervals.
#' @param ... Arguments of \code{\link{bartMachine}} for both models, as listed in \code{\link{bart_machine_causal}};
#'   \code{cov_prior_vec} and \code{interaction_constraints} apply to both, which have only the covariates' columns.
#' @param wait If \code{FALSE}, the function returns at once and the models are built in the background: see \code{\link{bart_machine_progress}}.
#'
#' @return An object of class \code{bartMachineHurdle}: a list with the engine's models \code{zero_model} (classification of \eqn{y > 0}) and
#'   \code{positive_model} (regression of the positive part), their \code{features}, and the data and settings. See
#'   \code{\link{predict.bartMachineHurdle}}.
#'
#' @references
#' Linero AR, Sinha D, Lipsitz SR (2020). Semiparametric Mixed-Scale Models Using Shared Bayesian Forests. \emph{Biometrics}, 76(1), 131--144.
#' \doi{10.1111/biom.13107}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' y = ifelse(runif(n) < pnorm(2 * X$x1 - 1), exp(1 + X$x2 + rnorm(n, sd = 0.5)), 0)
#' hurdle = bart_machine_hurdle(X, y, seed = 1)
#' head(predict(hurdle, X)$summary)
#' }
#' @export
bart_machine_hurdle = function(X, y, log_transform = TRUE, conf_level = 0.95, ..., wait = TRUE){
	assert_flag(wait)
	X = own_data(X)
	settings = wrapper_settings(list(...), X)
	columns = wrapper_columns(X, allow_missing = settings$arguments$use_missing_data)
	assert_numeric(y, lower = 0, finite = TRUE, any.missing = FALSE, len = nrow(X))
	assert_flag(log_transform)
	assert_number(conf_level, lower = 0, upper = 1)
	fit = bart_hurdle_fit_cpp(columns, nrow(X), as.numeric(y), settings$options, settings$prior, log_transform, as.integer(bart_machine_num_cores()),
		background = !wait)
	complete = function(fit, built) structure(list(zero_model = fit$zero_model, positive_model = fit$positive_model, features = fit$features, log_transform = log_transform,
		X = X, y = y, conf_level = conf_level, seed = settings$arguments$seed, settings = settings_as_built(settings$arguments, built), num_rows = length(y),
		num_zeros = sum(y == 0)), class = "bartMachineHurdle") #same bits: a count, exact
	complete_or_background(wait, fit, complete, models = c("zero", "positive"), work = c(length(y), sum(y > 0))) #same bits: a count, exact
}

#' Predictions of a Two-Part (Hurdle) Model
#'
#' @description
#' The posterior of the mean response, of the probability of a zero and of the mean of the positive part, and the posterior predictive
#' distribution of a new response, at rows of covariates. Computed by the engine.
#'
#' @param object An object of class \code{bartMachineHurdle}.
#' @param new_data A data frame with the covariates; by default those the model was fitted to.
#' @param conf_level The posterior probability of the credible and prediction intervals.
#' @param keep_draws If \code{TRUE}, also the draws: \code{mean_draws} and \code{predictive_draws}, a row per row of \code{new_data}.
#' @param seed The seed of the predictive draws; by default that of the model, if it had one.
#' @param ... Ignored.
#'
#' @return A list with \code{summary}, a data frame with a row per row of \code{new_data}: \code{y_hat}, the posterior mean of \eqn{E(y | x)},
#'   \code{ci_lower} and \code{ci_upper}, its credible interval, \code{pi_lower} and \code{pi_upper}, the prediction interval of a new
#'   response (the quantiles of the posterior predictive draws), \code{prob_zero}, the posterior mean of \eqn{P(y = 0 | x)}, and
#'   \code{positive_mean}, the posterior mean of \eqn{E(y | x, y > 0)}.
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' y = ifelse(runif(n) < pnorm(2 * X$x1 - 1), exp(1 + X$x2 + rnorm(n, sd = 0.5)), 0)
#' hurdle = bart_machine_hurdle(X, y, seed = 1)
#' pred = predict(hurdle, data.frame(x1 = c(0.2, 0.8), x2 = 0.5), conf_level = 0.9, keep_draws = TRUE)
#' pred$summary
#' dim(pred$predictive_draws)
#' }
#' @export
predict.bartMachineHurdle = function(object, new_data = object$X, conf_level = object$conf_level, keep_draws = FALSE, seed = object$seed, ...){
	columns = wrapper_new_columns(object, new_data)
	assert_number(conf_level, lower = 0, upper = 1)
	assert_flag(keep_draws)
	assert_int(seed, null.ok = TRUE)
	h = bart_hurdle_predict_cpp(object$zero_model, object$positive_model, object$log_transform, object$features, columns, nrow(new_data),
		conf_level, if (is.null(seed)) NULL else as.integer(seed), keep_draws, as.integer(bart_machine_num_cores()))
	out = list(summary = data.frame(y_hat = h$mean$mean, ci_lower = h$mean$lower, ci_upper = h$mean$upper, pi_lower = h$pi_lower,
		pi_upper = h$pi_upper, prob_zero = h$prob_zero, positive_mean = h$positive_mean))
	if (keep_draws){
		out$mean_draws = h$mean_draws
		out$predictive_draws = h$predictive_draws
	}
	out
}

#' @rdname predict.bartMachineHurdle
#' @param x An object of class \code{bartMachineHurdle}.
#' @export
print.bartMachineHurdle = function(x, ...){
	cat("bartMachine two-part (hurdle) model: n = ", x$num_rows, ", ", x$num_zeros, " zeros (", round(100 * x$num_zeros / x$num_rows, 1), "%), positive part ",
		if (x$log_transform) "on the log scale" else "on the original scale", "\n", sep = "")
	cat("zero part: probit BART on all rows; positive part: BART regression on ", x$num_rows - x$num_zeros, " rows, posterior mean of sigma^2 ",
		signif(mean(x$positive_model$kept_sigsqs), 4), "\n", sep = "") #same bits: printed to 4 digits only
	cat("each with", x$settings$num_trees, "trees and", x$settings$num_samples, "posterior samples\n")
	invisible(x)
}
