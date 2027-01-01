##Posterior predictive checks: simulated responses against the data on chosen statistics. The replicates and the built-in statistics are the engine's
##(src/bart_checks.h); a user's function is called here.

##the built-in statistics, in the order of bart::SampleStatistic
PREDICTIVE_STATISTICS = c("mean", "variance", "skewness", "min", "max", "share_zeros")

##private: simulated responses of the training rows by the model itself, a column per posterior draw used
in_sample_replicates = function(object, kind, num_draws, seed){
	num_draws = as.integer(num_draws)
	if (kind == "count"){
		means = predict(object, keep_draws = TRUE)$mean_draws
		return(bart_count_replicates_cpp(means, as.numeric(object$dispersion), num_draws, seed))
	}
	if (kind == "hurdle"){
		return(bart_some_draws_cpp(predict(object, keep_draws = TRUE, seed = seed)$predictive_draws, num_draws))
	}
	design = training_design_rows(object)
	if (is.null(object$additions)){
		return(bart_normal_replicates_cpp(posterior_draws(object, design), matrix(object$fit$kept_sigsqs, nrow = 1), models_log_response(object), num_draws, seed))
	}
	post = additions_posterior(object, design)
	if (has_nonparametric_errors(object)) bart_error_replicates_cpp(object$fit$forest, object$fit$augmented, post$draws, num_draws, seed) else
		bart_normal_replicates_cpp(post$draws, post$noise_variance, models_log_response(object), num_draws, seed)
}

##private: the statistics argument as a named list of names of built-in statistics and functions
statistics_to_check = function(statistics, kind, y){
	if (is.null(statistics)){
		statistics = if (kind == "regression") c("variance", "skewness", "min", "max", if (any(y == 0)) "share_zeros") else c("share_zeros", "variance", "skewness", "max")
	}
	if (is.function(statistics)){
		statistics = list(statistic = statistics)
	}
	statistics = as.list(statistics)
	if (length(statistics) == 0){
		stop("statistics is empty: give names of statistics or functions.", call. = FALSE)
	}
	names_given = if (is.null(names(statistics))) rep("", length(statistics)) else names(statistics)
	for (s in seq_along(statistics)){
		if (is.character(statistics[[s]])){
			assert_choice(statistics[[s]], PREDICTIVE_STATISTICS, .var.name = "statistics")
			if (names_given[s] == "") names_given[s] = statistics[[s]]
		} else if (!is.function(statistics[[s]])){
			stop("statistics must have names of statistics (", paste(PREDICTIVE_STATISTICS, collapse = ", "), ") or functions of a vector of responses.", call. = FALSE)
		} else if (names_given[s] == ""){
			names_given[s] = paste0("statistic_", s)
		}
	}
	setNames(statistics, make.unique(names_given))
}

##private: a statistic (a name or a function) of every column
statistic_of_columns = function(x, statistic, name){
	if (is.character(statistic)){
		return(bart_column_statistics_cpp(x, match(statistic, PREDICTIVE_STATISTICS) - 1L))
	}
	vapply(seq_len(ncol(x)), function(g){
		value = statistic(x[, g])
		if (!(is.numeric(value) || is.logical(value)) || length(value) != 1){
			stop("The statistic \"", name, "\" must return one number for a vector of responses.", call. = FALSE)
		}
		as.numeric(value)
	}, 0)
}

#' Posterior Predictive Checks
#'
#' @description
#' Simulates new responses for the training records from a fitted model, one set for each posterior draw, and compares a statistic of each set, such as
#' the share of zeros or the maximum, with the same statistic of the observed responses. A statistic of the data that lies far from those of the simulated
#' sets shows a feature that the model does not reproduce. The checks matter most for counts and responses with many zeros: a Poisson model of
#' overdispersed counts simulates too few zeros and too small a variance.
#'
#' @details
#' With \code{predictions = "in_sample"} (the default) the responses are simulated from the model itself at its training records, as is usual for posterior predictive
#' checks. The model has seen the data it is compared with, so these checks are conservative: \eqn{p}-values near 0 are strong evidence of a misfit, but
#' those in the middle are weak evidence of a good one, and a statistic that the model fits directly (the mean) cannot fail at all.
#' With \code{predictions = "out_of_fold"} the responses of each fold are simulated from a model fitted to the other folds, which is stricter and costs \code{k_folds}
#' fits. The simulated sets then also include the errors of these models, of fewer records. In simulations with 300 records the two found the same misfits about equally often, and neither
#' rejected right models much more often than stated (\code{calibration/model_diagnostics/} in the repository).
#'
#' The choice of the statistic matters more than its \eqn{p}-value. Choose one that is important for the use of the model and that it has no parameter for:
#' for example the share of zeros for a Poisson model, or the maximum if large responses matter.
#'
#' Classification models are refused, since the share of a level says little; see \code{\link{check_calibration}}. So are quantile models, whose errors are a
#' device and not a model of the response, and models of censored responses, whose observed values are not comparable with simulated ones.
#'
#' @param bart_machine A regression model of \code{\link{bartMachine}}, or a model of \code{\link{bart_machine_count}} or \code{\link{bart_machine_hurdle}},
#'   with its training data.
#' @param statistics The statistics: any of \code{"mean"}, \code{"variance"}, \code{"skewness"}, \code{"min"}, \code{"max"} and \code{"share_zeros"}, a
#'   function that takes a vector of responses and returns a number, or a named list of both. By default the share of zeros, variance, skewness and
#'   maximum for count and hurdle models, and variance, skewness, minimum and maximum for regression models (with the share of zeros if there are any).
#' @param predictions \code{"in_sample"} (the default) or \code{"out_of_fold"}.
#' @param k_folds,folds_vec For out-of-fold predictions: the number of folds, or the fold of each training row.
#' @param num_draws The largest number of simulated sets: evenly spaced posterior draws are used if the model has more.
#' @param conf_level The level of the intervals of the simulated statistics.
#' @param seed The seed of the simulation (and of the folds and their models); \code{NULL} draws one from \proglang{R}'s random number generator.
#' @param plot If \code{TRUE}, draws a histogram of the simulated values of each statistic, with a line at the observed one, on the active device.
#' @param verbose If \code{TRUE}, prints progress.
#'
#' @return A data frame with a row per statistic and the columns \code{statistic}, \code{observed} (its value for the data), \code{mean}, \code{lower} and
#' \code{upper} (the mean and the central interval of the simulated values), \code{p_value} (twice the smaller of the shares of simulated values
#' at least as large and at least as small as the observed one, at most 1; it is 0 if no simulated value is as extreme), and \code{num_draws}, with the attributes
#' \code{"replicated"}, a matrix of the simulated values (a row per draw, a column per statistic), and \code{"plot"}, the plot (a \pkg{ggplot2} object).
#'
#' @references
#' Gelman A, Meng XL, Stern H (1996). Posterior Predictive Assessment of Model Fitness via Realized Discrepancies. \emph{Statistica Sinica}, 6(4), 733--760.
#'
#' Bayarri MJ, Berger JO (2000). P Values for Composite Null Models. \emph{Journal of the American Statistical Association}, 95(452), 1127--1142.
#' \doi{10.1080/01621459.2000.10474309}
#'
#' @seealso \code{\link{check_calibration}}, \code{\link{bart_machine_count}}, \code{\link{bart_machine_hurdle}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' y = rnbinom(300, mu = exp(1 + X$x1), size = 1)
#'
#' #the Poisson model has too few zeros and too small a variance
#' poisson = bart_machine_count(X, y, seed = 1)
#' check_posterior_predictive(poisson, seed = 1)
#' negative_binomial = bart_machine_count(X, y, family = "negative_binomial", seed = 1)
#' check_posterior_predictive(negative_binomial, seed = 1)
#'
#' #a statistic of one's own
#' above_10 = function(y) mean(y > 10)
#' check_posterior_predictive(poisson, statistics = list(above_10 = above_10), seed = 1)
#' }
#' @export
check_posterior_predictive = function(bart_machine, statistics = NULL, predictions = "in_sample", k_folds = 5, folds_vec = NULL, num_draws = 1000,
		conf_level = 0.95, seed = NULL, plot = TRUE, verbose = FALSE){
	what = "check_posterior_predictive()"
	kind = kind_for_checks(bart_machine, what)
	if (kind == "classes"){
		stop(what, " is for regression, count and hurdle models: for the probabilities of a classification model see check_calibration().", call. = FALSE)
	}
	if (kind == "regression" && !is.null(bart_machine$additions$upper)){
		stop(what, " does not support censored responses, whose observed values are not comparable with simulated ones: see check_calibration().", call. = FALSE)
	}
	need_training_rows(bart_machine, what)
	assert_choice(predictions, c("in_sample", "out_of_fold"))
	assert_int(num_draws, lower = 2)
	assert_number(conf_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_int(seed, null.ok = TRUE)
	assert_flag(plot)
	assert_flag(verbose)
	y = as.numeric(if (kind == "regression") response_on_prediction_scale(bart_machine) else bart_machine$y)
	statistics = statistics_to_check(statistics, kind, y)
	seed = seed_or_from_r(seed)
	n = length(y)
	replicated = if (predictions == "in_sample") in_sample_replicates(bart_machine, kind, num_draws, seed) else {
		folds = check_folds(folds_vec, k_folds, n, seed)
		held_out = if (kind == "regression") held_out_of_model else held_out_of_wrapper
		held_out(bart_machine, folds, seed, num_replicates = num_draws, verbose = verbose)$replicates
	}
	observed = vapply(names(statistics), function(s) statistic_of_columns(matrix(y, ncol = 1), statistics[[s]], s), 0)
	values = vapply(names(statistics), function(s) statistic_of_columns(replicated, statistics[[s]], s), numeric(ncol(replicated)))
	values = matrix(values, ncol = length(statistics), dimnames = list(NULL, names(statistics))) #also of a single simulated set
	if (anyNA(observed) || anyNA(values)){
		stop("These statistics are not defined for the data or for a simulated set: ", paste(names(statistics)[is.na(observed) | colSums(is.na(values)) > 0], collapse = ", "), ".", call. = FALSE) #same bits: a count of missing values
	}
	checks = vapply(seq_along(statistics), function(s) bart_predictive_check_cpp(observed[[s]], values[, s], conf_level), numeric(4))
	out = data.frame(statistic = names(statistics), observed = unname(observed), mean = checks[1, ], lower = checks[2, ], upper = checks[3, ], p_value = checks[4, ],
		num_draws = nrow(values), stringsAsFactors = FALSE)
	attr(out, "replicated") = values
	attr(out, "plot") = posterior_predictive_plot(out, values)
	if (plot){
		print(attr(out, "plot"))
	}
	out
}

##private: a histogram of the simulated values of each statistic with a line at the observed one
posterior_predictive_plot = function(checks, values){
	panel = paste0(checks$statistic, " (p = ", format(round(checks$p_value, 3), trim = TRUE), ")")
	panel = factor(panel, levels = unique(panel))
	#bars of our own, so that a statistic whose simulated values are all equal has one too
	bars = do.call(rbind, lapply(seq_along(panel), function(s){
		v = values[, s]
		width = if (max(v) > min(v)) (max(v) - min(v)) / 30 else max(abs(v[1]), 1) / 50
		bin = pmin(floor((v - min(v)) / width), 29)
		counts = table(bin)
		data.frame(panel = panel[s], x = min(v) + (as.numeric(names(counts)) + 0.5) * width, value = as.vector(counts), width = width)
	}))
	ggplot2::ggplot(bars, ggplot2::aes(x = x, y = value, width = width)) +
		ggplot2::geom_col(fill = "gray70", color = "white", linewidth = 0.2) +
		ggplot2::geom_vline(data = data.frame(panel = panel, observed = checks$observed), ggplot2::aes(xintercept = observed), color = "blue", linewidth = 1) +
		ggplot2::facet_wrap(~ panel, scales = "free") +
		ggplot2::labs(title = "Posterior Predictive Checks\nSimulated values, with the observed one in blue", x = "Value of the Statistic", y = "Number of Draws")
}
