##Calibration of a model's predictions on records it was not fitted to (check_calibration), the log predictive density, and what the checks of a model share. The
##fits to the folds and all numbers are the engine's (src/bart_held_out.h and src/bart_checks.h); R checks the arguments, shapes the results and draws.

##private: the folds of n rows as 1, ..., K
check_folds = function(folds_vec, k_folds, n, seed){
	assert_integerish(folds_vec, any.missing = FALSE, len = n, null.ok = TRUE)
	assert_number(k_folds, lower = 2) #Inf: leave-one-out
	folds_vec = check_or_draw_folds(folds_vec, if (k_folds == Inf) n else k_folds, n, seed)
	folds = sort(unique(folds_vec))
	if (length(folds) < 2){
		stop("folds_vec must have at least two folds.", call. = FALSE)
	}
	match(folds_vec, folds)
}

##private: the training data as the prediction functions take them (prepare_prediction_data): the model matrix with the linear covariates and the group codes as
##its attributes
training_design_rows = function(bart_machine){
	x = training_predictors(bart_machine)
	storage.mode(x) = "double"
	additions = bart_machine$additions
	if (!is.null(additions$linear)){
		attr(x, "linear") = as.matrix(bart_machine$X_additions[, additions$linear$names, drop = FALSE]) + 0
	}
	if (!is.null(additions$group)){
		attr(x, "groups") = group_codes(additions, bart_machine$X_additions[[additions$group$name]])
	}
	x
}

##private: the out-of-fold predictions of a regression or binary classification model by the engine (bart::held_out), every model with one chain, so that the
##result does not depend on the number of cores
held_out_of_model = function(bart_machine, folds, seed, num_replicates = 0L, times = numeric(0), log_time = TRUE, verbose = FALSE){
	x = training_design_rows(bart_machine)
	augment = if (is.null(bart_machine$additions)) list() else additions_for_engine(bart_machine$additions, x, bart_machine$y)
	bart_held_out_cpp(matrix(as.numeric(x), nrow(x), ncol(x)), engine_response(bart_machine), refit_settings(bart_machine, one_chain = TRUE),
		prior_variance_settings(bart_machine), augment, models_log_response(bart_machine),
		if (is_soft(bart_machine)) 0.1 else NA_real_, folds, max(folds), as.integer(num_replicates), as.integer(seed), as.numeric(times), log_time,
		as.integer(bart_machine_num_cores()), verbose)
}

##private: the same for a count or hurdle model
held_out_of_wrapper = function(object, folds, seed, num_replicates = 0L, verbose = FALSE){
	settings = wrapper_settings(object$settings, object$X)
	columns = wrapper_columns(object$X, allow_missing = settings$arguments$use_missing_data)
	n = nrow(object$X)
	cores = as.integer(bart_machine_num_cores())
	if (inherits(object, "bartMachineCount")){
		return(bart_held_out_counts_cpp(columns, n, as.numeric(object$y), count_exposure(object$exposure, n), settings$options, object$family == "negative_binomial",
			object$prior_sd, as.numeric(object$dispersion_prior), folds, max(folds), as.integer(num_replicates), as.integer(seed), cores, verbose))
	}
	bart_held_out_hurdle_cpp(columns, n, as.numeric(object$y), settings$options, settings$prior, object$log_transform, folds, max(folds), as.integer(num_replicates),
		as.integer(seed), cores, verbose)
}

##private: the predictive distributions of a regression model at prepared rows, at the responses y (as modelled) or in (y, upper]: the distribution function
##below and at y, and the log density, on the scale of the response that the user gave; joint: also the covariance of the statistics of the tests of check_calibration()
regression_scores = function(bart_machine, prepared, y, upper = numeric(0), joint = FALSE){
	cores = as.integer(bart_machine_num_cores())
	if (is.null(bart_machine$additions)){
		scores = bart_normal_scores_cpp(posterior_draws(bart_machine, prepared), matrix(bart_machine$fit$kept_sigsqs, nrow = 1), as.numeric(y), as.numeric(upper), cores, joint)
	} else {
		post = additions_posterior(bart_machine, prepared)
		scores = if (has_nonparametric_errors(bart_machine)) bart_error_scores_cpp(bart_machine$fit$forest, bart_machine$fit$augmented, post$draws, as.numeric(y), cores, joint) else
			bart_normal_scores_cpp(post$draws, post$noise_variance, as.numeric(y), as.numeric(upper), cores, joint)
	}
	if (models_log_response(bart_machine)){ #y is log(y), whose density times 1 / y is that of y
		scores$ln_density = scores$ln_density - y
	}
	scores
}

##private: the probabilities of the levels (columns) at prepared rows of a classification model
level_probabilities = function(bart_machine, prepared){
	if (identical(bart_machine$pred_type, "multiclass")){
		bart_multiclass_probabilities_cpp(bart_machine$fit, prepared, multiclass_engine_args(bart_machine)$num_mc, as.integer(bart_machine_num_cores()), FALSE)$mean
	} else if (bart_machine$pred_type == "ordinal"){
		additions_posterior(bart_machine, prepared)$class_probs
	} else {
		first = posterior_mean(bart_machine, prepared)
		cbind(first, 1 - first)
	}
}

##private: their posterior draws: a function of the number of a level that gives a matrix with a row per row and a column per draw
level_probability_draws = function(bart_machine, prepared){
	if (bart_machine$pred_type == "classification"){
		first = posterior_draws(bart_machine, prepared)
		return(function(l) if (l == 1) first else 1 - first)
	}
	draws = if (bart_machine$pred_type == "ordinal") additions_posterior(bart_machine, prepared, class_draws = TRUE)$class_draws else
		bart_multiclass_probabilities_cpp(bart_machine$fit, prepared, multiclass_engine_args(bart_machine)$num_mc, as.integer(bart_machine_num_cores()), TRUE)$draws
	function(l) matrix(draws[, , l], nrow(prepared))
}

##private: out-of-fold probabilities of the levels
held_out_probabilities = function(bart_machine, folds, seed, verbose){
	cores = as.integer(bart_machine_num_cores())
	if (bart_machine$pred_type == "classification"){
		first = held_out_of_model(bart_machine, folds, seed, verbose = verbose)$mean
		return(cbind(first, 1 - first))
	}
	settings = refit_settings(bart_machine, one_chain = TRUE)
	settings$seed = as.integer(seed)
	x = training_predictors(bart_machine)
	storage.mode(x) = "double"
	if (bart_machine$pred_type == "ordinal"){
		p = bart_ordinal_cross_validate_cpp(x, settings, ordinal_parts(bart_machine), folds, max(folds), cbind(bart_machine$k, bart_machine$alpha, bart_machine$num_trees),
			cores, verbose)
		return(matrix(p, nrow(x), length(bart_machine$y_levels)))
	}
	a = multiclass_engine_args(bart_machine)
	bart_multiclass_held_out_cpp(x, as.integer(bart_machine$y) - 1L, settings, a$num_classes, a$method, a$class_order, a$reference, folds, a$num_mc, cores)
}

##private: regression_scores() for a count or hurdle model at rows of data
wrapper_scores = function(object, new_data, y, exposure = NULL, joint = FALSE){
	cores = as.integer(bart_machine_num_cores())
	if (inherits(object, "bartMachineCount")){
		means = predict(object, new_data, exposure = exposure, keep_draws = TRUE)$mean_draws
		return(bart_count_scores_cpp(means, as.numeric(object$dispersion), as.numeric(y), cores, joint))
	}
	bart_hurdle_scores_cpp(object$zero_model, object$positive_model, object$log_transform, object$features, wrapper_new_columns(object, new_data), nrow(new_data),
		as.numeric(y), cores, joint)
}

##private: the model as the checks of the predictions take it: its kind ("regression", "classes", "count" or "hurdle"). Stops for all others
kind_for_checks = function(object, what){
	if (inherits(object, "bartMachineCount") || inherits(object, "bartMachineHurdle")){
		return(if (inherits(object, "bartMachineCount")) "count" else "hurdle")
	}
	if (inherits(object, "bartMachineSurvival")){
		stop(what, " does not support survival models: see check_survival_predictions().", call. = FALSE)
	}
	if (!inherits(object, "bartMachine")){
		stop(what, " is for models of bartMachine(), bart_machine_count() and bart_machine_hurdle(); this object has the class \"", class(object)[1], "\".", call. = FALSE)
	}
	check_model(object, multiclass_ok = TRUE, soft_ok = TRUE)
	stop_if_quantile(object, what, "it models one quantile, not the distribution of the response. The share of held-out responses below it is k_fold_cv(..., quantile = )$share_below.")
	if (object$pred_type == "regression") "regression" else "classes"
}

##private: need_training_data() for the count and hurdle models too
need_training_rows = function(object, what){
	if (!inherits(object, "bartMachine") && nrow(object$X) == 0){
		stop(what, " needs the training data, which a model loaded from a file does not have: rebuild the model.", call. = FALSE)
	}
	need_training_data(object, what)
}

##private: stops where prepare_prediction_data() would leave rows out with a warning, as every new row has to keep its response
stop_if_incomplete = function(bart_machine, new_data){
	if (!isTRUE(bart_machine$use_missing_data) && is.null(bart_machine$x_j_bar) && anyNA(new_data)){
		stop("new_data has rows with missing values, which this model cannot predict: leave them out.", call. = FALSE)
	}
}

##private: the new responses and rows as the checks take them
check_new_responses = function(object, kind, new_data, new_y, new_exposure = NULL, new_y_upper = NULL){
	assert_data_frame(new_data, min.rows = 1)
	if (length(new_y) != nrow(new_data) || anyNA(new_y)){
		stop("new_y must have a value, not missing, for each row of new_data.", call. = FALSE)
	}
	if (kind == "classes"){
		absent = setdiff(as.character(new_y), object$y_levels)
		if (length(absent)){
			stop("new_y has levels the model was not trained on: ", paste(absent, collapse = ", "), ".", call. = FALSE)
		}
	} else {
		assert_numeric(new_y, finite = TRUE, lower = if (kind == "regression") -Inf else 0)
		if (kind == "count" && any(new_y != floor(new_y))){
			stop("new_y must have whole numbers: the model is of counts.", call. = FALSE)
		}
	}
	if (kind == "regression" && models_log_response(object) && any(new_y <= 0)){
		stop("new_y must be positive: the model is one of log(y).", call. = FALSE)
	}
	assert_numeric(new_y_upper, any.missing = FALSE, len = length(new_y), null.ok = TRUE)
	if (!is.null(new_y_upper) && (kind != "regression" || !has_censored_response(object) || any(new_y_upper < new_y))){
		stop("new_y_upper is for models built with censored or y_upper, and must not be below new_y.", call. = FALSE)
	}
	if (!is.null(new_exposure) && kind != "count"){
		stop("new_exposure is for count models.", call. = FALSE)
	}
	invisible(NULL)
}

##private: the predictions at new_data, or out-of-fold ones of the training data: the scores of regression_scores() and the predicted means (kinds "regression", "count"
##and "hurdle"; as modelled) or the probabilities of the levels (kind "classes"), with the responses y (as modelled), the folds (NULL for new data) and, for a model of
##bartMachine(), the prepared rows. joint: for new data, which one model predicts, also what the tests of check_calibration() need to allow for it: in the scores the covariance
##of their statistics, and for kind "classes" the draws of level_probability_draws()
predictions_to_check = function(object, kind, new_data, new_y, new_exposure, new_y_upper, k_folds, folds_vec, seed, verbose, what, joint = FALSE){
	if (is.null(new_data) != is.null(new_y)){
		stop("Give new_data and new_y together.", call. = FALSE)
	}
	wrapper = kind %in% c("count", "hurdle")
	if (!is.null(new_data)){
		check_new_responses(object, kind, new_data, new_y, new_exposure, new_y_upper)
		if (wrapper){
			mean = if (kind == "count") predict(object, new_data, exposure = new_exposure)$summary$y_hat else predict(object, new_data)$summary$y_hat
			return(list(scores = wrapper_scores(object, new_data, new_y, new_exposure, joint), mean = mean, y = new_y))
		}
		stop_if_incomplete(object, new_data)
		prepared = prepare_prediction_data(object, new_data)
		if (kind == "classes"){
			return(list(probabilities = with_levels(level_probabilities(object, prepared), object), y = new_y, design = prepared,
				draws = if (joint) level_probability_draws(object, prepared)))
		}
		modelled = if (models_log_response(object)) bart_log_response_cpp(as.numeric(new_y)) else as.numeric(new_y)
		return(list(scores = regression_scores(object, prepared, modelled, if (is.null(new_y_upper)) numeric(0) else new_y_upper, joint),
			mean = as.numeric(posterior_mean(on_modelled_scale(object), prepared)), y = modelled, design = prepared))
	}
	need_training_rows(object, what)
	folds = check_folds(folds_vec, k_folds, length(object$y), seed)
	if (kind == "classes"){
		return(list(probabilities = with_levels(held_out_probabilities(object, folds, seed, verbose), object), y = object$y, folds = folds))
	}
	held_out = if (wrapper) held_out_of_wrapper(object, folds, seed, verbose = verbose) else held_out_of_model(object, folds, seed, verbose = verbose)
	list(scores = held_out$scores, mean = held_out$mean, y = as.numeric(object$y), folds = folds)
}

##private: probabilities (n x K) with the names of the levels
with_levels = function(probabilities, bart_machine){
	dimnames(probabilities) = list(NULL, bart_machine$y_levels)
	probabilities
}

#' Calibration of a Model's Predictions
#'
#' @description
#' Checks whether the probabilities that a model predicts mean what they say, on records that the model was not fitted to.
#' For a classification model (binary, multiclass or ordinal), records given a probability of 0.3 should have the outcome about 30\% of the time.
#' For a regression, count or hurdle model, each new response should be an ordinary draw from its predictive distribution, so that a central prediction
#' interval of \emph{every} level contains the share of the responses that it states, not only the one of 95\%.
#'
#' @details
#' \strong{Which predictions are used.} Predictions of the training data by the model itself look better than they are. So by default the training data are
#' divided into \code{k_folds} folds, and each fold is predicted by a model with the settings of \code{bart_machine} (and one chain, unless \code{num_chains} was set) fitted to the others.
#' A count model's default \code{prior_sd} comes from all of its counts, and the models of the folds keep it, so held-out counts have a slight influence on that one setting.
#' With \code{new_data} and \code{new_y} the model itself predicts these data, which must not be those it was fitted to, and nothing is refitted.
#'
#' \strong{Classification.} The plot shows the observed share of each level against its predicted probability, for groups of about equally many records
#' with similar probabilities; points on the dashed line are calibrated. For a binary model it is the probability of the first level of the model
#' (\code{"1"} for levels 0 and 1, as in \code{\link{predict.bartMachine}}), for other models there is a panel per level.
#' For each of these levels there are two tests. \code{location} compares the number of records with the level with the sum of their probabilities;
#' a positive statistic means that the level is more frequent than predicted. \code{spread} is Spiegelhalter's test; a positive statistic means
#' that the probabilities are too extreme (too close to 0 and 1), a negative one that they are too cautious.
#'
#' \strong{Regression, counts and hurdle models.} The check uses the probability integral transform (PIT) of each response: the share of its predictive
#' distribution that lies below it. For the right distribution the PITs are uniform between 0 and 1. The plot has their histogram and the
#' coverage of the central intervals of all levels. A histogram with high ends (coverage below the line) shows intervals that are too narrow; one with a hump in the
#' middle (coverage above the line), intervals that are too wide; one that slopes, predictions that are too low or too high on the whole. The tests are the
#' components of Neyman's smooth test of uniformity: \code{location} (positive: responses above their predictions), \code{spread} (positive:
#' intervals too narrow, negative: too wide), \code{skewness}, and \code{omnibus}, the sum of their squares. A fifth test, \code{coverage}, is for small and large predictions
#' separately: the records are divided into \code{num_groups} groups by the size of their held-out prediction, and the shares of the responses in the central interval of \code{coverage_level} are compared
#' between them (Pearson's \eqn{\chi^2} test that they are equal; \code{spread} tells whether all intervals are too narrow or too wide). The third panel of the plot shows them. All of it is about the
#' predictive distribution of the model, whatever its errors: normal, heteroskedastic, nonparametric, or on the logarithmic scale
#' (\code{response_transform = "log"}). Where the distribution function jumps at a response (counts, the zeros of a hurdle model) and where a response is
#' censored, the PIT is drawn uniformly from the interval of its possible values, which keeps it uniform for the right distribution (Smith 1985); it depends on
#' \code{seed} then. For a censored response this assumes that censoring is unrelated to the response, given the predictors.
#' With random intercepts, a record whose group is also in the other folds is predicted with that group's intercept, else as one of a new group.
#'
#' Quantile models have no predictive distribution and are refused, as are survival models, for which see \code{\link{check_survival_predictions}}.
#'
#' @section How to read the tests:
#' With many records a test finds deviations too small to matter, so judge their size from the plot. The \eqn{p}-values take the predictions as
#' given; out-of-fold predictions come from models fitted to fewer rows than \code{bart_machine}, and share most of them, so the \eqn{p}-values are
#' approximate: with a right model they are rather too large (\code{calibration/model_diagnostics/} in the repository: of 60 simulated data sets each, the tests rejected 0 to 7\% at 5\%).
#'
#' All tests but \code{coverage} are averages over the records. Intervals that are too wide for some records and too narrow for others can have the right coverage on the whole, as
#' those of a model with constant variance do when the noise grows with the mean. \code{coverage} and the attribute \code{"coverage_by_prediction"} look at small and large
#' predictions separately: if the shares differ clearly from \code{coverage_level} in opposite directions, fit \code{heteroskedastic = TRUE}. A group with few records is uncertain,
#' as its interval shows. For a noise that changes with a predictor but not with the prediction see \code{\link{check_assumption_homoskedasticity}}, or compute the coverage by that
#' column: \code{tapply(abs(2 * attr(check, "pit") - 1) <= 0.9, X$x1 > 0.5, mean)}. For errors of the mean see \code{\link{check_systematic_error_regions}}.
#' A model can also be calibrated and useless: one that predicts the overall share for every record is. Compare models by the errors of
#' \code{\link{k_fold_cv}} or by \code{\link{log_predictive_density}}.
#'
#' @param bart_machine A model of \code{\link{bartMachine}} (regression or classification), \code{\link{bart_machine_count}} or \code{\link{bart_machine_hurdle}}.
#' @param new_data,new_y Data that the model was not fitted to: a data frame with the predictors, and the responses. \code{NULL} (the default):
#'   out-of-fold predictions of the training data.
#' @param new_exposure For a count model: the exposures of \code{new_data} (1 each by default).
#' @param new_y_upper For a model built with \code{censored} or \code{y_upper}: the upper ends of \code{new_y}, \code{Inf} for a right-censored response.
#'   By default, all of \code{new_y} is taken as observed.
#' @param k_folds The number of folds (\code{Inf}: leave-one-out).
#' @param folds_vec The fold of each training row, instead of random folds.
#' @param num_bins The number of groups of the plot for classification, and of bars of the histogram.
#' @param num_groups Regression, counts and hurdle models: the number of groups by the size of the prediction (fewer if many predictions are equal).
#' @param coverage_level The level of the prediction intervals whose coverage is given by group.
#' @param conf_level The level of the intervals and bands of the plot, which say how uncertain the shares are.
#' @param seed The seed of the folds, their models and the randomized PITs; \code{NULL} draws one from \proglang{R}'s random number generator.
#' @param plot If \code{TRUE}, draws the plot on the active device.
#' @param verbose If \code{TRUE}, prints progress.
#'
#' @return A data frame with a row per test (for classification, per level and test) and the columns \code{level} (classification only), \code{test}, \code{statistic}
#' (standard normal if the model is right; \eqn{\chi^2_3} for \code{omnibus}, and \eqn{\chi^2} with a degree of freedom less than groups for \code{coverage}), \code{df}, \code{p_value} and \code{n}, with the attributes
#' \describe{
#'   \item{\code{"plot"}}{the plot (a \pkg{ggplot2} object).}
#'   \item{\code{"folds"}}{the fold of each training row (not with \code{new_data}).}
#'   \item{\code{"bins"}}{(classification) a data frame of the points of the plot: \code{level}, the mean \code{predicted} probability and
#'     the \code{observed} share, its Wilson interval \code{lower} and \code{upper}, and the number of records \code{n}.}
#'   \item{\code{"calibration_error"}}{(classification) for each level, the mean absolute distance of the points from the dashed line, weighted by their
#'     records (the expected calibration error). It is above 0 for a calibrated model too, by chance.}
#'   \item{\code{"p_hat"}}{(classification) the held-out probabilities, a column per level.}
#'   \item{\code{"pit"}}{(others) the PIT of each response.}
#'   \item{\code{"histogram"}}{(others) a data frame of the bars of the histogram: \code{from}, \code{to}, their \code{density}, and the central interval
#'     \code{lower}, \code{upper} of the density of a bar if the model is right.}
#'   \item{\code{"coverage"}}{(others) a data frame with the \code{coverage} of the central intervals of each \code{level} (0.01, ..., 0.99) and its Wilson interval.}
#'   \item{\code{"coverage_by_prediction"}}{(others) a data frame with a row per group: the smallest and the largest prediction \code{from}, \code{to} (the mean; of a model of the logarithm of the response the
#'     median, in the unit of the response), \code{n}, the \code{coverage} of the intervals of \code{"coverage_level"}, another attribute, and its Wilson interval \code{lower}, \code{upper}. It is printed below the tests.}
#' }
#'
#' @references
#' Czado C, Gneiting T, Held L (2009). Predictive Model Assessment for Count Data. \emph{Biometrics}, 65(4), 1254--1261. \doi{10.1111/j.1541-0420.2009.01191.x}
#'
#' Gneiting T, Balabdaoui F, Raftery AE (2007). Probabilistic Forecasts, Calibration and Sharpness. \emph{Journal of the Royal Statistical Society: Series B}, 69(2),
#' 243--268. \doi{10.1111/j.1467-9868.2007.00587.x}
#'
#' Neyman J (1937). ``Smooth Test'' for Goodness of Fit. \emph{Skandinavisk Aktuarietidskrift}, 20, 149--199.
#'
#' Smith JQ (1985). Diagnostic Checks of Non-standard Time Series Models. \emph{Journal of Forecasting}, 4(3), 283--291. \doi{10.1002/for.3980040305}
#'
#' Spiegelhalter DJ (1986). Probabilistic Prediction in Patient Management and Clinical Trials. \emph{Statistics in Medicine}, 5(5), 421--433.
#' \doi{10.1002/sim.4780050506}
#'
#' @seealso \code{\link{check_posterior_predictive}}, \code{\link{check_assumption_error_normality}}, \code{\link{calc_prediction_intervals}}, \code{\link{k_fold_cv}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#'
#' #the noise grows with x1, which the first model does not know
#' y = 3 * X$x1 + rnorm(300, 0, 0.1 + 2 * X$x1)
#' check_calibration(bartMachine(X, y, seed = 1, verbose = FALSE), seed = 1)
#' check_calibration(bartMachine(X, y, heteroskedastic = TRUE, seed = 1, verbose = FALSE), seed = 1)
#'
#' #classification
#' label = factor(ifelse(runif(300) < pnorm(3 * X$x1 - 1.5), "yes", "no"), levels = c("yes", "no"))
#' calibration = check_calibration(bartMachine(X, label, seed = 1, verbose = FALSE), seed = 1)
#' attr(calibration, "bins")
#' }
#' @export
check_calibration = function(bart_machine, new_data = NULL, new_y = NULL, new_exposure = NULL, new_y_upper = NULL, k_folds = 5, folds_vec = NULL, num_bins = 10,
		num_groups = 4, coverage_level = 0.9, conf_level = 0.95, seed = NULL, plot = TRUE, verbose = FALSE){
	kind = kind_for_checks(bart_machine, "check_calibration()")
	assert_int(num_bins, lower = 2)
	assert_int(num_groups, lower = 1)
	assert_number(coverage_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_number(conf_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_int(seed, null.ok = TRUE)
	assert_flag(plot)
	assert_flag(verbose)
	seed = seed_or_from_r(seed)
	checked = predictions_to_check(bart_machine, kind, new_data, new_y, new_exposure, new_y_upper, k_folds, folds_vec, seed, verbose, "check_calibration()", joint = TRUE)
	n = length(checked$y)
	as_row = function(test, s) data.frame(test = test, statistic = s[["statistic"]], df = if (is.nan(s[["df"]])) NA_real_ else s[["df"]], p_value = s[["p_value"]], n = n, stringsAsFactors = FALSE)
	if (kind == "classes"){
		y_levels = bart_machine$y_levels
		shown = if (bart_machine$pred_type == "classification") y_levels[1] else y_levels #the other level of a binary model says the same
		by_level = lapply(shown, function(level) bart_probability_calibration_cpp(clamp_probability(checked$probabilities[, level]), as.numeric(as.character(checked$y) == level),
			as.integer(num_bins), conf_level, if (is.null(checked$draws)) matrix(0, 0, 0) else checked$draws(match(level, y_levels))))
		out = do.call(rbind, lapply(seq_along(shown), function(l){
			cbind(level = shown[l], rbind(as_row("location", by_level[[l]]$location), as_row("spread", by_level[[l]]$spread)), stringsAsFactors = FALSE)
		}))
		bins = do.call(rbind, lapply(seq_along(shown), function(l) cbind(level = shown[l], by_level[[l]]$bins, stringsAsFactors = FALSE)))
		attr(out, "bins") = bins
		attr(out, "calibration_error") = setNames(vapply(by_level, `[[`, 0, "error"), shown)
		attr(out, "p_hat") = checked$probabilities
		attr(out, "plot") = probability_calibration_plot(bins, shown, conf_level)
	} else {
		pit = bart_integral_transforms_cpp(checked$scores$below, checked$scores$at_most, seed, as.integer(num_bins), (1 : 99) / 100, conf_level,
			if (is.null(checked$folds)) checked$scores$covariance else numeric(0)) #new data: what the model has wrong is shared by all records
		by_prediction = bart_coverage_by_prediction_cpp(pit$pit, as.numeric(checked$mean), kind == "regression" && models_log_response(bart_machine), as.integer(num_groups),
			coverage_level, conf_level)
		out = rbind(do.call(rbind, lapply(c("location", "spread", "skewness", "omnibus"), function(test) as_row(test, pit[[test]]))), as_row("coverage", by_prediction$test))
		attr(out, "pit") = pit$pit
		attr(out, "histogram") = data.frame(from = (seq_len(num_bins) - 1) / num_bins, to = seq_len(num_bins) / num_bins, density = pit$density, lower = pit$density_lower,
			upper = pit$density_upper)
		attr(out, "coverage") = pit$coverage
		attr(out, "coverage_by_prediction") = by_prediction$groups
		attr(out, "coverage_level") = coverage_level
		attr(out, "plot") = pit_plot(attr(out, "histogram"), pit$coverage, by_prediction$groups, coverage_level, conf_level)
		class(out) = c("bartMachine_check", "data.frame") #to print the coverage by prediction too
	}
	attr(out, "folds") = checked$folds
	if (plot){
		print(attr(out, "plot"))
	}
	out
}

##private: probabilities that rounding has put just outside of [0, 1]
clamp_probability = function(p) pmin(pmax(as.numeric(p), 0), 1)

##private: the observed shares of the levels against their predicted probabilities
probability_calibration_plot = function(bins, y_levels, conf_level){
	bins$level = factor(bins$level, levels = y_levels)
	out = ggplot2::ggplot(bins, ggplot2::aes(x = predicted, y = observed)) +
		ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
		ggplot2::geom_line(color = "gray60") +
		ggplot2::geom_linerange(ggplot2::aes(ymin = lower, ymax = upper), color = "blue") +
		ggplot2::geom_point(color = "blue") +
		ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
		ggplot2::labs(title = paste0("Assessment of Calibration\nHeld-out probabilities, with ", format(100 * conf_level), "% intervals"),
			x = if (length(y_levels) == 1) paste0("Predicted Probability of \"", y_levels, "\"") else "Predicted Probability", y = "Observed Share")
	if (length(y_levels) > 1) out + ggplot2::facet_wrap(~ level) else out
}

##private: the histogram of the PITs, the coverage of all central intervals and that of one level by the size of the prediction, in one plot of three panels
pit_plot = function(histogram, coverage, by_prediction, coverage_level, conf_level){
	panels = c("Density of the PIT", "Share of the\nresponses in the central\ninterval of each level",
		paste0("Share of the\nresponses in the ", format(100 * coverage_level), "%\ninterval, by prediction"))
	of_panel = function(k) factor(panels[k], levels = panels)
	bars = data.frame(panel = of_panel(1), x = (histogram$from + histogram$to) / 2, value = histogram$density)
	band = data.frame(panel = of_panel(1), x = c(0, 1), lower = histogram$lower[1], upper = histogram$upper[1])
	curve = data.frame(panel = of_panel(2), x = coverage$level, value = coverage$coverage, lower = coverage$lower, upper = coverage$upper)
	groups = data.frame(panel = of_panel(3), x = (by_prediction$from + by_prediction$to) / 2, by_prediction)
	reference = data.frame(panel = of_panel(1 : 3), slope = c(0, 1, 0), value = c(1, 0, coverage_level))
	ggplot2::ggplot(bars, ggplot2::aes(x = x)) +
		ggplot2::geom_col(ggplot2::aes(y = value), fill = "gray70", color = "white", width = 1 / nrow(bars)) +
		ggplot2::geom_ribbon(data = band, ggplot2::aes(ymin = lower, ymax = upper), fill = "blue", alpha = 0.15) +
		ggplot2::geom_ribbon(data = curve, ggplot2::aes(ymin = lower, ymax = upper), fill = "blue", alpha = 0.15) +
		ggplot2::geom_line(data = curve, ggplot2::aes(y = value), color = "blue") +
		ggplot2::geom_linerange(data = groups, ggplot2::aes(ymin = lower, ymax = upper), color = "blue") +
		ggplot2::geom_segment(data = groups, ggplot2::aes(x = from, xend = to, y = coverage, yend = coverage), color = "blue") +
		ggplot2::geom_point(data = groups, ggplot2::aes(y = coverage), color = "blue") +
		ggplot2::geom_abline(data = reference, ggplot2::aes(slope = slope, intercept = value), linetype = "dashed") +
		ggplot2::geom_blank(data = transform(groups, value = coverage_level), ggplot2::aes(y = value)) + #keeps the dashed line in view
		ggplot2::facet_wrap(~ panel, scales = "free") +
		ggplot2::labs(title = paste0("Assessment of the Predictive Distribution\nHeld-out responses, with ", format(100 * conf_level), "% bands"),
			x = "PIT (left), Level of the Interval (middle), Prediction (right)", y = NULL)
}

#' Out-of-fold Log Predictive Density
#'
#' @description
#' Scores a model by the logarithm of the density (for a discrete response the probability) that it gives to responses it was not fitted to. A larger value is better. It rewards predictive
#' distributions that are both centered at the responses and as narrow as they can be while still covering them, so it compares models that have the same mean and different noise, such as a Poisson and a
#' negative binomial model of the same counts, or constant and changing variance, which the errors of \code{\link{k_fold_cv}} cannot tell apart.
#'
#' @details
#' Each fold of the training data is scored by a model with the settings of \code{bart_machine} (and one chain, unless \code{num_chains} was set) fitted to the others; with \code{new_data} and \code{new_y} the model itself is
#' scored on these data. The density is that of the posterior predictive distribution, averaged over the posterior draws, on the original scale of the response (also with \code{response_transform = "log"}).
#' For classification it is the predicted probability of the observed level, at least \eqn{10^{-15}}{1e-15}, so the mean is minus the log loss.
#' For a censored response it is the probability of the interval that the response is known to lie in.
#' For a hurdle model it is the probability of a zero, or the density of a positive response; that is not comparable with a model of counts or with one that gives zeros a density.
#'
#' \strong{Comparing models.} Models must have the same responses on the same scale and the same folds: give the same \code{folds_vec}, or the same \code{seed}. The standard error of a difference is much
#' smaller than the standard errors of both values suggest, as easy and difficult records are so for both models; compute it from the differences of the attribute \code{"pointwise"}, as in the example.
#'
#' The package does not offer WAIC or leave-one-out cross-validation by importance sampling (PSIS-LOO): they reweight the draws of the model of all the data, and the fit of BART follows single records so
#' closely that the weights can be unstable. Fitting the folds avoids that.
#'
#' @inheritParams check_calibration
#' @return A data frame with one row and the columns \code{log_density} (the sum over the records), \code{se} (its standard error, from the variation between records), \code{mean} (per record) and \code{n}, with the
#' attributes \code{"pointwise"}, the log density of each record, and \code{"folds"}, the fold of each training row (not with \code{new_data}).
#'
#' @references
#' Vehtari A, Gelman A, Gabry J (2017). Practical Bayesian Model Evaluation Using Leave-One-Out Cross-Validation and WAIC. \emph{Statistics and Computing}, 27(5), 1413--1432.
#' \doi{10.1007/s11222-016-9696-4}
#'
#' @seealso \code{\link{k_fold_cv}}, \code{\link{check_calibration}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' y = rnbinom(300, mu = exp(1 + X$x1), size = 1)
#' poisson = log_predictive_density(bart_machine_count(X, y, seed = 1), seed = 1)
#' negative_binomial_model = bart_machine_count(X, y, family = "negative_binomial", seed = 1)
#' negative_binomial = log_predictive_density(negative_binomial_model, seed = 1)
#' difference = attr(negative_binomial, "pointwise") - attr(poisson, "pointwise")
#' c(difference = sum(difference), se = sqrt(length(difference)) * sd(difference))
#' }
#' @export
log_predictive_density = function(bart_machine, new_data = NULL, new_y = NULL, new_exposure = NULL, new_y_upper = NULL, k_folds = 5, folds_vec = NULL, seed = NULL, verbose = FALSE){
	kind = kind_for_checks(bart_machine, "log_predictive_density()")
	assert_int(seed, null.ok = TRUE)
	assert_flag(verbose)
	checked = predictions_to_check(bart_machine, kind, new_data, new_y, new_exposure, new_y_upper, k_folds, folds_vec, seed_or_from_r(seed), verbose, "log_predictive_density()")
	pointwise = if (kind == "classes") bart_log_response_cpp(pmax(checked$probabilities[cbind(seq_along(checked$y), match(as.character(checked$y), bart_machine$y_levels))], 1e-15)) else
		checked$scores$ln_density
	score = bart_log_score_cpp(pointwise)
	out = data.frame(log_density = score[["sum"]], se = score[["se"]], mean = score[["mean"]], n = length(pointwise))
	attr(out, "pointwise") = pointwise
	attr(out, "folds") = checked$folds
	out
}
