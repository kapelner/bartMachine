##Checks of survival predictions: the concordance index, the Brier score with censoring weights, and predicted against Kaplan-Meier survival by risk group,
##computed by the engine (src/bart_checks.h)

##private: what a model predicts for new subjects: their survival at the times, and the hazards up to their own times
predicted_survival = function(object, new_data, time, times, log_scale){
	if (inherits(object, "bartMachineSurvival")){
		return(bart_discrete_survival_cpp(unname(predict(object, new_data)$survival), object$times, time, times))
	}
	hazard = -regression_scores(object, prepare_prediction_data(object, new_data), if (log_scale) bart_log_response_cpp(time) else time, rep(Inf, length(time)))$ln_density
	list(survival = unname(bart_machine_aft_survival(object, new_data, times, log_scale = log_scale)$survival), hazard = hazard, hazard_variance = hazard)
}

##private: the same for the subjects of every fold of the training data, by the engine
held_out_survival = function(object, response, folds, times, log_scale, seed, verbose){
	if (!inherits(object, "bartMachineSurvival")){
		return(held_out_of_model(object, folds, seed, times = times, log_time = log_scale, verbose = verbose))
	}
	settings = wrapper_settings(object$settings, object$X, "time")
	bart_held_out_survival_cpp(wrapper_columns(object$X, allow_missing = settings$arguments$use_missing_data), nrow(object$X), response$time, response$event,
		settings$options, settings$prior, object$times, folds, max(folds), as.integer(seed), times, as.integer(bart_machine_num_cores()), verbose)
}

##private: the times and event indicators of the training data
survival_response = function(object, log_scale){
	if (inherits(object, "bartMachineSurvival")){
		return(list(time = as.numeric(object$time), event = as.integer(object$event)))
	}
	upper = object$additions$upper
	if (any(is.finite(upper) & upper > object$y)){
		stop("check_survival_predictions() needs times that are observed or right-censored: this model has interval-censored ones.", call. = FALSE)
	}
	list(time = if (log_scale) bart_exp_cpp(object$y) else object$y, event = as.integer(is.finite(upper)))
}

#' Checks of Survival Predictions
#'
#' @description
#' Checks how well a survival model predicts subjects it was not fitted to, in three ways:
#' \describe{
#'   \item{discrimination}{Harrell's concordance index: of the pairs of subjects for which it is known who had the event first, the share for which the model
#'     predicted so. 0.5 is no better than chance, 1 is perfect.}
#'   \item{overall accuracy}{the Brier score at each time, the mean squared difference between the predicted survival probability and whether the subject
#'     was still free of the event, with inverse probability of censoring weights; smaller is better. It is compared with that of the Kaplan-Meier estimate as
#'     everyone's prediction.}
#'   \item{calibration}{the average predicted survival of groups of subjects with similar risk against their Kaplan-Meier estimate, and their numbers of
#'     events against those that the model expects.}
#' }
#'
#' @details
#' \strong{Which predictions are used.} By default the training subjects are divided into \code{k_folds} folds, and each fold is predicted by a model with
#' the settings of \code{object} (and one chain, unless \code{num_chains} was set) fitted to the others. With \code{new_data}, \code{new_time} and \code{new_event} the model itself
#' predicts these subjects, which must not be those it was fitted to. A discrete-time model keeps its grid of times in every fold.
#'
#' \strong{Risk.} The curves of two subjects can cross, so a subject has no single risk. The score used for the concordance index and the risk
#' groups is the area under its predicted survival curve up to the last of \code{times}, the restricted mean survival time.
#'
#' \strong{Censoring.} The weights of the Brier score (Graf et al. 1999) are 1 over the Kaplan-Meier estimate of the probability of not being censored yet, so
#' they assume that censoring depends neither on the event nor on the predictors. The concordance index leaves out the pairs that censoring makes undecided, so
#' its value depends somewhat on the amount of censoring. Censoring at the time of an event counts as after it.
#'
#' \strong{Expected events.} The expected number of events of a group is the sum over its subjects of the predicted cumulative hazard up to their own times. For the
#' right model the difference from the observed number has the mean 0 and a known variance, which gives the \eqn{z} statistic (positive: more events than
#' predicted). The \eqn{p}-values take the predictions as given, so they are approximate. The confidence intervals of the Kaplan-Meier estimates are on the
#' log(-log) scale, from Greenwood's variance.
#'
#' Competing risks and recurrent events are not supported.
#'
#' @param object A model of \code{\link{bart_machine_survival}}, or a regression model of \code{\link{bartMachine}} with right-censored survival times (built with
#'   \code{censored}; see \code{\link{bart_machine_aft_survival}}).
#' @param new_data,new_time,new_event Subjects that the model was not fitted to: a data frame of the covariates, the times (on the original scale, not their
#'   logarithms), and whether each had the event (1 or \code{TRUE}) or was censored. \code{NULL} (the default): out-of-fold predictions of the training data.
#' @param times The times at which the curves are compared. By default, for a discrete-time model at most 50 times of its grid, for others at most 50 of the times of events,
#'   none above the 90\% quantile of all times: later, few subjects are left and the censoring weights are unstable.
#' @param num_groups The number of risk groups, of about equally many subjects.
#' @param log_scale For a model of \code{\link{bartMachine}}: whether its response is the logarithm of the time.
#' @param k_folds,folds_vec The number of folds, or the fold of each training subject.
#' @param conf_level The level of the confidence intervals.
#' @param seed The seed of the folds and of their models; \code{NULL} draws one from \proglang{R}'s random number generator.
#' @param plot If \code{TRUE}, draws the two plots on the active device: the Brier scores, and the survival curves of the risk groups.
#' @param verbose If \code{TRUE}, prints progress.
#'
#' @return A list of class ``bartMachine_check'', printed as its first two tables, with
#' \describe{
#'   \item{\code{summary}}{a data frame with a row per measure and the columns \code{measure}, \code{estimate}, \code{lower} and \code{upper}:
#'     \code{concordance}, with an interval from the jackknife; \code{integrated_brier}, the average Brier score from 0 to the last of the times;
#'     \code{integrated_brier_km}, that of the Kaplan-Meier estimate; and \code{scaled_brier}, 1 minus their ratio: the share of the error that the model
#'     removes, 0 or less if it is no better than ignoring the covariates.}
#'   \item{\code{risk_groups}}{a data frame with a row per group, from the highest risk to the lowest, and one for all subjects: \code{group}, the
#'     number \code{n}, the \code{observed} and \code{expected} events, the \code{statistic} and its \code{p_value}.}
#'   \item{\code{brier}}{a data frame with the Brier score at each \code{time} (\code{brier}), that of the Kaplan-Meier estimate (\code{brier_km}) and \code{scaled_brier}.}
#'   \item{\code{curves}}{a data frame with a row per \code{group} and \code{time}: the average \code{predicted} survival, the Kaplan-Meier estimate
#'     (\code{observed}), its interval and the number \code{at_risk}.}
#'   \item{\code{survival}}{the predicted survival, a row per subject and a column per time.}
#'   \item{\code{folds}}{the fold of each training subject (\code{NULL} with new data).}
#'   \item{\code{plot}}{a list of the plots \code{brier} and \code{risk_groups} (\pkg{ggplot2} objects).}
#' }
#'
#' @references
#' Crowson CS, Atkinson EJ, Therneau TM (2016). Assessing Calibration of Prognostic Risk Scores. \emph{Statistical Methods in Medical Research}, 25(4), 1692--1706.
#' \doi{10.1177/0962280213497434}
#'
#' Graf E, Schmoor C, Sauerbrei W, Schumacher M (1999). Assessment and Comparison of Prognostic Classification Schemes for Survival Data.
#' \emph{Statistics in Medicine}, 18(17--18), 2529--2545.
#'
#' Harrell FE, Lee KL, Mark DB (1996). Multivariable Prognostic Models: Issues in Developing Models, Evaluating Assumptions and Adequacy, and Measuring and Reducing Errors.
#' \emph{Statistics in Medicine}, 15(4), 361--387.
#'
#' @seealso \code{\link{bart_machine_survival}}, \code{\link{bart_machine_aft_survival}}, \code{\link{check_calibration}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' event_time = rexp(300, exp(2 * X$x1 - 1))
#' censoring_time = rexp(300, 0.3)
#' time = ceiling(4 * pmin(event_time, censoring_time)) / 4
#' fit = bart_machine_survival(X, time, event_time <= censoring_time, seed = 1)
#' check_survival_predictions(fit, seed = 1)
#' }
#' @export
check_survival_predictions = function(object, new_data = NULL, new_time = NULL, new_event = NULL, times = NULL, num_groups = 3, log_scale = TRUE, k_folds = 5, folds_vec = NULL,
		conf_level = 0.95, seed = NULL, plot = TRUE, verbose = FALSE){
	discrete = inherits(object, "bartMachineSurvival")
	if (discrete && object$type != "survival"){
		stop("check_survival_predictions() is for one type of event: it does not support competing risks or recurrent events.", call. = FALSE)
	}
	if (!discrete){
		assert_class(object, "bartMachine")
		check_model(object, multiclass_ok = TRUE)
		if (is.null(object$additions$upper) && !isTRUE(object$additions$censored)){
			stop("check_survival_predictions() needs a model of bart_machine_survival(), or one of bartMachine() built with censored.", call. = FALSE)
		}
	}
	assert_numeric(times, lower = .Machine$double.eps, finite = TRUE, any.missing = FALSE, min.len = 1, sorted = TRUE, unique = TRUE, null.ok = TRUE)
	assert_int(num_groups, lower = 1)
	assert_flag(log_scale)
	assert_number(conf_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_int(seed, null.ok = TRUE)
	assert_flag(plot)
	assert_flag(verbose)
	given = c(is.null(new_data), is.null(new_time), is.null(new_event))
	if (any(given) && !all(given)){
		stop("Give new_data, new_time and new_event together.", call. = FALSE)
	}
	seed = seed_or_from_r(seed)
	folds = NULL
	if (is.null(new_data)){
		need_training_rows(object, "check_survival_predictions()")
		response = survival_response(object, log_scale)
		folds = check_folds(folds_vec, k_folds, length(response$time), seed)
	} else {
		assert_data_frame(new_data, min.rows = 1)
		assert_numeric(new_time, lower = 0, finite = TRUE, any.missing = FALSE, len = nrow(new_data))
		if (length(new_event) != nrow(new_data) || anyNA(new_event) || !all(new_event %in% c(0, 1))){
			stop("new_event must be 1 (or TRUE) for an event and 0 for a censored time, for each row of new_data.", call. = FALSE)
		}
		response = list(time = as.numeric(new_time), event = as.integer(new_event))
	}
	if (!any(response$event == 1)){
		stop("There are no events, so there is nothing to compare the predictions with.", call. = FALSE)
	}
	if (is.null(times)){
		times = bart_times_to_check_cpp(if (discrete) object$times else numeric(0), response$time, response$event)
	}
	times = as.numeric(times)
	h = if (is.null(folds)) predicted_survival(object, new_data, response$time, times, log_scale) else
		held_out_survival(object, response, folds, times, log_scale, seed, verbose)
	e = bart_survival_checks_cpp(h$survival, times, response$time, response$event, h$hazard, h$hazard_variance, as.integer(num_groups), conf_level)
	estimates = data.frame(measure = c("concordance", "integrated_brier", "integrated_brier_km", "scaled_brier"), estimate = c(e$concordance[1], e$integrated),
		lower = c(e$concordance[2], NA, NA, NA), upper = c(e$concordance[3], NA, NA, NA), stringsAsFactors = FALSE)
	G = nrow(e$by_group)
	labels = if (G == 1) "all subjects" else paste0(seq_len(G), c(" (highest risk)", rep("", G - 2), " (lowest risk)"))
	risk_groups = rbind(if (G > 1) cbind(group = labels, e$by_group, stringsAsFactors = FALSE), cbind(group = "all", e$all, stringsAsFactors = FALSE))
	curves = cbind(group = factor(rep(labels, each = length(times)), levels = labels), time = rep(times, G), e$curves)
	out = structure(list(summary = estimates, risk_groups = risk_groups, brier = e$brier, curves = curves, survival = h$survival, folds = folds,
		plot = list(brier = brier_plot(e$brier), risk_groups = risk_groups_plot(curves, conf_level)),
		title = paste0("Survival predictions of ", length(response$time), " subjects (", e$all$observed, " events), ",
			if (is.null(folds)) "new to the model" else paste0("out of fold (", max(folds), " folds)")), tables = c("summary", "risk_groups")), class = "bartMachine_check")
	if (plot){
		for (one in out$plot){
			print(one)
		}
	}
	out
}

#' Print a Check of a Model
#'
#' @description
#' Prints the main tables of the result of \code{\link{check_survival_predictions}}, \code{\link{check_causal_assumptions}} or (regression, count and hurdle models) \code{\link{check_calibration}}.
#' @param x An object of class ``bartMachine_check''.
#' @param digits The number of significant digits. Without it, the tests of \code{\link{check_calibration}} have those of other data frames (\code{getOption("digits")}).
#' @param \dots Not used.
#' @return The object, invisibly.
#' @author Adam Kapelner
#' @export
print.bartMachine_check = function(x, digits = 3, ...){
	if (is.data.frame(x)){ #of check_calibration(); rows or columns of it are an ordinary data frame
		print.data.frame(x, digits = if (missing(digits)) NULL else digits)
		groups = attr(x, "coverage_by_prediction")
		if (!is.null(groups)){
			cat("\nshare of the responses in the ", format(100 * attr(x, "coverage_level")), "% prediction interval, by the size of the prediction:\n", sep = "")
			print(groups, digits = digits, row.names = FALSE)
		}
		return(invisible(x))
	}
	cat(x$title, "\n", sep = "")
	for (name in x$tables){
		if (!is.null(x[[name]])){
			cat("\n", gsub("_", " ", name), ":\n", sep = "")
			print(x[[name]], digits = digits, row.names = FALSE)
		}
	}
	invisible(x)
}

##private: the Brier score over time with that of the Kaplan-Meier estimate
brier_plot = function(brier){
	both = data.frame(time = rep(brier$time, 2), value = c(brier$brier, brier$brier_km),
		prediction = factor(rep(c("model", "Kaplan-Meier"), each = nrow(brier)), levels = c("model", "Kaplan-Meier")))
	ggplot2::ggplot(both, ggplot2::aes(x = time, y = value, color = prediction, linetype = prediction)) +
		ggplot2::geom_line() +
		ggplot2::geom_point(size = 0.8) +
		ggplot2::scale_color_manual(values = c("blue", "black")) +
		ggplot2::expand_limits(y = 0) +
		ggplot2::labs(title = "Assessment of Survival Predictions\nBrier score with censoring weights (smaller is better)", x = "Time", y = "Brier Score", color = NULL, linetype = NULL)
}

##private: the predicted survival of the risk groups against their Kaplan-Meier estimates
risk_groups_plot = function(curves, conf_level){
	ggplot2::ggplot(curves, ggplot2::aes(x = time)) +
		ggplot2::geom_ribbon(data = curves[!is.na(curves$lower), ], ggplot2::aes(ymin = lower, ymax = upper), fill = "gray80") +
		ggplot2::geom_step(ggplot2::aes(y = observed)) +
		ggplot2::geom_step(ggplot2::aes(y = predicted), color = "blue") +
		ggplot2::facet_wrap(~ group) +
		ggplot2::coord_cartesian(ylim = c(0, 1)) +
		ggplot2::labs(title = paste0("Assessment of Survival by Risk Group\nPredicted (blue), Kaplan-Meier with ", format(100 * conf_level), "% intervals"),
			x = "Time", y = "Survival Probability")
}
