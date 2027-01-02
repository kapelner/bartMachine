##discrete-time survival, competing risks and recurrent events (Sparapani et al. 2016, 2020a, 2020b): person-time expansions fitted by
##probit BART, all in the engine (src/bart_wrappers.h: fit_events, event_curves_at, hazard_ratio, fit_recurrent, recurrent_at)

#' Discrete-Time Survival and Competing Risks
#'
#' @description
#' Fits survival times with BART in discrete time, as \cite{Sparapani et al. (2016)} proposed and \code{surv.bart} in the package
#' \pkg{BART} does. The distinct times (or \code{num_time_points} quantiles of them) form a grid \eqn{t_1 < \dots < t_K}. Every subject
#' becomes a record for each grid time up to its own, with the response 1 at its time if it had the event there and 0 otherwise, and the
#' grid time as one more covariate (\code{time}). Probit BART of these records models the discrete hazard
#' \eqn{h(t_j | x) = P(T = t_j | T \ge t_j, x) = \Phi(f(t_j, x))}, so no proportional hazards are assumed. The survival function is
#' \eqn{S(t_j | x) = \prod_{l \le j} (1 - h(t_l | x))}, and every posterior draw of \eqn{f} gives one of \eqn{S}. The expansion, the fits
#' and all summaries are computed by the engine.
#'
#' \code{bart_machine_competing_risks} handles \eqn{C} competing events (\cite{Sparapani et al. 2020}, \code{crisk.bart} in \pkg{BART}):
#' model \eqn{c} gives the probability of event \eqn{c} at \eqn{t_j} for subjects at risk who had none of the events \eqn{1, \dots, c - 1}
#' there, fitted to their records. The likelihood is a product over the models, so their posteriors are independent and pairing their
#' draws gives draws of the joint posterior. The cumulative incidence of event \eqn{c} is \eqn{F_c(t_j) = \sum_{l \le j} S(t_{l-1}) h_c(t_l)}.
#'
#' Survival times must be positive. A censoring at the time of an event counts the censored subject as at risk at that time, as in
#' \pkg{BART}. With \code{num_time_points}, every time moves up to the next point of the grid. With \code{seed}, the model of the first
#' type of event has that seed and the others seeds derived from it.
#'
#' @param X A data frame of covariates; without missing values unless \code{use_missing_data = TRUE}.
#' @param time The positive survival or censoring times.
#' @param event For \code{bart_machine_survival}: 1 (or \code{TRUE}) for an event, 0 for a censored time.
#'   For \code{bart_machine_competing_risks}: 0 for a censored time and 1, ..., C for the type of event.
#' @param conf_level The posterior probability of the credible intervals.
#' @param ... Arguments of \code{\link{bartMachine}} for the models, as listed in \code{\link{bart_machine_causal}}; for
#'   \code{cov_prior_vec} and \code{interaction_constraints}, the column \code{time} comes after the covariates (see the Details there).
#' @param num_time_points If given, the grid is this many quantiles of the times instead of all distinct times, which makes the expanded
#'   data smaller (the number of records is the sum of the subjects' positions in the grid). It must be given by its full name.
#' @param wait If \code{FALSE}, the function returns at once and the models are built in the background: see \code{\link{bart_machine_progress}}.
#'
#' @return An object of class \code{bartMachineSurvival}, a list with the engine's models (\code{models}, one per type of event), their
#'   \code{features}, the grid (\code{times}), the expanded records (\code{person_time}: subject, position in the grid, response) and the
#'   data. Use \code{\link{predict.bartMachineSurvival}} for curves and summaries and \code{\link{bart_machine_hazard_ratio}} for hazard ratios.
#'
#' @references
#' Sparapani RA, Logan BR, McCulloch RE, Laud PW (2016). Nonparametric Survival Analysis Using Bayesian Additive Regression Trees (BART).
#' \emph{Statistics in Medicine}, 35(16), 2741--2753. \doi{10.1002/sim.6893}
#'
#' Sparapani RA, Logan BR, McCulloch RE, Laud PW (2020). Nonparametric Competing Risks Analysis Using Bayesian Additive Regression Trees.
#' \emph{Statistical Methods in Medical Research}, 29(1), 57--77. \doi{10.1177/0962280218822140}
#'
#' @seealso \code{\link{predict.bartMachineSurvival}}, \code{\link{bart_machine_hazard_ratio}}, \code{\link{bart_machine_recurrent}}
#'
#' @examples
#' \dontrun{
#' lung = survival::lung
#' lung = na.omit(lung[, c("time", "status", "age", "sex", "ph.ecog")])
#' X = lung[, c("age", "sex", "ph.ecog")]
#' surv = bart_machine_survival(X, lung$time, lung$status == 2, num_time_points = 20, seed = 1)
#' curves = predict(surv, X[1:2, ])
#' curves$median_survival
#' curves$rmst
#' }
#' @export
bart_machine_survival = function(X, time, event, conf_level = 0.95, ..., num_time_points = NULL, wait = TRUE){
	assert_atomic_vector(event, any.missing = FALSE)
	if (is.logical(event)){
		event = as.integer(event)
	}
	assert_integerish(event, lower = 0, upper = 1)
	fit_event_model(X, time, as.integer(event), num_time_points, conf_level, list(...), type = "survival", wait = wait)
}

#' @rdname bart_machine_survival
#' @export
bart_machine_competing_risks = function(X, time, event, conf_level = 0.95, ..., num_time_points = NULL, wait = TRUE){
	assert_integerish(event, lower = 0, any.missing = FALSE)
	if (max(event) < 2){
		stop("Competing risks need at least two types of event (codes 1, 2, ...); use bart_machine_survival() for one.", call. = FALSE)
	}
	fit_event_model(X, time, as.integer(event), num_time_points, conf_level, list(...), type = "competing_risks", wait = wait)
}

fit_event_model = function(X, time, event, num_time_points, conf_level, dots, type, wait){
	assert_flag(wait)
	X = own_data(X)
	settings = wrapper_settings(dots, X, "time")
	warn_of_added_columns(X, "time")
	columns = wrapper_columns(X, allow_missing = settings$arguments$use_missing_data)
	assert_numeric(time, lower = 0, any.missing = FALSE, len = nrow(X))
	assert_int(num_time_points, lower = 2, null.ok = TRUE)
	assert_number(conf_level, lower = 0, upper = 1)
	if (length(event) != nrow(X)){
		stop("event must have a value for each row of X.", call. = FALSE)
	}
	fit = bart_events_fit_cpp(columns, nrow(X), as.numeric(time), event, settings$options, settings$prior,
		if (is.null(num_time_points)) 0L else as.integer(num_time_points), as.integer(bart_machine_num_cores()), background = !wait)
	complete = function(fit, built) structure(list(models = fit$models, features = fit$features, times = fit$times, num_events = length(fit$models), type = type, X = X,
		time = time, event = event, person_time = data.frame(subject = fit$records$subject + 1L, time_position = fit$records$time_position,
			y = fit$records$y), conf_level = conf_level, settings = settings_as_built(settings$arguments, built),
		counts = list(subjects = nrow(X), records = length(fit$records$y), censored = sum(event == 0), events = tabulate(event, length(fit$models)))), #same bits: a count, exact
		class = "bartMachineSurvival")
	complete_or_background(wait, fit, complete, models = if (max(event) > 1) paste0("event_", seq_len(max(event))))
}

#' Survival Curves, Cumulative Incidence and Summaries
#'
#' @description
#' The posterior of the survival function of a \code{\link{bart_machine_survival}} or \code{\link{bart_machine_competing_risks}} model at
#' every time of its grid for rows of covariates, and of the median survival time and the restricted mean survival time (RMST); for
#' competing risks also the cumulative incidence of each type of event. The engine predicts the rows in blocks of at most about 10^7
#' posterior draws, so that memory stays bounded.
#'
#' @details
#' The median survival time of a draw is the first grid time at which its survival is 1/2 or less (\code{Inf} if there is none). The RMST up
#' to \eqn{\tau} is the area under the survival step function (\eqn{S(t_{j-1})} on \eqn{[t_{j-1}, t_j)}) from 0 to \eqn{\tau}.
#'
#' @param object An object of class \code{bartMachineSurvival}.
#' @param new_data A data frame with the covariates; by default those the model was fitted to.
#' @param conf_level The posterior probability of the credible intervals.
#' @param rmst_horizon \eqn{\tau}, the end of the restricted mean; by default the last time of the grid, and at most that.
#' @param keep_draws If \code{TRUE}, the result also holds the posterior draws of the median and RMST of every row.
#' @param ... Ignored.
#'
#' @return A list with
#'   \item{times}{The grid.}
#'   \item{survival, survival_lower, survival_upper}{Matrices with a row per row of \code{new_data} and a column per grid time: the posterior
#'     mean of \eqn{S(t | x)} and its credible interval.}
#'   \item{incidence, incidence_lower, incidence_upper}{For competing risks: arrays (row, time, type of event) of the cumulative incidence.}
#'   \item{average_survival}{A data frame of the average survival curve over the rows (time, estimate, lower, upper), and for competing
#'     risks \code{average_incidence}, the same for each type of event.}
#'   \item{median_survival}{A data frame with the posterior median and credible interval of the median survival time of each row.}
#'   \item{rmst}{A data frame with the posterior mean, standard deviation and credible interval of the RMST of each row.}
#'   \item{average_rmst}{The same for the average RMST over the rows.}
#' @examples
#' \dontrun{
#' lung = survival::lung
#' lung = na.omit(lung[, c("time", "status", "age", "sex", "ph.ecog")])
#' X = lung[, c("age", "sex", "ph.ecog")]
#' surv = bart_machine_survival(X, lung$time, lung$status == 2, num_time_points = 20, seed = 1)
#' surv
#' new_data = data.frame(age = 60, sex = c(1, 2), ph.ecog = 1)
#' curves = predict(surv, new_data, rmst_horizon = 500)
#' curves$median_survival
#' curves$rmst
#' }
#' @export
predict.bartMachineSurvival = function(object, new_data = object$X, conf_level = object$conf_level, rmst_horizon = NULL, keep_draws = FALSE, ...){
	columns = wrapper_new_columns(object, new_data)
	assert_number(conf_level, lower = 0, upper = 1)
	assert_number(rmst_horizon, lower = 0, null.ok = TRUE)
	assert_flag(keep_draws)
	n = nrow(new_data)
	times = object$times
	K = length(times)
	C = object$num_events
	cores = as.integer(bart_machine_num_cores())
	e = bart_event_curves_cpp(object$models, object$features, times, columns, n, if (is.null(rmst_horizon)) NA_real_ else rmst_horizon, conf_level, cores)
	G = ncol(e$rmst)
	by_row = function(m){
		m = t(m)
		colnames(m) = format(times)
		m
	}
	curve_frame = function(draws){
		s = bart_summarize_rows_cpp(draws, conf_level, as.integer(bart_machine_num_cores()))
		data.frame(time = times, estimate = s$mean, lower = s$lower, upper = s$upper)
	}
	out = list(times = times, survival = by_row(e$survival_mean), survival_lower = by_row(e$survival_lower), survival_upper = by_row(e$survival_upper),
		average_survival = curve_frame(e$average_survival))
	if (C > 1){
		incidence_array = function(m){
			a = array(NA_real_, c(n, K, C), dimnames = list(NULL, format(times), paste0("event_", seq_len(C))))
			for (cause in seq_len(C)){
				a[, , cause] = t(m[, (cause - 1L) * n + seq_len(n), drop = FALSE])
			}
			a
		}
		out$incidence = incidence_array(e$incidence_mean)
		out$incidence_lower = incidence_array(e$incidence_lower)
		out$incidence_upper = incidence_array(e$incidence_upper)
		out$average_incidence = do.call(rbind, lapply(seq_len(C), function(cause){
			cbind(event = cause, curve_frame(e$average_incidence[, (cause - 1L) * G + seq_len(G), drop = FALSE]))
		}))
	}
	out$median_survival = data.frame(estimate = e$median_estimate, lower = e$median_lower, upper = e$median_upper)
	out$rmst = summary_frame(bart_summarize_rows_cpp(e$rmst, conf_level, as.integer(bart_machine_num_cores())))
	out$average_rmst = summary_frame(bart_summarize_rows_cpp(e$average_rmst, conf_level, as.integer(bart_machine_num_cores()))) #averaged in the engine, the same bits on every platform
	out$rmst_horizon = if (is.null(rmst_horizon)) times[K] else min(rmst_horizon, times[K])
	if (keep_draws){
		out$median_draws = e$median
		out$rmst_draws = e$rmst
	}
	out
}

#' Hazard Ratios from a Discrete-Time Survival Model
#'
#' @description
#' The posterior of the ratio of the average hazards of two sets of rows at each time of the grid, as in \cite{Sparapani et al. (2016)}:
#' \eqn{HR(t) = \bar{h}_1(t) / \bar{h}_0(t)}, where \eqn{\bar{h}_a(t)} is the average of the hazard \eqn{h(t | x)} over the rows of
#' \code{new_data_1} or \code{new_data_0}. Typically the two are the same data with a covariate set to two values (e.g. a treatment to 1
#' and to 0). Since the model does not assume proportional hazards, the ratio can change with time; the \code{"average"} row is the ratio
#' of the hazards summed over the grid. Computed by the engine.
#'
#' @param object An object of class \code{bartMachineSurvival}; for competing risks, the hazard of \code{event} is compared.
#' @param new_data_1,new_data_0 Data frames with the covariates of the two sets.
#' @param event For competing risks, the type of event.
#' @param conf_level The posterior probability of the credible intervals.
#'
#' @return A data frame with a row per grid time and a last row \code{"average"}: the posterior mean and median of the ratio and its
#'   credible interval.
#'
#' @examples
#' \dontrun{
#' lung = survival::lung
#' lung = na.omit(lung[, c("time", "status", "age", "sex", "ph.ecog")])
#' X = lung[, c("age", "sex", "ph.ecog")]
#' surv = bart_machine_survival(X, lung$time, lung$status == 2, num_time_points = 20, seed = 1)
#' #women (sex = 2) against men (sex = 1), the other covariates as they are
#' women = X
#' women$sex = 2
#' men = X
#' men$sex = 1
#' hazard_ratio = bart_machine_hazard_ratio(surv, women, men)
#' tail(hazard_ratio)
#' }
#' @export
bart_machine_hazard_ratio = function(object, new_data_1, new_data_0, event = 1L, conf_level = object$conf_level){
	assert_class(object, "bartMachineSurvival")
	if (object$type == "recurrent"){
		stop("Hazard ratios are for survival and competing risks models.", call. = FALSE)
	}
	assert_int(event, lower = 1, upper = object$num_events)
	assert_number(conf_level, lower = 0, upper = 1)
	h = bart_hazard_ratio_cpp(object$models, object$features, object$times, wrapper_new_columns(object, new_data_1, "new_data_1"), nrow(new_data_1),
		wrapper_new_columns(object, new_data_0, "new_data_0"), nrow(new_data_0), as.integer(event), conf_level, as.integer(bart_machine_num_cores()))
	data.frame(time = c(format(object$times), "average"), estimate = h$mean, median = h$median, lower = h$lower, upper = h$upper)
}

#' @rdname predict.bartMachineSurvival
#' @param x An object of class \code{bartMachineSurvival}.
#' @export
print.bartMachineSurvival = function(x, ...){
	what = switch(x$type, survival = "discrete-time survival", competing_risks = "competing risks", recurrent = "recurrent events")
	cat("bartMachine ", what, " model: n = ", x$counts$subjects, " subjects, ", x$counts$records, " person-time records, ",
		length(x$times), " grid times from ", format(min(x$times)), " to ", format(max(x$times)), "\n", sep = "")
	if (x$type == "recurrent"){
		cat(x$counts$events, "events\n")
	} else {
		cat(paste0(x$counts$censored, " censored; events: ", paste(x$counts$events, collapse = ", ")), "\n")
	}
	cat("models:", length(x$models), "probit BART fits with", x$settings$num_trees, "trees and", x$settings$num_samples, "posterior samples\n")
	invisible(x)
}

#' Recurrent Events
#'
#' @description
#' Fits recurrent events in discrete time with BART, as \cite{Sparapani et al. (2020)} proposed and \code{recur.bart} in \pkg{BART} does.
#' The grid is the distinct event and end-of-follow-up times (or \code{num_time_points} quantiles of them). Every subject has a record for
#' each grid time up to the end of its follow-up, with the response 1 if it had an event there. Besides the covariates, the records carry
#' the grid time (\code{time}), the number of the subject's earlier events (\code{num_previous}) and the time since its last event or since
#' 0 (\code{time_since}), so the intensity \eqn{P(\mathrm{event~at~} t_j | \mathrm{history}, x) = \Phi(f(t_j, N(t_j-), v(t_j), x))} can depend
#' on the history. Fitted and summarized by the engine.
#'
#' @param X A data frame of covariates, a row per subject; without missing values unless \code{use_missing_data = TRUE}.
#' @param event_times A list with a numeric vector of event times for each subject (empty for none), increasing; at most one event of a
#'   subject in each interval of the grid.
#' @param end_time The end of each subject's follow-up; no event may be after it.
#' @param conf_level The posterior probability of the credible intervals.
#' @param ... Arguments of \code{\link{bartMachine}} for the model, as listed in \code{\link{bart_machine_causal}}; for
#'   \code{cov_prior_vec} and \code{interaction_constraints}, the columns \code{time}, \code{num_previous} and \code{time_since} come
#'   after the covariates (see the Details there).
#' @param num_time_points If given, the grid is this many quantiles of the times, and every time moves up to the next grid point. It
#'   must be given by its full name.
#' @param wait If \code{FALSE}, the function returns at once and the model is built in the background: see \code{\link{bart_machine_progress}}.
#'
#' @return An object of class \code{bartMachineRecurrent} (and \code{bartMachineSurvival}). Use \code{\link{predict.bartMachineRecurrent}}.
#'
#' @references
#' Sparapani RA, Rein LE, Tarima SS, Jackson TA, Meurer JR (2020). Non-Parametric Recurrent Events Analysis with BART and an Application to
#' the Hospital Admissions of Patients with Diabetes. \emph{Biostatistics}, 21(1), 69--85. \doi{10.1093/biostatistics/kxy032}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 200
#' X = data.frame(x = runif(n))
#' end_time = sample(20:60, n, replace = TRUE)
#' event_times = lapply(seq_len(n), function(i) which(runif(end_time[i]) < pnorm(-2 + X$x[i])))
#' recurrent = bart_machine_recurrent(X, event_times, end_time, seed = 1)
#' head(predict(recurrent)$expected_events)
#' }
#' @export
bart_machine_recurrent = function(X, event_times, end_time, conf_level = 0.95, ..., num_time_points = NULL, wait = TRUE){
	assert_flag(wait)
	X = own_data(X)
	settings = wrapper_settings(list(...), X, c("time", "num_previous", "time_since"))
	warn_of_added_columns(X, c("time", "num_previous", "time_since"))
	columns = wrapper_columns(X, allow_missing = settings$arguments$use_missing_data)
	assert_list(event_times, len = nrow(X))
	assert_numeric(end_time, lower = 0, any.missing = FALSE, len = nrow(X))
	assert_int(num_time_points, lower = 2, null.ok = TRUE)
	assert_number(conf_level, lower = 0, upper = 1)
	h = histories(event_times)
	fit = bart_recurrent_fit_cpp(columns, nrow(X), h$offsets, h$times, as.numeric(end_time), settings$options, settings$prior,
		if (is.null(num_time_points)) 0L else as.integer(num_time_points), as.integer(bart_machine_num_cores()), background = !wait)
	complete = function(fit, built) structure(list(models = fit$models, features = fit$features, times = fit$times, num_events = 1L, type = "recurrent", X = X,
		event_times = event_times, end_time = end_time, person_time = data.frame(subject = fit$records$subject + 1L,
			time_position = fit$records$time_position, y = fit$records$y, num_previous = fit$records$num_previous, time_since = fit$records$time_since),
		conf_level = conf_level, settings = settings_as_built(settings$arguments, built),
		counts = list(subjects = nrow(X), records = length(fit$records$y), events = sum(fit$records$y))), class = c("bartMachineRecurrent", "bartMachineSurvival")) #same bits: a count of 0/1 responses, exact
	complete_or_background(wait, fit, complete)
}

##private: the histories as the engine takes them
histories = function(event_times){
	for (i in seq_along(event_times)){
		if (length(event_times[[i]]) && (!is.numeric(event_times[[i]]) || anyNA(event_times[[i]]))){
			stop("event_times[[", i, "]] must be numbers.", call. = FALSE)
		}
	}
	list(offsets = as.integer(c(0L, cumsum(lengths(event_times)))), times = as.numeric(unlist(event_times))) #same bits: integer offsets
}

#' Intensities and Expected Numbers of Recurrent Events
#'
#' @description
#' For subjects with given covariates and histories, the posterior of the intensity (the probability of an event) at every grid time of
#' their follow-up, and of its running sum, the expected number of events up to that time given the history (the cumulative intensity of
#' \cite{Sparapani et al. 2020}). Computed by the engine.
#'
#' @param object An object of class \code{bartMachineRecurrent}.
#' @param new_data,event_times,end_time The covariates, histories and ends of follow-up of the subjects; by default those the model was
#'   fitted to. The intensity at a time depends on the events before it.
#' @param conf_level The posterior probability of the credible intervals.
#' @param ... Ignored.
#'
#' @return A list with \code{records}, a data frame with a row per subject and grid time of its follow-up (subject, time, the posterior
#'   mean and interval of the intensity and of the cumulative intensity), and \code{expected_events}, a data frame with the posterior mean,
#'   standard deviation and interval of the cumulative intensity of each subject at its end of follow-up.
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 200
#' X = data.frame(x = runif(n))
#' end_time = sample(20:60, n, replace = TRUE)
#' event_times = lapply(seq_len(n), function(i) which(runif(end_time[i]) < pnorm(-2 + X$x[i])))
#' recurrent = bart_machine_recurrent(X, event_times, end_time, seed = 1)
#' #two new subjects followed up to time 40,
#' #the first with events at times 5 and 18, the second with none
#' pred = predict(recurrent, data.frame(x = c(0.2, 0.8)),
#'   event_times = list(c(5, 18), numeric(0)), end_time = c(40, 40))
#' pred$expected_events
#' head(pred$records)
#' }
#' @export
predict.bartMachineRecurrent = function(object, new_data = object$X, event_times = object$event_times, end_time = object$end_time,
		conf_level = object$conf_level, ...){
	columns = wrapper_new_columns(object, new_data)
	assert_list(event_times, len = nrow(new_data))
	assert_numeric(end_time, lower = 0, any.missing = FALSE, len = nrow(new_data))
	assert_number(conf_level, lower = 0, upper = 1)
	h = histories(event_times)
	r = bart_recurrent_predict_cpp(object$models[[1]], object$features, object$times, columns, nrow(new_data), h$offsets, h$times,
		as.numeric(end_time), conf_level, as.integer(bart_machine_num_cores()))
	list(records = data.frame(subject = r$records$subject + 1L, time = object$times[r$records$time_position], num_previous = r$records$num_previous,
			time_since = r$records$time_since, y = r$records$y, intensity = r$intensity$mean,
			intensity_lower = r$intensity$lower, intensity_upper = r$intensity$upper, cumulative = r$cumulative$mean,
			cumulative_lower = r$cumulative$lower, cumulative_upper = r$cumulative$upper),
		expected_events = summary_frame(r$expected_events))
}

#' Survival Curves of an Accelerated Failure Time Model
#'
#' @description
#' For a model built with \code{censored} or \code{y_upper} (a censored regression of the survival time or, usually, of its logarithm: an
#' accelerated failure time model, see \code{\link{build_bart_machine}}), the posterior of the survival function at given times for rows of
#' covariates, and of the median survival time and the restricted mean survival time (RMST), as \code{\link{predict.bartMachineSurvival}}
#' gives them for discrete-time models. Computed by the engine.
#'
#' @details
#' In every posterior draw the response is normal with the draw's mean \eqn{f(x)} and noise variance (\eqn{\sigma^2}, or \eqn{s^2(x)} for a
#' heteroskedastic model), so \eqn{S(t \mid x) = 1 - \Phi((h(t) - f(x)) / \sigma)} with \eqn{h = \log} if the response is the log-time
#' (\code{log_scale = TRUE}) and the identity if it is the time. The median survival time of a draw is \eqn{\exp(f(x))} (or \eqn{f(x)}); the
#' RMST up to \eqn{\tau} is the area under \eqn{S} from 0 to \eqn{\tau} by the trapezoid rule at 0, the given times before \eqn{\tau} and
#' \eqn{\tau}, so a finer grid of times gives a more exact RMST.
#'
#' @param bart_machine A model of class ``bartMachine'' built with \code{censored} or \code{y_upper}.
#' @param new_data A data frame with the columns of the training data.
#' @param times The times at which to evaluate the survival function: increasing, positive if \code{log_scale}.
#' @param log_scale \code{TRUE} if the model's response is the logarithm of the survival time, \code{FALSE} if it is the time itself.
#' @param conf_level The posterior probability of the credible intervals.
#' @param rmst_horizon \eqn{\tau}; by default the last of \code{times}.
#' @param keep_draws If \code{TRUE}, also the draws of the median and RMST of every row.
#'
#' @return A list as \code{\link{predict.bartMachineSurvival}} gives: \code{times}, \code{survival}, \code{survival_lower} and
#'   \code{survival_upper} (a row per row of \code{new_data}, a column per time), \code{average_survival}, \code{median_survival},
#'   \code{rmst}, \code{average_rmst} and \code{rmst_horizon}.
#'
#' @seealso \code{\link{build_bart_machine}}, \code{\link{bart_machine_survival}}
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 300
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' log_t = 1 + X$x1 + rnorm(n, 0, 0.5)
#' log_c = log(runif(n, 1, 15))
#' fit = build_bart_machine(X, pmin(log_t, log_c), censored = log_t > log_c)
#' curves = bart_machine_aft_survival(fit, X[1:3, ], times = c(1, 2, 4, 8))
#' curves$survival
#' }
#' @export
bart_machine_aft_survival = function(bart_machine, new_data, times, log_scale = TRUE, conf_level = 0.95, rmst_horizon = NULL, keep_draws = FALSE){
	assert_class(bart_machine, "bartMachine")
	assert_data_frame(new_data, min.rows = 1)
	assert_numeric(times, any.missing = FALSE, min.len = 1, sorted = TRUE, unique = TRUE)
	assert_flag(log_scale)
	assert_number(conf_level, lower = 0, upper = 1)
	assert_number(rmst_horizon, lower = .Machine$double.eps, null.ok = TRUE)
	assert_flag(keep_draws)
	check_model(bart_machine)
	if ((is.null(bart_machine$additions$upper) && !isTRUE(bart_machine$additions$censored)) || bart_machine$pred_type != "regression"){
		stop("bart_machine_aft_survival needs a regression model built with censored or y_upper.", call. = FALSE)
	}
	on.exit(forget_large_prediction_data())
	post = additions_posterior(bart_machine, prepare_prediction_data(bart_machine, new_data))
	e = bart_aft_curves_cpp(post$draws, post$noise_variance, as.double(times), log_scale, if (is.null(rmst_horizon)) NA_real_ else rmst_horizon,
		conf_level, as.integer(bart_machine_num_cores()))
	by_row = function(m){
		m = t(m)
		colnames(m) = format(times)
		m
	}
	s = bart_summarize_rows_cpp(e$average_survival, conf_level, as.integer(bart_machine_num_cores()))
	out = list(times = times, survival = by_row(e$survival_mean), survival_lower = by_row(e$survival_lower), survival_upper = by_row(e$survival_upper),
		average_survival = data.frame(time = times, estimate = s$mean, lower = s$lower, upper = s$upper),
		median_survival = data.frame(estimate = e$median_estimate, lower = e$median_lower, upper = e$median_upper),
		rmst = summary_frame(bart_summarize_rows_cpp(e$rmst, conf_level, as.integer(bart_machine_num_cores()))),
		average_rmst = summary_frame(bart_summarize_rows_cpp(e$average_rmst, conf_level, as.integer(bart_machine_num_cores()))), #averaged in the engine, the same bits on every platform
		rmst_horizon = if (is.null(rmst_horizon)) max(times) else rmst_horizon)
	if (keep_draws){
		out$median_draws = e$median
		out$rmst_draws = e$rmst
	}
	out
}
