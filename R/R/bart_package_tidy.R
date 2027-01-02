#' Tidy Summaries of a bartMachine Model
#'
#' @description
#' Methods of the generics \code{tidy()} and \code{glance()} of the package \pkg{generics} (and so of \pkg{broom}) for models of
#' \code{\link{bartMachine}}: \code{tidy()} gives a row per predictor with how much the trees use it, \code{glance()} a single row with the
#' model's size, fit and convergence. Both take their numbers from what the model already holds, as computed by the engine.
#'
#' @param x An object of class ``bartMachine'' (regression, classification or ordinal).
#' @param type For \code{tidy()}: \code{"splits"} (the default) counts the splits on each predictor, \code{"trees"} the trees that split on
#'   it at least once, as in \code{\link{get_var_counts_over_chain}}.
#' @param ... Ignored.
#'
#' @return \code{tidy()}: a data frame with a row per predictor (after dummification, as in \code{\link{get_var_props_over_chain}}), highest
#'   first, with the columns \code{term}, \code{inclusion_proportion} (its share of the splits or trees, averaged over the posterior samples)
#'   and \code{count} (the splits or trees over all samples).
#'   \code{glance()}: a data frame with one row and the columns \code{pred_type}, \code{nobs} (\code{NA} for a model loaded from a file),
#'   \code{num_predictors}, \code{num_trees}, \code{num_samples}, \code{num_chains}, \code{rhat} (the largest split R-hat of \eqn{f(x)}, as in \code{\link{summary.bartMachine}}),
#'   and for regression \code{sigma} (the square root of the posterior mean of \eqn{\sigma^2}), \code{rmse} and \code{r.squared} (the in-sample
#'   pseudo-\eqn{R^2}), for classification and ordinal models \code{misclassification_error} (in-sample); in-sample values are \code{NA}
#'   without \code{run_in_sample}. For a quantile model (\code{quantile} of \code{\link{bartMachine}}) \code{sigma}, \code{rmse} and \code{r.squared} are \code{NA}, and there
#'   are also \code{quantile}, \code{check_loss} and \code{pseudo.r1} (in-sample). For a heteroskedastic model \code{sigma} is \code{NA}, and there are also
#'   \code{noise_sd_min}, \code{noise_sd_median} and \code{noise_sd_max}, as in \code{\link{summary.bartMachine}}. These names are part of the API.
#'
#' @seealso \code{\link{summary.bartMachine}}, \code{\link{get_var_props_over_chain}}, \code{\link{tidy.bartMachineCausal}}
#' @name tidy.bartMachine
#' @examples
#' \dontrun{
#' fit = bartMachine(X, y, seed = 1)
#' generics::tidy(fit)
#' generics::glance(fit)
#' }
#' @exportS3Method generics::tidy
tidy.bartMachine = function(x, type = "splits", ...){
	assert_class(x, "bartMachine")
	assert_choice(type, c("splits", "trees"))
	check_model(x)
	props = get_var_props_over_chain(x, type = type)
	counts = get_var_counts_over_chain(x, type = type)
	out = data.frame(term = names(props), inclusion_proportion = unname(props), count = unname(engine_col_sums(counts)[names(props)]),
		stringsAsFactors = FALSE)
	out = out[order(-out$inclusion_proportion), , drop = FALSE]
	rownames(out) = NULL
	out
}

#' @rdname tidy.bartMachine
#' @exportS3Method generics::glance
glance.bartMachine = function(x, ...){
	assert_class(x, "bartMachine")
	check_model(x)
	s = summary(x, verbose = FALSE)
	value = function(v) if (is.null(v)) NA_real_ else as.numeric(v)
	out = data.frame(pred_type = s$pred_type, nobs = s$n, num_predictors = s$p, num_trees = s$num_trees, num_samples = s$num_samples,
		num_chains = s$num_chains, rhat = value(s$rhat), stringsAsFactors = FALSE)
	if (s$pred_type == "regression"){
		out$sigma = sqrt(s$sigsq_mean)
		out$rmse = value(s$rmse)
		out$r.squared = value(s$PseudoRsq)
		if (isTRUE(x$additions$heteroskedastic)){ #sigma is NA: the noise differs from row to row
			out$noise_sd_min = s$noise_sd_min
			out$noise_sd_median = s$noise_sd_median
			out$noise_sd_max = s$noise_sd_max
		}
		if (!is.null(s$quantile)){ #sigma would be that of the working errors
			out$sigma = NA_real_
			out$quantile = s$quantile
			out$check_loss = value(s$check_loss)
			out$pseudo.r1 = value(s$PseudoR1)
		}
	} else {
		out$misclassification_error = value(s$misclassification_error)
	}
	out
}
