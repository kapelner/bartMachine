##Checks of the assumptions behind the effects of bart_machine_causal(): overlap, balance, and the sensitivity to unmeasured confounding. The weights, the balance and
##the benchmarks are computed by the engine (src/bart_checks.h)

#' Checks of an Estimated Treatment Effect
#'
#' @description
#' Checks what an effect estimated by \code{\link{bart_machine_causal}} rests on, beside its overlap flags:
#' \describe{
#'   \item{overlap}{whether treated and control units have similar propensity scores, so that there are units of both kinds to compare.}
#'   \item{balance}{whether the covariates are distributed alike in both arms, before and after weighting by the propensity score.}
#'   \item{sensitivity}{how strong a confounder that is not among the covariates would have to be to explain the effect away. No data can show
#'     that there is none.}
#' }
#'
#' @details
#' \strong{Propensity scores.} If the model was given propensity scores, those are used. Otherwise they are estimated out of fold, by probit BART
#' models (\code{\link{k_fold_cv}}) with the trees, prior and chain length of \code{object}: scores that a model gives to the units it was fitted to
#' follow their treatment too closely, which makes the balance after weighting look better, and the overlap worse, than they are.
#' \code{propensity = "model"} takes the in-sample scores that \code{object} used as a covariate.
#'
#' \strong{Balance.} The standardized mean difference of a covariate is the difference of its means between the arms, over the pooled standard deviation
#' without weights; an absolute value below 0.1 is commonly taken as balanced. The weights are the inverse probabilities of the treatment received
#' (\code{estimand = "ATE"}), or make the controls like the treated (\code{"ATT"}) or the treated like the controls (\code{"ATC"}). The estimates of
#' \code{\link{bart_machine_causal}} do not use these weights: they adjust for the covariates by the response model. The balance before weighting
#' shows how much that model has to adjust for, and the balance after it whether the propensity scores capture what differs between the arms. A small effective number of
#' units after weighting is another sign of poor overlap.
#'
#' \strong{Sensitivity.} Suppose that an unmeasured confounder \eqn{U} differs between treated and control units with the same covariates by \eqn{\delta} on average, and that
#' one unit of \eqn{U} changes the response by \eqn{\gamma}. If both are the same for all covariate values, and \eqn{\gamma} is the same with and without the
#' treatment, the estimated effect is too large by \eqn{\gamma\delta} (VanderWeele and Arah 2011), whatever the models. Subtracting that product from every posterior draw
#' gives the corrected effect, so its interval shifts by as much. The table gives the bias that would move the estimate, and the nearer end of its interval, to 0, and the
#' \code{strength} that this takes: the number \eqn{s} such that a confounder that differs by \eqn{s} standard deviations between the arms, and changes the response
#' by \eqn{s} standard deviations for each of its own, has that bias. For comparison, \code{benchmarks} has both numbers for each observed covariate as if it had been left out, from
#' linear regressions given the treatment and the other covariates. An unmeasured confounder can be stronger than every observed one, so the benchmarks are
#' for judging whether the strength needed is plausible, not a bound. If the effect of \eqn{U} differs between units, the formula does not hold; the package
#' SAMTx simulates such confounders with BART.
#'
#' @param object A model of \code{\link{bart_machine_causal}}, with its training data.
#' @param estimand What the weights are for: \code{"ATE"} (the default), \code{"ATT"} or \code{"ATC"}.
#' @param propensity \code{NULL} (see the details), \code{"model"}, or the propensity score of each unit, above 0 and below 1.
#' @param k_folds,folds_vec For out-of-fold propensity scores: the number of folds, or the fold of each unit.
#' @param conf_level The level of the intervals of the effects.
#' @param seed The seed of the folds and their models; \code{NULL} draws one from \proglang{R}'s random number generator.
#' @param plot If \code{TRUE}, draws the three plots on the active device: the propensity scores of both arms, the standardized differences, and the
#'   sensitivity: the confounders that would move the estimate and the end of its interval to 0 (curves), with the observed covariates as points.
#'
#' @return A list of class ``bartMachine_check'', printed as its tables, with
#' \describe{
#'   \item{\code{overlap}}{a data frame with a row per \code{arm}: the number of units \code{n}, their effective number after weighting \code{effective_n}, the
#'     smallest, median and largest propensity score (\code{min}, \code{median}, \code{max}), the number \code{outside} the range of the scores of the other arm and the number
#'     \code{flagged} by the overlap rule of \code{object}.}
#'   \item{\code{balance}}{a data frame with a row per \code{covariate} (per level for a factor): \code{mean_treated}, \code{mean_control}, the standardized difference before
#'     (\code{difference}) and after weighting (\code{weighted_difference}), and the ratios of the variances, treated over control, before and after
#'     (\code{variance_ratio}, \code{weighted_variance_ratio}; \code{NA} for covariates with two values).}
#'   \item{\code{sensitivity}}{a data frame with a row per \code{estimand} (ATE, ATT, ATC): \code{estimate}, \code{lower}, \code{upper}, the bias that moves the estimate
#'     to 0 (\code{bias_estimate}) and that which moves the interval to 0 (\code{bias_interval}, 0 if it contains 0 already), on the scale of the effect, and the
#'     strengths needed (\code{strength_estimate}, \code{strength_interval}).}
#'   \item{\code{benchmarks}}{a data frame with a row per \code{covariate}: the \code{difference} \eqn{\delta} between the arms, the \code{effect} \eqn{\gamma} on the response, both in standard deviations, and
#'     the \code{bias} from leaving it out, on the scale of the effect.}
#'   \item{\code{propensity}, \code{weights}}{the propensity scores and weights of the units.}
#'   \item{\code{plot}}{a list of the plots \code{overlap}, \code{balance} and \code{sensitivity} (\pkg{ggplot2} objects).}
#' }
#'
#' @references
#' Austin PC (2009). Balance Diagnostics for Comparing the Distribution of Baseline Covariates between Treatment Groups in Propensity-score Matched Samples.
#' \emph{Statistics in Medicine}, 28(25), 3083--3107. \doi{10.1002/sim.3697}
#'
#' Hu L, Zou J, Gu C, Ji J, Lopez M, Kale M (2022). A Flexible Sensitivity Analysis Approach for Unmeasured Confounding with Multiple Treatments and a Binary Outcome with Application to SEER-Medicare
#' Lung Cancer Data. \emph{Annals of Applied Statistics}, 16(2), 1014--1037. \doi{10.1214/21-AOAS1530}
#'
#' VanderWeele TJ, Arah OA (2011). Bias Formulas for Sensitivity Analysis of Unmeasured Confounding for General Outcomes, Treatments, and Confounders.
#' \emph{Epidemiology}, 22(1), 42--52. \doi{10.1097/EDE.0b013e3181f74493}
#'
#' @seealso \code{\link{bart_machine_causal}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' set.seed(1)
#' X = data.frame(x1 = rnorm(400), x2 = rnorm(400), x3 = rnorm(400))
#' treatment = rbinom(400, 1, pnorm(0.8 * X$x1))
#' y = X$x1 + X$x2 + treatment + rnorm(400)
#' effect = bart_machine_causal(X, treatment, y, seed = 1)
#' check_causal_assumptions(effect, seed = 1)
#' }
#' @export
check_causal_assumptions = function(object, estimand = "ATE", propensity = NULL, k_folds = 5, folds_vec = NULL, conf_level = object$conf_level, seed = NULL, plot = TRUE){
	assert_class(object, "bartMachineCausal")
	if (isTRUE(object$loaded)){
		stop("check_causal_assumptions() needs the training data, which a model loaded from a file does not have: rebuild the model.", call. = FALSE)
	}
	assert_choice(estimand, c("ATE", "ATT", "ATC"))
	assert_number(conf_level, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_int(seed, null.ok = TRUE)
	assert_flag(plot)
	n = nrow(object$X)
	z = object$treatment
	X = if (is.null(object$bcf)) object$X else bcf_training_covariates(object$bcf) #whose missing values were imputed
	for (j in which(vapply(X, is.character, TRUE))){
		X[[j]] = factor(X[[j]])
	}
	given = !is.null(object$propensity) && is.null(object$propensity_model)
	if (is.numeric(propensity)){
		assert_numeric(propensity, any.missing = FALSE, len = n)
		source = "as given"
	} else if (identical(propensity, "model") || (is.null(propensity) && given)){
		if (is.null(object$propensity)){
			stop("The model was built with propensity = FALSE, so it has no propensity scores: leave propensity out to estimate them.", call. = FALSE)
		}
		propensity = object$propensity
		source = if (given) "as given to the model" else "in sample, from the model"
	} else if (is.null(propensity)){
		seed = seed_or_from_r(seed)
		folds = check_folds(folds_vec, k_folds, n, seed)
		s = object$settings
		s = s[intersect(names(s), c("num_trees", "num_burn_in", "num_samples", "alpha", "beta", "k", "use_missing_data", "missing_indicators"))]
		#one chain, so that the scores do not depend on the number of cores
		propensity = do.call(k_fold_cv, c(list(X = X, y = factor(z, levels = c(1, 0)), folds_vec = folds, num_chains = 1L, seed = seed), s[!vapply(s, is.null, TRUE)]))$phat
		source = paste0("out of fold (", max(folds), " folds)")
	} else {
		stop("propensity must be NULL, \"model\" or a propensity score per unit.", call. = FALSE)
	}
	propensity = as.numeric(propensity)
	if (any(propensity <= 0 | propensity >= 1)){
		stop("Propensity scores of 0 or 1 have no weights: the scores must be above 0 and below 1.", call. = FALSE)
	}
	matrix_of_x = pre_process_training_data(X)
	x = matrix_of_x$data
	storage.mode(x) = "double"
	y = causal_response(object$y, object$event_level)$y
	e = bart_causal_checks_cpp(unname(x), as.integer(matrix_of_x$data_column), as.numeric(z), propensity, y, match(estimand, c("ATE", "ATT", "ATC")) - 1L,
		cbind(object$ate_draws, object$att_draws, object$atc_draws), conf_level, as.integer(bart_machine_num_cores()))
	overlap = data.frame(arm = c("treated", "control"), rbind(e$treated, e$control), flagged = c(sum(object$cate$flagged[z == 1]), sum(object$cate$flagged[z == 0])), #same bits: counts
		stringsAsFactors = FALSE)
	balance = cbind(covariate = colnames(x), e$balance, stringsAsFactors = FALSE)
	benchmarks = cbind(covariate = colnames(x), e$benchmarks, stringsAsFactors = FALSE)
	sensitivity = data.frame(c("ATE", "ATT", "ATC"), e$sensitivity, stringsAsFactors = FALSE)
	names(sensitivity) = c("estimand", "estimate", "lower", "upper", "bias_estimate", "bias_interval", "strength_estimate", "strength_interval")
	out = structure(list(overlap = overlap, balance = balance, sensitivity = sensitivity, benchmarks = benchmarks, propensity = propensity, weights = e$weights,
		plot = list(overlap = overlap_plot(propensity, z, source), balance = balance_plot(balance, estimand),
			sensitivity = sensitivity_plot(sensitivity[sensitivity$estimand == estimand, ], benchmarks, e$sd_y)),
		title = paste0("Causal checks of ", n, " units; propensity scores ", source, "; weights for the ", estimand),
		tables = c("overlap", "balance", "sensitivity", "benchmarks")), class = "bartMachine_check")
	if (plot){
		for (one in out$plot){
			print(one)
		}
	}
	out
}

##private: the histograms of the propensity scores of both arms, the controls downwards
overlap_plot = function(propensity, z, source){
	bin = pmin(floor(propensity * 30), 29)
	bars = do.call(rbind, lapply(c(1, 0), function(arm){
		data.frame(x = ((0 : 29) + 0.5) / 30, value = tabulate(bin[z == arm] + 1, 30) * (if (arm == 1) 1 else -1), group = if (arm == 1) "treated" else "control")
	}))
	bars$group = factor(bars$group, levels = c("treated", "control"))
	ggplot2::ggplot(bars, ggplot2::aes(x = x, y = value, fill = group)) +
		ggplot2::geom_col(width = 1 / 30, color = "white", linewidth = 0.2) +
		ggplot2::geom_hline(yintercept = 0, color = "black") +
		ggplot2::scale_fill_manual(values = c(treated = "blue", control = "gray60")) +
		ggplot2::scale_y_continuous(labels = function(v) abs(v)) +
		ggplot2::coord_cartesian(xlim = c(0, 1)) +
		ggplot2::labs(title = paste0("Assessment of Overlap\nPropensity scores ", source), x = "Propensity Score", y = "Number of Units", fill = NULL)
}

##private: the absolute standardized differences before and after weighting
balance_plot = function(balance, estimand){
	shown = balance[!is.na(balance$difference), ]
	shown = shown[order(abs(shown$difference)), ]
	points = data.frame(variable = factor(rep(shown$covariate, 2), levels = unique(shown$covariate)), value = abs(c(shown$difference, shown$weighted_difference)),
		group = factor(rep(c("unweighted", "weighted"), each = nrow(shown)), levels = c("unweighted", "weighted")))
	ggplot2::ggplot(points, ggplot2::aes(x = value, y = variable, color = group, shape = group)) +
		ggplot2::geom_vline(xintercept = 0.1, linetype = "dashed") +
		ggplot2::geom_point(size = 2) +
		ggplot2::scale_color_manual(values = c(unweighted = "gray50", weighted = "blue")) +
		ggplot2::expand_limits(x = 0) +
		ggplot2::labs(title = paste0("Assessment of Balance\nCovariates before and after weighting for the ", estimand), x = "Absolute Standardized Mean Difference", y = NULL, color = NULL, shape = NULL)
}

##private: the confounders that move the estimate and the end of its interval to 0, with the observed covariates
sensitivity_plot = function(effect, benchmarks, sd_y){
	known = benchmarks[!is.na(benchmarks$bias), ]
	most = 1.15 * max(abs(known$difference), abs(known$effect), 1.5 * effect$strength_estimate, 0.1)
	grid = seq(most / 200, most, length.out = 200)
	curves = do.call(rbind, lapply(c("bias_estimate", "bias_interval"), function(which_bias){
		needed = abs(effect[[which_bias]]) / sd_y
		if (needed == 0) NULL else data.frame(x = grid, value = needed / grid, group = if (which_bias == "bias_estimate") "estimate becomes 0" else "interval reaches 0")
	}))
	out = ggplot2::ggplot(data.frame(x = abs(known$difference), value = abs(known$effect), variable = known$covariate), ggplot2::aes(x = x, y = value))
	if (!is.null(curves)){
		out = out + ggplot2::geom_line(data = curves, ggplot2::aes(linetype = group), color = "blue")
	}
	out + ggplot2::geom_point() +
		ggplot2::geom_text(ggplot2::aes(label = variable), vjust = -0.7, size = 3) +
		ggplot2::coord_cartesian(xlim = c(0, most), ylim = c(0, most)) +
		ggplot2::labs(title = paste0("Sensitivity of the ", effect$estimand, " to an Unmeasured Confounder\nObserved covariates as points, by their absolute values"),
			x = "Difference between the Arms (in sd of the confounder)", y = "Effect on the Response\n(in sd, per sd of the confounder)",
			linetype = NULL)
}
