##causal effects of a binary treatment (Hill 2011): fitted and summarized in the engine (src/bart_wrappers.h, fit_causal)

#' Causal Effects of a Binary Treatment
#'
#' @description
#' Estimates the effect of a binary treatment on a response with BART, as \cite{Hill (2011)} proposed and as the package
#' \pkg{bartCause} does. The response surface \eqn{f(x, z) = E(y | x, z)} is a BART model with the treatment \eqn{z} as one more
#' covariate (and, optionally, the estimated propensity score as another). Every unit is then predicted under treatment and under
#' control, and the differences of the posterior draws are draws of the individual (conditional) effects
#' \eqn{\tau(x_i) = f(x_i, 1) - f(x_i, 0)}. Their averages over all units, the treated and the controls are posterior draws of the
#' average effect (ATE), the average effect on the treated (ATT) and on the controls (ATC). Everything is computed by the engine; the
#' same models and summaries are available in every language the engine is bound to.
#'
#' @details
#' The averages are over the units in the data, so they are the conditional average effects (\code{"cate"} in \pkg{bartCause}):
#' their intervals express the uncertainty about \eqn{f}, not that of drawing the units from a population.
#'
#' \strong{Binary responses.} If \code{y} is a factor with two levels or logical, the response surface is fitted by probit
#' classification and the effects are differences of probabilities of \code{event_level}.
#'
#' \strong{Propensity score.} With \code{propensity = TRUE} (the default), a probit BART model of the treatment is fitted first and its
#' posterior mean at the units, the estimated propensity score \eqn{\hat{\pi}(x)}, becomes a covariate of the response model. Without it, the
#' regularization of the trees can confound the estimated effect when the treatment depends strongly on the covariates (Hahn, Murray
#' and Carvalho 2020). A numeric vector gives the propensity scores to use instead.
#'
#' \strong{Overlap.} Where treated and control units do not overlap, the counterfactual prediction of a unit is an extrapolation and its
#' posterior is much wider than that of its factual prediction. As in \cite{Hill and Su (2013)} and \pkg{bartCause}, a unit is flagged if,
#' with \code{overlap_rule = "sd"}, the posterior standard deviation of its counterfactual exceeds the largest posterior standard
#' deviation of a factual prediction in its group (treated or control) by more than \code{overlap_cut} times the standard deviation of
#' the factual posterior standard deviations of all units, or if, with \code{overlap_rule = "chisq"}, the squared ratio of its
#' counterfactual and factual posterior standard deviations exceeds the \eqn{1 - } \code{overlap_cut} quantile of the \eqn{\chi^2_1}
#' distribution. The flags are always computed and reported; the units are left out of the averages only with \code{exclude_flagged = TRUE}.
#'
#' \strong{Seeds.} With \code{seed}, the response model has that seed and the propensity model one derived from it.
#'
#' \strong{The sparse prior for the covariates only.} With \code{sparse = TRUE} the treatment competes with all covariates for the weight of the sparse
#' prior, which shrinks small effects. With \code{sparse_covariates_only = TRUE} the treatment and the propensity score are exempt from it: each has the fixed prior
#' probability \eqn{1 / (p + 2)} of being chosen for a split, with \eqn{p} the number of columns of \code{X} (a factor counts once), about the share that it has
#' with \code{sparse = FALSE}, and the covariates share the rest by the sparse prior. The share of the treatment is the same with \code{propensity = FALSE}. In
#' simulations the root mean squared error of the ATE was 5 to 7\% lower than with the default for 5 and 20 covariates, about 20\% lower for 100, and 14\% lower on real
#' covariates (58 and 99 columns) with simulated responses, with similar coverage of the intervals. That gain is largest where the treatment depends on the
#' covariates and few of them matter; there was little in randomized trials with few covariates, none where half of the covariates matter, and next to none for
#' binary responses, for which the option is allowed all the same. Fits take 7 to 10\% longer. The study is in
#' \code{calibration/causal/treatment_outside_sparse} of the package's repository. \code{cov_prior_vec} then has the weights of the covariates only (weights for the added columns are
#' an error), and \code{interaction_constraints} work as always: where they or the data leave out a column, the others share its probability.
#'
#' \strong{Prior weights, interaction constraints and missing values.} The arguments \code{cov_prior_vec},
#' \code{interaction_constraints}, \code{use_missing_data} and \code{missing_indicators} of \code{\link{bartMachine}} work in all the
#' models built on the fits (this function, \code{\link{bart_machine_survival}}, \code{\link{bart_machine_competing_risks}},
#' \code{\link{bart_machine_recurrent}} and \code{\link{bart_machine_hurdle}}), and apply to every model of each: here the response model
#' and the propensity model. The models add columns after those of the covariates: \code{treatment} and \code{propensity_score} here
#' (\code{treatment} only with \code{propensity = FALSE}), \code{time} for survival and competing risks, \code{time}, \code{num_previous}
#' and \code{time_since} for recurrent events, none for the hurdle model.
#' \itemize{
#'   \item \code{cov_prior_vec} has a weight per column of the covariates' model matrix, as for \code{bartMachine} (dummies of factors and
#'     missingness indicators included); the added columns then have weight 1. Or it has one more weight per added column, in their order.
#'     The propensity model takes the covariates' weights.
#'   \item \code{interaction_constraints} is a list of groups of columns of \code{X} (names or numbers) that may interact. A group may
#'     also name an added column (by name, or by number after the \code{ncol(X)} of \code{X}): it then belongs to the groups that name it only.
#'     An added column that no group names joins every group, so it interacts with every covariate: the treatment effect can vary with
#'     every covariate, and the hazard with time. For example, \code{list(c(names(X), "propensity_score"), "treatment")} makes the
#'     response additive in the treatment, so the effect is the same for all units.
#'     The propensity model takes the groups without the added columns.
#'   \item With \code{use_missing_data = TRUE}, \code{X} may have missing values, handled by the trees as in \code{bartMachine}
#'     (Kapelner and Bleich 2015) in every model, the propensity model and the person-time records included; with
#'     \code{missing_indicators = TRUE} too, each covariate with missing values gets an indicator column \code{M_<name>} among the
#'     features. New data for \code{predict} may then have missing values too.
#' }
#'
#' @param X A data frame of the covariates (confounders and effect modifiers), without the treatment; without missing values unless
#'   \code{use_missing_data = TRUE}.
#' @param treatment The treatment: a vector of 0 and 1, logical, or a factor with two levels (the second is the treatment).
#' @param y The response: numeric for a continuous response; a factor with two levels or logical for a binary response.
#' @param propensity \code{TRUE} to estimate the propensity score and add it as a covariate, \code{FALSE} not to, or a numeric vector of
#'   propensity scores in [0, 1] to add.
#' @param event_level For a binary response, the level whose probability the effects are on: by default \code{TRUE} for a logical
#'   response and the second level of a factor (as in \code{glm}).
#' @param conf_level The posterior probability of the credible intervals.
#' @param overlap_rule \code{"sd"} or \code{"chisq"}: the rule that flags units without common support (see Details).
#' @param overlap_cut The constant of the rule: by default 1 for \code{"sd"} and 0.05 for \code{"chisq"}, as in \pkg{bartCause}.
#' @param exclude_flagged If \code{TRUE}, the averages leave out the flagged units.
#' @param method \code{"s_learner"} (the default): one BART model of the response with the treatment as a covariate, as described
#'   above. \code{"bcf"}: the Bayesian causal forest of \code{\link{bart_machine_bcf}} (Hahn, Murray and Carvalho 2020),
#'   \eqn{y = \mu(x, \hat\pi(x)) + b(x) z + \epsilon}, with a second, more strongly shrunk forest for the effect \eqn{b(x)}; then
#'   \eqn{f(x, 0) = \mu(x)} and \eqn{f(x, 1) = \mu(x) + b(x)}, and the effects, overlap flags, averages, \code{predict}, \code{tidy} and
#'   \code{augment} are as for the default. It needs a numeric response and the propensity score (\code{TRUE} or given scores), and
#'   \code{...} then takes the arguments of \code{\link{bart_machine_bcf}}. The model is in \code{$bcf}; save that with
#'   \code{\link{bart_machine_save}}.
#' @param ... Arguments of \code{\link{bartMachine}} for both models: \code{num_trees}, \code{num_burn_in}, \code{num_samples},
#'   \code{alpha}, \code{beta}, \code{k}, \code{q}, \code{nu}, \code{mh_prob_steps}, \code{num_chains}, \code{thin}, \code{num_cuts},
#'   \code{dispersed_starts}, \code{change_any_node}, \code{sample_k}, \code{num_warm_start}, \code{sparse}, \code{mem_cache_for_speed},
#'   \code{seed}, \code{s_sq_y}, \code{sig_sq_est}, \code{impute_for_lm}, \code{cov_prior_vec}, \code{interaction_constraints},
#'   \code{use_missing_data} and \code{missing_indicators} (see Details), with the same defaults but \code{sparse = FALSE}: the sparse
#'   prior shrinks small average effects towards 0, so that their intervals cover too rarely (see \code{sparse_covariates_only}; \code{sparse = TRUE} is
#'   more accurate where there is no effect). The models use the cores set by
#'   \code{\link{set_bart_machine_num_cores}}.
#' @param sparse_covariates_only If \code{TRUE} (not the default), the sparse prior of \code{\link{bartMachine}} is used for the covariates, in both models,
#'   but not for the treatment and the propensity score, which have fixed shares of the splits instead, so that small effects are not shrunk by it (see
#'   Details). It is meant for observational studies with a numeric response and many covariates of which few are expected to matter. Give the name in
#'   full. Only for \code{method = "s_learner"}; an error together with \code{sparse = FALSE}.
#' @param wait If \code{FALSE}, the function returns at once and the models are built in the background: see \code{\link{bart_machine_progress}}.
#'
#' @return An object of class \code{bartMachineCausal}, a list with
#'   \item{estimates}{A data frame with a row for each of ATE, ATT and ATC: the posterior mean, the posterior standard deviation, the
#'     ends of the credible interval and the number of units averaged.}
#'   \item{ate_draws, att_draws, atc_draws}{The posterior draws of the three averages.}
#'   \item{cate}{A data frame with a row per unit: the posterior mean, standard deviation and credible interval of its effect, its
#'     factual and counterfactual posterior standard deviations, and whether it was flagged.}
#'   \item{cate_draws}{The posterior draws of the individual effects, a row per unit and a column per draw.}
#'   \item{mu_0, mu_1}{The posterior means of \eqn{f(x_i, 0)} and \eqn{f(x_i, 1)}.}
#'   \item{num_flagged}{The number of flagged units.}
#'   \item{outcome_model, propensity_model}{The engine's models of the response and of the treatment (\code{NULL} if none), with
#'     \code{features}, the columns of the covariates they split on (followed by \code{treatment} and \code{propensity_score}).}
#'   \item{propensity}{The propensity scores used as a covariate (\code{NULL} if none).}
#'   and the data and settings.
#'
#' @references
#' Hill JL (2011). Bayesian Nonparametric Modeling for Causal Inference. \emph{Journal of Computational and Graphical Statistics},
#' 20(1), 217--240. \doi{10.1198/jcgs.2010.08162}
#'
#' Hill J, Su YS (2013). Assessing Lack of Common Support in Causal Inference Using Bayesian Nonparametrics: Implications for
#' Evaluating the Effect of Breastfeeding on Children's Cognitive Outcomes. \emph{The Annals of Applied Statistics}, 7(3), 1386--1420.
#' \doi{10.1214/13-AOAS630}
#'
#' Hahn PR, Murray JS, Carvalho CM (2020). Bayesian Regression Tree Models for Causal Inference: Regularization, Confounding, and
#' Heterogeneous Effects (with Discussion). \emph{Bayesian Analysis}, 15(3), 965--1056. \doi{10.1214/19-BA1195}
#'
#' Kapelner A, Bleich J (2015). Prediction with Missing Data via Bayesian Additive Regression Trees. \emph{Canadian Journal of
#' Statistics}, 43(2), 224--239. \doi{10.1002/cjs.11248}
#'
#' @seealso \code{\link{predict.bartMachineCausal}}, \code{\link{tidy.bartMachineCausal}}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = rnorm(n), x2 = runif(n))
#' z = rbinom(n, 1, pnorm(0.5 * X$x1))
#' y = X$x1 + 2 * X$x2 + z * (1 + X$x2) + rnorm(n)
#' causal = bart_machine_causal(X, z, y, seed = 1)
#' causal
#' head(causal$cate)
#' }
#' @export
bart_machine_causal = function(X, treatment, y, propensity = TRUE, event_level = NULL, conf_level = 0.95,
		overlap_rule = "sd", overlap_cut = NULL, exclude_flagged = FALSE, method = "s_learner", ..., sparse_covariates_only = FALSE, wait = TRUE){
	assert_flag(wait)
	assert_number(conf_level, lower = 0, upper = 1)
	assert_choice(overlap_rule, c("sd", "chisq"))
	assert_number(overlap_cut, lower = 0, null.ok = TRUE)
	assert_flag(exclude_flagged)
	assert_choice(method, c("s_learner", "bcf"))
	assert_flag(sparse_covariates_only)
	if (method == "bcf"){
		if (sparse_covariates_only){
			stop("sparse_covariates_only is only for method = \"s_learner\": the Bayesian causal forest has no sparse prior.", call. = FALSE)
		}
		return(causal_bcf(X, treatment, y, propensity, event_level, conf_level, overlap_rule, overlap_cut, exclude_flagged, list(...), wait))
	}
	X = own_data(X)
	settings = wrapper_settings(list(...), X, if (isFALSE(propensity)) "treatment" else c("treatment", "propensity_score"),
		#the sparse prior shrinks small average effects (calibration/causal/small_effects), unless it is for the covariates only (treatment_outside_sparse); the
		#engine refuses sparse = FALSE with it
		own_defaults = list(sparse = sparse_covariates_only))
	if (sparse_covariates_only) settings$arguments$sparse_covariates_only = TRUE
	warn_of_added_columns(X, if (isFALSE(propensity)) "treatment" else c("treatment", "propensity_score"))
	columns = wrapper_columns(X, allow_missing = settings$arguments$use_missing_data)
	n = nrow(X)
	z = binary_treatment(treatment, n)
	if (length(y) != n || anyNA(y)){
		stop("y must have a value, not missing, for each row of X.", call. = FALSE)
	}
	response = causal_response(y, event_level)
	given = NULL
	if (is.numeric(propensity)){
		assert_numeric(propensity, lower = 0, upper = 1, any.missing = FALSE, len = n)
		given = as.numeric(propensity)
	} else {
		assert_flag(propensity)
	}
	fit = bart_causal_fit_cpp(columns, n, as.numeric(z), response$y, settings$options, settings$prior,
		list(binary = response$outcome == "binary", estimate_propensity = isTRUE(propensity), propensity = given, overlap_rule = overlap_rule,
			overlap_cut = if (is.null(overlap_cut)) NA_real_ else overlap_cut, exclude_flagged = exclude_flagged, coverage = conf_level,
			sparse_covariates_only = sparse_covariates_only),
		as.integer(bart_machine_num_cores()), background = !wait)
	complete = function(fit, built){
		estimates = data.frame(estimand = c("ATE", "ATT", "ATC"), estimate = fit$estimates[, 1], sd = fit$estimates[, 2], lower = fit$estimates[, 3],
			upper = fit$estimates[, 4], n = fit$num_averaged)
		cate = data.frame(summary_frame(fit$effects$cate), sd_factual = fit$sd_factual, sd_counterfactual = fit$sd_counterfactual, flagged = as.logical(fit$flagged))
		structure(list(estimates = estimates, ate_draws = fit$average_draws[, 1], att_draws = fit$average_draws[, 2], atc_draws = fit$average_draws[, 3],
			cate = cate, cate_draws = fit$effects$cate_draws, mu_0 = fit$effects$mu_0, mu_1 = fit$effects$mu_1, num_flagged = fit$num_flagged,
			outcome_model = fit$outcome, propensity_model = fit$propensity_model, propensity = fit$propensity, features = fit$features,
			X = X, treatment = z, y = y, outcome = response$outcome, event_level = response$event_level, conf_level = conf_level,
			overlap_rule = overlap_rule, overlap_cut = if (is.null(overlap_cut)) (if (overlap_rule == "sd") 1 else 0.05) else overlap_cut,
			exclude_flagged = exclude_flagged, num_units = n, num_treated = sum(z), settings = settings_as_built(settings$arguments, built), method = "s_learner"), #same bits: a count of 0/1 values
			class = "bartMachineCausal")
	}
	complete_or_background(wait, fit, complete, models = if (isTRUE(propensity)) c("propensity", "outcome"), counted = if (isTRUE(propensity)) 2 else 1)
}

##the arguments of bart_machine_bcf that bart_machine_causal(method = "bcf") takes in ...
BCF_ARGUMENTS = c("num_trees", "num_effect_trees", "num_burn_in", "num_samples", "alpha", "beta", "k", "effect_alpha", "effect_beta", "effect_k",
	"q", "nu", "num_chains", "seed", "keep_leaf_y_avg", "impute")

##private: bart_machine_causal with the Bayesian causal forest: the model of bart_machine_bcf (the engine's second forest), and the effects,
##overlap flags and averages of the engine (bart::causal_from_bcf), with f(x, 0) = mu(x) and f(x, 1) = mu(x) + b(x)
causal_bcf = function(X, treatment, y, propensity, event_level, conf_level, overlap_rule, overlap_cut, exclude_flagged, dots, wait){
	unknown = setdiff(names(dots), BCF_ARGUMENTS)
	if (length(unknown) || (length(dots) && any(names(dots) == ""))){
		stop("With method = \"bcf\", ... takes the arguments of bart_machine_bcf(): ", paste(BCF_ARGUMENTS, collapse = ", "), ".", call. = FALSE)
	}
	assert_data_frame(X, min.rows = 2, min.cols = 1)
	X = own_data(X)
	n = nrow(X)
	z = binary_treatment(treatment, n)
	if (!is.numeric(y) || !is.null(event_level)){
		stop("method = \"bcf\" fits a numeric response; use method = \"s_learner\" for a binary one.", call. = FALSE)
	}
	if (isFALSE(propensity)){
		stop("method = \"bcf\" needs the propensity score: TRUE to estimate it, or the scores.", call. = FALSE)
	}
	given = NULL
	if (is.numeric(propensity)){
		assert_numeric(propensity, lower = 0, upper = 1, any.missing = FALSE, len = n)
		given = as.numeric(propensity)
	} else {
		assert_flag(propensity)
	}
	bcf = do.call(bart_machine_bcf, c(list(X = X, treatment = z, y = y, propensity = given, verbose = FALSE, wait = wait), dots))
	complete = function(bcf){
		x = pre_process_training_data(bcf$X)$data
		storage.mode(x) = "double"
		fit = bart_causal_bcf_cpp(list(forest = bcf$fit$forest, kept_sigsqs = bcf$fit$kept_sigsqs), bcf$fit$second_forest, unname(x), as.numeric(z),
			list(overlap_rule = overlap_rule, overlap_cut = if (is.null(overlap_cut)) NA_real_ else overlap_cut, exclude_flagged = exclude_flagged,
				coverage = conf_level), as.integer(bart_machine_num_cores()))
		estimates = data.frame(estimand = c("ATE", "ATT", "ATC"), estimate = fit$estimates[, 1], sd = fit$estimates[, 2], lower = fit$estimates[, 3],
			upper = fit$estimates[, 4], n = fit$num_averaged)
		cate = data.frame(summary_frame(fit$effects$cate), sd_factual = fit$sd_factual, sd_counterfactual = fit$sd_counterfactual, flagged = as.logical(fit$flagged))
		structure(list(estimates = estimates, ate_draws = fit$average_draws[, 1], att_draws = fit$average_draws[, 2], atc_draws = fit$average_draws[, 3],
			cate = cate, cate_draws = fit$effects$cate_draws, mu_0 = fit$effects$mu_0, mu_1 = fit$effects$mu_1, num_flagged = fit$num_flagged,
			outcome_model = NULL, propensity_model = bcf$propensity_model, propensity = bcf$propensity, features = colnames(X), bcf = bcf,
			X = X, treatment = z, y = y, outcome = "continuous", event_level = NULL, conf_level = conf_level,
			overlap_rule = overlap_rule, overlap_cut = if (is.null(overlap_cut)) (if (overlap_rule == "sd") 1 else 0.05) else overlap_cut,
			exclude_flagged = exclude_flagged, num_units = n, num_treated = sum(z), settings = c(list(use_missing_data = FALSE), if (is.null(bcf$stopped_early)) dots else settings_as_built(dots, bcf$engine_settings)), method = "bcf"), #same bits: a count of 0/1 values
			class = "bartMachineCausal")
	}
	if (wait){
		return(complete(bcf))
	}
	#the same build with one step more at its end
	complete_bcf = bcf$complete
	bcf$complete = function(result, seconds){
		model = complete_bcf(result, seconds)
		stopped_early = model$stopped_early
		model = complete(model)
		model$stopped_early = stopped_early #NULL, and so absent, unless it was
		model
	}
	bcf
}

##private: the treatment as 0 and 1
binary_treatment = function(treatment, n){
	if (length(treatment) != n){
		stop("treatment must have a value for each row of X.", call. = FALSE)
	}
	if (anyNA(treatment)){
		stop("treatment must not have missing values.", call. = FALSE)
	}
	if (is.factor(treatment)){
		if (nlevels(treatment) != 2){
			stop("A factor treatment must have two levels.", call. = FALSE)
		}
		z = as.integer(treatment == levels(treatment)[2])
	} else if (is.logical(treatment) || (is.numeric(treatment) && all(treatment %in% c(0, 1)))){
		z = as.integer(treatment)
	} else {
		stop("treatment must be 0 and 1, logical, or a factor with two levels.", call. = FALSE)
	}
	if (sum(z) == 0 || sum(z) == n){ #same bits: a count of 0/1 values, exact
		stop("There must be treated and control units.", call. = FALSE)
	}
	z
}

##private: the response as the engine takes it (0/1 for P(y = event_level) if binary)
causal_response = function(y, event_level){
	if (is.numeric(y)){
		if (!is.null(event_level)){
			stop("event_level is only for a binary response.", call. = FALSE)
		}
		return(list(y = as.numeric(y), outcome = "continuous", event_level = NULL))
	}
	if (is.logical(y)){
		y = factor(y, levels = c(FALSE, TRUE))
	}
	if (!is.factor(y) || nlevels(droplevels(y)) != 2){
		stop("y must be numeric, logical, or a factor with two levels.", call. = FALSE)
	}
	y = droplevels(y)
	if (is.null(event_level)){
		event_level = levels(y)[2]
	}
	event_level = as.character(event_level)
	assert_choice(event_level, levels(y))
	list(y = as.numeric(y == event_level), outcome = "binary", event_level = event_level)
}

#' Print a Causal Effect Model
#'
#' @param x An object of class \code{bartMachineCausal}.
#' @param ... Ignored.
#' @return \code{x}, invisibly.
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = rnorm(n), x2 = runif(n))
#' z = rbinom(n, 1, pnorm(0.5 * X$x1))
#' y = X$x1 + 2 * X$x2 + z * (1 + X$x2) + rnorm(n)
#' causal = bart_machine_causal(X, z, y, seed = 1)
#' print(causal)
#' summary(causal)
#' }
#' @export
print.bartMachineCausal = function(x, ...){
	cat("bartMachine causal effects of a binary treatment", if (identical(x$method, "bcf")) " by a Bayesian causal forest", " (", x$outcome, " response", if (x$outcome == "binary") paste0(", effects on P(y = ", x$event_level, ")"), ")\n", sep = "")
	cat("n = ", x$num_units, " (", x$num_treated, " treated), propensity score as covariate: ",
		if (is.null(x$propensity)) "no" else if (is.null(x$propensity_model)) "given" else "estimated", "\n", sep = "")
	cat("overlap rule \"", x$overlap_rule, "\" flags ", x$num_flagged, " units", if (x$exclude_flagged) " (left out of the averages)", "\n\n", sep = "")
	estimates = x$estimates
	names(estimates)[4:5] = paste0(c("lower_", "upper_"), round(100 * x$conf_level, 1))
	print(estimates, digits = 4, row.names = FALSE)
	invisible(x)
}

#' @rdname print.bartMachineCausal
#' @param object An object of class \code{bartMachineCausal}.
#' @export
summary.bartMachineCausal = function(object, ...){
	print.bartMachineCausal(object, ...)
}

#' Individual Effects at New Data
#'
#' @description
#' The posterior of the individual treatment effects \eqn{f(x, 1) - f(x, 0)} at new rows of covariates, computed by the engine.
#'
#' @param object An object of class \code{bartMachineCausal}.
#' @param new_data A data frame with the columns of the covariates \code{X} the model was fitted to.
#' @param new_propensity If the model was given its propensity scores, those of the new rows; otherwise they are predicted by the
#'   propensity model, if there is one.
#' @param conf_level The posterior probability of the credible intervals.
#' @param ... Ignored.
#'
#' @return A list with \code{cate}, a data frame with the posterior mean, standard deviation and credible interval of the effect at
#'   each row, \code{cate_draws}, its posterior draws (a row per row of \code{new_data}), and \code{mu_0} and \code{mu_1}, the
#'   posterior means under control and treatment.
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = rnorm(n), x2 = runif(n))
#' z = rbinom(n, 1, pnorm(0.5 * X$x1))
#' y = X$x1 + 2 * X$x2 + z * (1 + X$x2) + rnorm(n)
#' causal = bart_machine_causal(X, z, y, seed = 1)
#' effects = predict(causal, data.frame(x1 = 0, x2 = c(0, 0.5, 1)))
#' effects$cate
#' }
#' @export
predict.bartMachineCausal = function(object, new_data, new_propensity = NULL, conf_level = object$conf_level, ...){
	if (identical(object$method, "bcf")){
		return(predict_causal_bcf(object, new_data, new_propensity, conf_level))
	}
	columns = wrapper_new_columns(object, new_data)
	assert_number(conf_level, lower = 0, upper = 1)
	scores = NULL
	if (is.null(object$propensity_model) && !is.null(object$propensity)){
		if (is.null(new_propensity)){
			stop("The model was given its propensity scores, so new_propensity must give those of new_data.", call. = FALSE)
		}
		assert_numeric(new_propensity, lower = 0, upper = 1, any.missing = FALSE, len = nrow(new_data))
		scores = as.numeric(new_propensity)
	}
	e = bart_causal_effects_cpp(object$outcome_model, object$propensity_model, scores, object$features, columns, nrow(new_data), conf_level,
		as.integer(bart_machine_num_cores()))
	list(cate = summary_frame(e$cate), cate_draws = e$cate_draws, mu_0 = e$mu_0, mu_1 = e$mu_1)
}

#' Tidy and Augment a Causal Effect Model
#'
#' @description
#' Methods for the generics \code{tidy()} and \code{augment()} of the package \pkg{generics} (and \pkg{broom}), for workflows in the
#' style of \pkg{tidytreatment}. They are registered when \pkg{generics} is loaded; \pkg{bartMachine} does not depend on it. Their
#' arguments follow the conventions of \pkg{broom} (\code{conf.int}, \code{conf.level}).
#'
#' @param x An object of class \code{bartMachineCausal}.
#' @param conf.int If \code{TRUE}, the ends of the credible intervals are included.
#' @param conf.level The posterior probability of the credible intervals.
#' @param data The data to augment: by default the covariates the model was fitted to. Its rows must be those units.
#' @param ... Ignored.
#'
#' @return \code{tidy()}: a data frame with a row for each of ATE, ATT and ATC and the columns \code{term}, \code{estimate},
#'   \code{std.error}, \code{n} and, with \code{conf.int = TRUE}, \code{conf.low} and \code{conf.high}.
#'   \code{augment()}: \code{data} with the columns \code{.treatment}, \code{.fitted} (the posterior mean at the factual treatment),
#'   \code{.mu_0}, \code{.mu_1}, \code{.cate}, \code{.cate_sd}, \code{.cate_lower}, \code{.cate_upper} and \code{.flagged}.
#' @name tidy.bartMachineCausal
#' @examples
#' \dontrun{
#' causal = bart_machine_causal(X, z, y, seed = 1)
#' generics::tidy(causal)
#' head(generics::augment(causal))
#' }
#' @exportS3Method generics::tidy
tidy.bartMachineCausal = function(x, conf.int = TRUE, conf.level = x$conf_level, ...){
	assert_flag(conf.int)
	assert_number(conf.level, lower = 0, upper = 1)
	s = bart_summarize_rows_cpp(rbind(x$ate_draws, x$att_draws, x$atc_draws), conf.level, as.integer(bart_machine_num_cores()))
	out = data.frame(term = c("ATE", "ATT", "ATC"), estimate = s$mean, std.error = s$sd, conf.low = s$lower, conf.high = s$upper, n = x$estimates$n)
	if (!conf.int){
		out$conf.low = NULL
		out$conf.high = NULL
	}
	out
}

#' @rdname tidy.bartMachineCausal
#' @exportS3Method generics::augment
augment.bartMachineCausal = function(x, data = x$X, ...){
	assert_data_frame(data, nrows = length(x$treatment))
	data$.treatment = x$treatment
	data$.fitted = ifelse(x$treatment == 1, x$mu_1, x$mu_0)
	data$.mu_0 = x$mu_0
	data$.mu_1 = x$mu_1
	data$.cate = x$cate$estimate
	data$.cate_sd = x$cate$sd
	data$.cate_lower = x$cate$lower
	data$.cate_upper = x$cate$upper
	data$.flagged = x$cate$flagged
	data
}

##private: the effects of a causal model of method "bcf" at new rows, by the engine (bart::bcf_causal_effects)
predict_causal_bcf = function(object, new_data, new_propensity, conf_level){
	assert_data_frame(new_data, min.rows = 1)
	assert_number(conf_level, lower = 0, upper = 1)
	bcf = object$bcf
	if (is.null(new_propensity)){
		if (is.null(bcf$propensity_model)){
			stop("The model was given its propensity scores, so new_propensity must give those of new_data.", call. = FALSE)
		}
		new_propensity = predict(bcf$propensity_model, bcf_covariates(bcf, new_data), verbose = FALSE)
	}
	assert_numeric(new_propensity, lower = 0, upper = 1, any.missing = FALSE, len = nrow(new_data))
	x = pre_process_new_data(cbind(bcf_covariates(bcf, new_data), propensity = as.numeric(new_propensity)), bcf)
	storage.mode(x) = "double"
	e = bart_bcf_causal_effects_cpp(list(forest = bcf$fit$forest, kept_sigsqs = bcf$fit$kept_sigsqs), bcf$fit$second_forest, unname(x), conf_level,
		as.integer(bart_machine_num_cores()))
	list(cate = summary_frame(e$cate), cate_draws = e$cate_draws, mu_0 = e$mu_0, mu_1 = e$mu_1)
}
