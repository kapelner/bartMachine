##Bayesian causal forests (Hahn, Murray & Carvalho 2020) on the engine's second forest (src/bart_augment.h): y = mu(x, pi_hat) + b(x) z + e, with
##the forest b fit to the treated records only (its leaf updates weight record i by z_i^2) and shrunk more strongly (shallow trees). This is the
##engine part with a minimal interface; the causal wrapper (bart_machine_causal) can later offer it as a method.

#' Bayesian Causal Forests
#'
#' @description
#' Fits the Bayesian causal forest of Hahn, Murray & Carvalho (2020), \eqn{y_i = \mu(x_i, \hat\pi_i) + b(x_i) z_i + \epsilon_i},
#' \eqn{\epsilon_i \sim N(0, \sigma^2)}, with a binary treatment \eqn{z_i}. \eqn{\mu} is a sum of \code{num_trees} trees with the usual prior;
#' the treatment effect \eqn{b(x)} is a second sum of \code{num_effect_trees} trees whose leaf updates use the treated records only, with a
#' prior that makes shallower trees (\code{effect_alpha}, \code{effect_beta}) and so shrinks the effect toward homogeneity. Both forests are
#' updated in every iteration of one Gibbs sampler. The estimated propensity score \eqn{\hat\pi} is a predictor of \eqn{\mu}, which guards
#' against regularisation-induced confounding.
#'
#' @param X A data frame of covariates.
#' @param treatment A vector of 0 and 1 (or \code{FALSE} and \code{TRUE}), one per row of \code{X}.
#' @param y A numeric response.
#' @param propensity The propensity scores of the rows, or \code{NULL} to estimate them with a probit bartMachine of the treatment on \code{X}
#'   (its in-sample posterior means).
#' @param num_trees,alpha,beta,k The number of trees and the prior of the trees of \eqn{\mu}, as in \code{\link{build_bart_machine}}.
#' @param num_effect_trees,effect_alpha,effect_beta,effect_k The same for the treatment effect \eqn{b(x)}.
#' @param num_burn_in,num_samples,q,nu,num_chains,seed,verbose,keep_leaf_y_avg As in \code{\link{build_bart_machine}}.
#' @param wait If \code{FALSE}, the function returns at once and the models are built in the background: see \code{\link{bart_machine_progress}}.
#'
#' @return An object of class ``bartMachineBCF'': a list with \code{cate} (the posterior means of the effects \eqn{b(x_i)} of the training
#'   rows), \code{cate_draws} (a row per training row, a column per kept sample), \code{ate_draws} (the draws of their mean) and the fit. Use
#'   \code{\link{bcf_effects}} for effects at new data.
#'
#' @references
#' P. Richard Hahn, Jared S. Murray, Carlos M. Carvalho (2020). Bayesian Regression Tree Models for Causal Inference: Regularization,
#' Confounding, and Heterogeneous Effects. Bayesian Analysis, 15(3), 965-1056. \doi{10.1214/19-BA1195}
#'
#' @seealso \code{\link{bcf_effects}}
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' z = rbinom(n, 1, pnorm(X$x1 - 0.5))
#' y = 2 * X$x1 + (1 + X$x2) * z + rnorm(n, 0, 0.5)
#' bcf = bart_machine_bcf(X, z, y)
#' mean(bcf$ate_draws)
#' }
#' @export
bart_machine_bcf = function(X, treatment, y, propensity = NULL, num_trees = 200, num_effect_trees = 50, num_burn_in = 500,
		num_samples = 1000, alpha = 0.95, beta = 2, k = 2, effect_alpha = 0.25, effect_beta = 3, effect_k = 2, q = 0.9, nu = 3,
		num_chains = NULL, seed = NULL, verbose = getOption("bartMachine.verbose", TRUE), keep_leaf_y_avg = FALSE, wait = TRUE){
	assert_data_frame(X, min.cols = 1, min.rows = 2)
	if (is.logical(treatment)) treatment = as.numeric(treatment)
	assert_numeric(treatment, len = nrow(X), any.missing = FALSE)
	if (!all(treatment %in% c(0, 1)) || length(unique(treatment)) < 2){
		stop("treatment must be 0 or 1, with both values present.", call. = FALSE)
	}
	assert_numeric(y, len = nrow(X), any.missing = FALSE, finite = TRUE)
	assert_numeric(propensity, len = nrow(X), lower = 0, upper = 1, any.missing = FALSE, null.ok = TRUE)
	assert_int(num_trees, lower = 1)
	assert_int(num_effect_trees, lower = 1)
	assert_int(num_burn_in, lower = 0)
	assert_int(num_samples, lower = 1)
	assert_number(effect_alpha, lower = .Machine$double.eps, upper = 1)
	assert_number(effect_beta, lower = 0)
	assert_number(effect_k, lower = .Machine$double.eps)
	assert_int(num_chains, lower = 1, null.ok = TRUE)
	assert_int(seed, null.ok = TRUE)
	assert_flag(verbose)
	assert_flag(keep_leaf_y_avg)
	assert_flag(wait)
	if ("propensity" %in% names(X)){
		stop("A covariate cannot be named \"propensity\": the model adds a column of that name.", call. = FALSE)
	}
	if (anyNA(X) || any(vapply(X, function(column) is.factor(column) && anyNA(as.character(column)), NA))){ #anyNA() does not see NA as a level
		stop("bart_machine_bcf does not take missing values in X.", call. = FALSE)
	}
	propensity_model = scores_plan = NULL
	if (is.null(propensity)){
		scores_arguments = list(X, factor(treatment, levels = c(1, 0)), num_trees = 50, seed = seed, num_chains = num_chains, keep_leaf_y_avg = keep_leaf_y_avg,
			verbose = FALSE)
		if (wait){
			if (verbose) cat("estimating the propensity scores...\n")
			propensity_model = do.call(build_bart_machine, scores_arguments)
			propensity = propensity_model$p_hat_train
		} else { #the engine fits both models, and puts the scores where these are
			scores_plan = do.call(plan_of_build, scores_arguments)
			propensity = rep(0.5, nrow(X))
		}
	}
	Xp = cbind(X, propensity = propensity)
	pre = pre_process_training_data(Xp)
	m = pre$data
	storage.mode(m) = "double"
	num_cores = bart_machine_num_cores()
	sample_var_y = if (is.null(scores_plan)) bart_prior_variance_cpp(unname(cbind(m, treatment)), as.double(y), list(s_sq_y = if (ncol(m) + 1 < nrow(m)) "mse" else "var",
		impute = TRUE, sig_sq_est = NULL), as.integer(num_cores)) else NA_real_
	settings = bart_settings_cpp(list(num_trees = num_trees, num_burn_in = num_burn_in, num_iterations_after_burn_in = num_samples, alpha = alpha,
		beta = beta, k = k, q = q, nu = nu, mh_prob_steps = c(2.5, 2.5, 4) / 9, num_chains = if (is.null(num_chains)) NULL else num_chains,
		thin = 1L, dispersed_starts = FALSE, change_any_node = FALSE, mem_cache_for_speed = TRUE, seed = seed, keep_leaf_y_avg = keep_leaf_y_avg), pre, FALSE, sample_var_y,
		as.integer(num_cores))
	additions = list(treatment = as.double(treatment), effect_trees = num_effect_trees, effect_alpha = effect_alpha, effect_beta = effect_beta, effect_k = effect_k)
	#the rest needs the draws. built: the chains and draws of a model that was stopped early
	complete = function(fit, built){
		if (!is.null(built)){
			settings$num_chains = built$num_chains
			settings$num_samples = built$num_samples
		}
		object = list(fit = fit, engine_settings = settings, X = Xp, treatment = treatment, y = y, propensity = propensity,
			propensity_model = propensity_model, training_data_features = colnames(m), use_missing_data = FALSE,
			use_missing_data_dummies_as_covars = FALSE, num_trees = num_trees, num_effect_trees = num_effect_trees)
		class(object) = "bartMachineBCF"
		effects = bcf_effects(object)
		object$cate = effects$cate
		object$cate_draws = effects$cate_draws
		object$ate_draws = effects$ate_draws
		object
	}
	if (wait){
		return(complete(bart_build_augmented_cpp(unname(m), as.double(y), settings, additions, as.integer(num_cores), FALSE, verbose), NULL))
	}
	if (is.null(scores_plan)){
		started = list(id = bart_background_start_cpp(unname(m), as.double(y), settings, additions, as.integer(num_cores), FALSE), num_burn_in = num_burn_in,
			num_samples = settings$num_samples, num_chains = settings$num_chains, thin = 1L)
		return(new_background_fit(started, function(fit, built, seconds) complete(fit, built)))
	}
	scores = scores_plan$inputs
	started = bart_background_bcf_cpp(unname(m), max(which(colnames(m) == "propensity")) - 1L, as.double(y), settings, additions, scores$x, scores$settings,
		as.integer(num_cores))
	new_background_fit(started, function(fit, built, seconds){
		propensity_model <<- scores_plan$complete(list(fit = fit$scores_fit, num_chains = scores$settings$num_chains, num_samples = scores$settings$num_samples), seconds)
		propensity <<- propensity_model$p_hat_train
		Xp[[ncol(Xp)]] <<- propensity
		settings$sample_var_y <<- fit$sample_var_y
		complete(fit$fit, built)
	}, models = c("propensity", "outcome"), work = c(50, num_trees + num_effect_trees * sum(treatment) / length(treatment)), counted = 2) #same bits: for a message
}

#' Treatment Effects of a Bayesian Causal Forest
#'
#' @description
#' The posterior of the conditional average treatment effects \eqn{b(x)} of a model built by \code{\link{bart_machine_bcf}}, at its training
#' rows or at new data.
#' @param object An object of class ``bartMachineBCF''.
#' @param new_data A data frame with the columns of the training data, or \code{NULL} for the training rows.
#' @param propensity The propensity scores of the rows of \code{new_data}; if \code{NULL}, they are predicted by the propensity model of
#'   \code{object} (which the model has only if it estimated them).
#' @param conf_level The level of the credible intervals.
#'
#' @return A list with \code{cate} (posterior means), \code{cate_draws} (a row per row, a column per kept sample), \code{ate_draws} (the draws of
#'   the mean effect over the rows) and \code{intervals} (a matrix of the lower and upper ends of the credible intervals of the effects).
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n = 500
#' X = data.frame(x1 = runif(n), x2 = runif(n))
#' z = rbinom(n, 1, pnorm(X$x1 - 0.5))
#' y = 2 * X$x1 + (1 + X$x2) * z + rnorm(n, 0, 0.5)
#' bcf = bart_machine_bcf(X, z, y, seed = 1)
#' effects = bcf_effects(bcf, data.frame(x1 = 0.5, x2 = c(0, 0.5, 1)))
#' effects$cate
#' effects$intervals
#' }
#' @export
bcf_effects = function(object, new_data = NULL, propensity = NULL, conf_level = 0.95){
	assert_class(object, "bartMachineBCF")
	assert_data_frame(new_data, null.ok = TRUE)
	assert_number(conf_level, lower = 0, upper = 1)
	if (is.null(new_data)){
		m = pre_process_training_data(object$X)$data
	} else {
		if (is.null(propensity)){
			if (is.null(object$propensity_model)){
				stop("This model was given its propensity scores: give those of new_data too.", call. = FALSE)
			}
			propensity = predict(object$propensity_model, new_data, verbose = FALSE)
		}
		m = pre_process_new_data(cbind(new_data, propensity = propensity), object)
	}
	storage.mode(m) = "double"
	effects = bart_treatment_effects_cpp(object$fit$forest, object$fit$second_forest, unname(m), as.double(conf_level), as.integer(bart_machine_num_cores()))
	colnames(effects$intervals) = c("ci_lower", "ci_upper")
	effects
}

#' @rdname bart_machine_bcf
#' @param x An object of class ``bartMachineBCF''.
#' @param ... Ignored.
#' @return \code{print}: \code{x}, invisibly.
#' @export
print.bartMachineBCF = function(x, ...){
	cat("Bayesian causal forest (bartMachine) with", x$num_trees, "trees for mu(x) and", x$num_effect_trees, "for the effect b(x)\n")
	cat("training rows:", if (is.null(x$y)) x$num_units else length(x$y), " treated:", if (is.null(x$treatment)) x$num_treated else sum(x$treatment), "\n") #same bits: a count, printed only
	cat(sprintf("ATE (mean of b(x) over the training rows): %.4g, 95%% interval [%.4g, %.4g]\n", mean(x$ate_draws), #same bits: printed to 4 digits only
		stats::quantile(x$ate_draws, 0.025), stats::quantile(x$ate_draws, 0.975)))
	invisible(x)
}
