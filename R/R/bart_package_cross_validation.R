##performs out-of-sample error estimation for a BART model
#' Estimate Out-of-sample Error with K-fold Cross validation
#'
#' @description
#' Builds a BART model using a specified set of arguments to \code{build_bart_machine} and estimates the out-of-sample performance by using k-fold cross validation.
#'
#' @details
#' For each fold, a new BART model is trained (using the same set of arguments) and its performance is evaluated on the holdout piece of that fold. For regression, the prior on the error variance of each fold's model is computed from the fold's training rows exactly as \code{build_bart_machine} would compute it for a model of those rows (see \code{s_sq_y}); a \code{sig_sq_est} passed in \code{...} is used as given by every fold's model. Every fold's model gets the \code{interaction_constraints} and \code{num_chains} passed in \code{...}; for regression, when \code{num_chains} is not set each fold's model has one chain.
#' @param X Data frame of predictors. Factors are automatically converted to dummies internally.
#' @param y Vector of response variable. If \code{y} is \code{numeric} or \code{integer}, a BART model for regression is built. If \code{y} is a factor with two levels, a BART model for classification is built.
#'   An ordered factor with three or more levels gives an ordinal model, which may have \code{linear_covariates} and \code{random_intercepts} (in \code{\dots}).
#' @param k_folds Number of folds to cross-validate over. This argument is ignored if \code{folds_vec} is non-null.
#'   Write its name, as that of every argument after \code{y}: \code{k} is the prior's.
#' @param folds_vec An integer vector of indices specifying which fold each observation belongs to.
#' @param verbose Prints information about progress of the algorithm to the screen.
#' @param loss_function For regression: \code{"log_density"} returns the log predictive densities of the held-out responses too, which judge the whole predictive
#'   distribution and not only its mean (see \code{\link{bartMachineCV}}). Default is \code{NULL}, the same as \code{"rmse"}: only the errors of the predictions.
#' @param summarize_posterior_via For regression: whether the prediction of a held-out row is the \code{"mean"} (the default), the \code{"median"} or the \code{"mode"} of its posterior
#'   draws, as in \code{\link{predict.bartMachine}}. The errors are those of these predictions; the models are the same.
#' @param \dots Additional arguments to be passed to \code{build_bart_machine}, with its defaults: \code{k}, the prior's, is 2 by default, and 5 when \code{quantile} is
#'   given; a \code{k} that you give is always used as it is. \code{linear_covariates}, \code{random_intercepts}, a censored response and \code{nonparametric_errors = TRUE} are refused, unless the response is ordinal.
#'
#' @return
#' For regression models, a list with the following components is returned:
#'   \item{y_hat}{Predictions for the observations computed on the fold for which the observation was omitted from the training set.}
#'   \item{L1_err}{Aggregate L1 error across the folds.}
#'   \item{L2_err}{Aggregate L2 error across the folds.}
#'   \item{rmse}{Aggregate RMSE across the folds.}
#'   \item{folds}{Vector of indices specifying which fold each observation belonged to.}
#'
#' With \code{loss_function = "log_density"} also \code{log_density}, the mean over the observations of the out-of-fold log predictive density of the response, on the
#' scale of \code{y} (larger is better; \code{\link{bartMachineCV}} minimizes its negative), and \code{pointwise_log_density}, that of each observation. With the same
#' \code{seed}, folds and settings they are the numbers that \code{\link{log_predictive_density}} computes for a built model. The seeds of the folds' models are then
#' those of that function, so the predictions differ from those without the argument as two seeds do. (With \code{response_transform = "log"} the
#' models are those without the argument, and the numbers of \code{log_predictive_density()} come from other seeds.)
#'
#' Models with \code{heteroskedastic = TRUE} (in \code{\dots}, with \code{num_variance_trees} and \code{variance_prior_sd} if wanted) are cross-validated like others; the hyperparameters \code{nu} and \code{q} have no effect on them.
#'
#' With \code{quantile} (see the section ``Quantile regression'' in \code{\link{bartMachine}}), \code{y_hat} is the quantile and the errors are, instead of these three,
#' \code{check_loss} (the mean check loss), \code{PseudoR1} (1 minus its ratio to that of the best constant) and \code{share_below} (the share of the
#' responses at most their predictions, about \code{quantile} for a good model).
#' 
#' For classification models, a list with the following components is returned:
#' 
#'   \item{y_hat}{Class predictions for the observations computed on the fold for which the observation was omitted from the training set.}
#'     \item{phat}{Probability estimates of the first level of \code{y} (or of \code{"1"} when the levels are 0 and 1) for the observations computed on the fold for which the observation was omitted from the training set. Other measures, such as the area under the ROC curve, which is not among the components, can be computed from them, e.g. with the package \pkg{pROC}.}
#'   \item{confusion_matrix}{Aggregate confusion matrix across the folds.}
#'     \item{misclassification_error}{Total misclassification error across the folds (rounded to three decimals).}
#'     \item{brier_score}{Mean squared difference between the out-of-fold probability and the indicator of the level it is the probability of (the Brier score). That level is the first level of \code{y}, or \code{"1"} when the levels of \code{y} are 0 and 1, as in \code{\link{predict.bartMachine}}.}
#'     \item{log_loss}{Mean negative log-likelihood of the observed levels under the out-of-fold probabilities, with the probabilities clipped to [1e-15, 1 - 1e-15].}
#'     \item{folds}{Vector of indices specifying which fold each observation belonged to.}
#'
#' For ordinal models, a list with the components of classification is returned, where \code{y_hat} is an ordered factor of the most probable levels, the
#' probabilities (\code{phat}) are a matrix with a column per level, the Brier score and the log loss are the multiclass ones, and there is also
#'   \item{ranked_probability_score}{The sum over the cutpoints of the Brier scores of \eqn{P(y \le k)}{P(y <= k)} (see \code{loss_function} in \code{\link{bartMachineCV}}).}
#'
#' @seealso
#' \code{\link{bartMachine}}
#'
#' @author
#' Adam Kapelner
#'
#' @note
#' This function is parallelized by the number of cores set in \code{\link{set_bart_machine_num_cores}}.
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 5
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' #evaluate default BART on 5 folds
#' k_fold_val = k_fold_cv(X, y)
#' print(k_fold_val$rmse)
#' }
#' @export
k_fold_cv = function(X, y, ..., k_folds = 5, folds_vec = NULL, verbose = FALSE, loss_function = NULL, summarize_posterior_via = "mean"){
  args = accept_old_names(list(...), pass_on = TRUE)
  if (isFALSE(args$wait)){
    stop("k_fold_cv() has no wait = FALSE: it returns errors, not a model, and a part of the folds would give none. bartMachineCV() has it.", call. = FALSE)
  }
  args$wait = NULL
  # Validate arguments
  assert_data_frame(X)
  assert_atomic_vector(y)
  assert_number(k_folds, lower = 2) # Inf: leave-one-out
  assert_integerish(folds_vec, null.ok = TRUE)
  assert_flag(verbose)
  assert_choice(loss_function, REGRESSION_LOSSES, null.ok = TRUE)
  assert_choice(summarize_posterior_via, POSTERIOR_SUMMARIES)

	
	if (!inherits(X, "data.frame")){
		stop("The training data X must be a data frame.")
	}
	if (!(class(y)[1] %in% c("numeric", "integer", "factor", "ordered"))){
		stop("y must be numeric or a factor; this one is ", class(y)[1], ". For classification, convert it with factor(y).", call. = FALSE)
	}	
    if (!is.null(folds_vec) & !inherits(folds_vec, "integer")){
	  stop("folds_vec must give the fold of each row: a vector of integers, one per row of X.", call. = FALSE)  
    }
	
	if (!is.null(loss_function) && !is.numeric(y)){
		stop("loss_function is for regression: for a factor, k_fold_cv() returns every loss.", call. = FALSE)
	}
	if (!is.numeric(y)){
		check_summary_of_probabilities(summarize_posterior_via)
	}
	density = identical(loss_function, "log_density")
	if (density && !is.null(args$quantile)){
		stop("loss_function = \"log_density\" does not support quantile: the model is one of a quantile, not of the distribution of the response. Compare check_loss.", call. = FALSE)
	}
	n = nrow(X)
	if (k_folds == Inf){ #leave-one-out
		k_folds = n
	}
	folds_vec = check_or_draw_folds(folds_vec, k_folds, n, args$seed)
	if (is.ordered(y) && nlevels(y) > 2){ #an ordinal model (bart_package_ordinal.R)
		cv = cross_validate_ordinal_grid(X, y, folds_vec, NULL, args, verbose)
		if (verbose){
			cat("\n")
		}
		return(out_of_fold_results_ordinal(cv$template, y, cv$probabilities[, , 1], folds_vec))
	}
	if (!is.null(args$response_transform)){
		assert_choice(args$response_transform, RESPONSE_TRANSFORMS, .var.name = "response_transform")
		if (args$response_transform != "none"){
			return(k_fold_cv_transformed(X, y, folds_vec, args, verbose, density, summarize_posterior_via))
		}
	}
	if (!is.null(args$quantile)){
		return(k_fold_cv_quantile(X, y, folds_vec, args, verbose, summarize_posterior_via))
	}
	#one point of a grid: the hyperparameters given, or the defaults of bartMachine
	cv = cross_validate_grid(X, y, folds_vec, NULL, args, verbose, density = density, summarize_posterior_via = summarize_posterior_via)
	if (verbose){
		cat("\n")
	}
	out_of_fold_results(cv$template, y, cv$y_hat[, 1], folds_vec, if (density) cv$ln_density[, 1])
}

##the losses of a regression (loss_function of k_fold_cv and bartMachineCV)
REGRESSION_LOSSES = c("rmse", "log_density")

##private: the folds the user gave or k_folds random ones, drawn in C++. They depend on the seed, if one is given, and otherwise
##on R's random numbers, so that set.seed() works.
check_or_draw_folds = function(folds_vec, k_folds, n, seed){
	if (!is.null(folds_vec)){
		return(folds_vec)
	}
	if (k_folds <= 1 || k_folds > n){
		stop("k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).", call. = FALSE)
	}
	bart_random_folds_cpp(n, as.integer(k_folds), seed_or_from_r(seed))
}

seed_or_from_r = function(seed){
	if (is.null(seed)) sample.int(.Machine$integer.max, 1) else as.integer(seed)
}

##private: the out-of-fold predictions at every point of a grid (a data frame with num_trees, k, nu, q and alpha; NULL: the single
##point given by args), a column each, and the template: a model of all the rows that is set up but not sampled, whose data and
##settings the fold models take. The engine builds all models, of all folds and points, in parallel. The prior on the error variance
##of every fold model is computed from its training rows, as build_bart_machine computes it. density: for regression, also ln_density, the log predictive
##densities of the responses at every point, on the scale of y, by models with the seeds of log_predictive_density(). summarize_posterior_via: what the predictions are of the draws.
cross_validate_grid = function(X, y, folds_vec, grid, args, verbose, chain_share = 1, share_models = TRUE, density = FALSE, summarize_posterior_via = "mean"){
	args$run_in_sample = NULL #of the last model, not of these
	first_point = if (is.null(grid)) NULL else as.list(grid[1, c("num_trees", "k", "nu", "q", "alpha")])
	template = do.call(build_bart_machine_without_gibbs_sampling, c(list(X = X, y = y,
			run_in_sample = FALSE, verbose = FALSE), first_point, args))
	if (is.null(grid)){
		grid = as.data.frame(template[c("num_trees", "k", "nu", "q", "alpha")])
	}
	assert_numeric(grid$nu, lower = .Machine$double.eps, .var.name = "nu")
	assert_numeric(grid$q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps, .var.name = "q")
	quantiles = if (template$pred_type == "regression") bart_sigsq_prior_quantiles_cpp(grid$nu, grid$q) else rep(NA_real_, nrow(grid))
	folds = sort(unique(folds_vec))
	y_hat = cross_validate_by_engine("bart_cross_validate_cpp", template, training_predictors(template), engine_response(template),
			refit_settings(template, one_chain = template$pred_type == "regression", chain_share = chain_share), prior_variance_settings(template),
			match(folds_vec, folds), length(folds), cbind(grid$k, grid$nu, quantiles, grid$alpha, grid$num_trees), share_models,
			as.integer(bart_machine_num_cores()), verbose, variance_trees_of(template), models_log_response(template), density, variance_prior_sd_of(template$additions), summarize_posterior_via)
	ln_density = attr(y_hat, "ln_density")
	attr(y_hat, "ln_density") = NULL
	list(y_hat = y_hat, template = template, ln_density = ln_density)
}

##private: a search for the hyperparameters within the ranges of the values in a grid, by the engine. Returns a data frame with a row per
##trial in the order in which they were made. Models, folds and seeds are those of cross_validate_grid().
search_hyperparameters = function(X, y, folds_vec, grid, method, budget, loss, args, verbose, chain_share = 1, share_models = TRUE){
	args$run_in_sample = NULL #of the last model, not of these
	template = do.call(build_bart_machine_without_gibbs_sampling, c(list(X = X, y = y,
			run_in_sample = FALSE, verbose = FALSE), as.list(grid[1, c("num_trees", "k", "nu", "q", "alpha")]), args))
	assert_numeric(grid$nu, lower = .Machine$double.eps, .var.name = "nu")
	assert_numeric(grid$q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps, .var.name = "q")
	folds = sort(unique(folds_vec))
	trials = cross_validate_by_engine("bart_search_hyperparameters_cpp", template, training_predictors(template), engine_response(template),
			refit_settings(template, one_chain = template$pred_type == "regression", chain_share = chain_share), prior_variance_settings(template),
			match(folds_vec, folds), length(folds), search_ranges(grid),
			method, budget, loss, template$prob_rule_class, seed_or_from_r(args$seed), share_models, as.integer(bart_machine_num_cores()), verbose,
			variance_trees_of(template), models_log_response(template), variance_prior_sd_of(template$additions))
	trials_data_frame(trials)
}
##private: the number of trees of the variance forest, 0 without one
variance_trees_of = function(bart_machine) if (isTRUE(bart_machine$additions$heteroskedastic)) bart_machine$additions$num_variance_trees else 0L

##private: the smallest and the largest value of every hyperparameter in a grid, and the trials of a search within them as a data frame
search_ranges = function(grid) vapply(grid[c("k", "nu", "q", "alpha", "num_trees")], function(v) range(v) + 0, c(0, 0))
trials_data_frame = function(trials){
	colnames(trials) = c("k", "nu", "q", "alpha", "num_trees", "share", "oos_error", "round")
	as.data.frame(trials)
}

##private: what k_fold_cv returns, from the out-of-fold predictions and, if they are wanted, log densities
out_of_fold_results = function(template, y, y_hat, folds_vec, ln_density = NULL){
	is_classification = template$pred_type == "classification"
	errors = bart_errors_cpp(engine_response(template), y_hat, is_classification, template$prob_rule_class)
	if (!is_classification){
		return(c(list(y_hat = y_hat), errors, density_results(ln_density), list(folds = folds_vec)))
	}
	#y_hat is the probability of the model's first level, which is "1" when y's levels are 0 and 1, not necessarily levels(y)[1]
	y_levels = levels(y)
	labels = factor(ifelse(y_hat > template$prob_rule_class, template$y_levels[1], template$y_levels[2]), levels = y_levels)
	in_order = match(y_levels, as.character(template$y_levels))
	table_of_errors = confusion_matrix(matrix(errors$counts, 2)[in_order, in_order], y_levels)
	list(y_hat = labels, phat = y_hat, confusion_matrix = table_of_errors, misclassification_error = table_of_errors[3, 3],
		brier_score = errors$brier_score, log_loss = errors$log_loss, folds = folds_vec)
}

##private: the components of the log densities, none without them
density_results = function(ln_density){
	if (is.null(ln_density)) NULL else list(log_density = bart_log_score_cpp(ln_density)[["mean"]], pointwise_log_density = ln_density)
}
