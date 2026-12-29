#' Update a Model with New Data
#'
#' @description
#' Takes new records into a fitted regression or binary classification model, without the long burn-in of a fit from scratch. The result is an
#' ordinary model of the old and the new records together; the model given is not changed. The result can be updated again.
#'
#' @details
#' Every Gibbs chain starts from the last posterior draw of the same chain of \code{bart_machine} (its trees, \eqn{\sigma^2}, and \code{k} if it is
#' sampled), sends all the records down these trees and runs \code{num_burn_in} iterations before it keeps draws. It draws as many samples as the
#' model had, with the same number of chains and the same settings; none of the old draws are kept.
#'
#' \strong{The posterior is that of a fit from scratch} to all the data: the scale of the response, the prior of \eqn{\sigma^2} and the model matrix are made
#' from all the records, as \code{\link{bartMachine}} makes them. The old trees decide only where the chains start. Trees change slowly, however,
#' so after many new records, or records from a relationship that has changed, a short burn-in can leave the chains near the old fit: use a larger
#' \code{num_burn_in} then, or fit the model again, and look at \code{\link{bart_machine_convergence_diagnostics}}.
#'
#' \strong{Updates work best when the new records resemble the old ones.} If the relationship has changed much, or a predictor that hardly varied before matters now, a new fit with
#' \code{\link{bartMachine}} to all the data is the safer choice. The diagnostics need not show the problem, as chains that all miss something agree with each other.
#'
#' With \code{sparse = TRUE} (the default of \code{\link{bartMachine}}) the split probabilities of the predictors are not taken over from the old model. They start at their prior means and
#' are drawn again after 10 iterations of the burn-in (after fewer than half of them if \code{num_burn_in} is 20 or less, so that they are always drawn before the first draw that is kept).
#' Otherwise a predictor without splits in the old trees would hardly ever be tried.
#'
#' In a benchmark on 20 data sets, whose records came in 2, 5 or 20 chunks, the held-out error was typically within 1\% of that of a fit from scratch, in random order and in the order of
#' a predictor, with little difference between burn-ins of 25 and 50. After many
#' updates the chains are long, which has the same effect as a long burn-in of a fit from scratch: on smooth functions somewhat larger errors and narrower intervals.
#'
#' Each iteration goes over all the records, old and new, so an update saves burn-in iterations, not the time of the draws that are kept. It takes about as long as a fit from scratch
#' with the same \code{num_burn_in}, and 0.6 to 0.8 of the time of one with the default 250 (with 4 chains); it holds the old model in memory too. It is of use where the chains need many iterations,
#' as each update goes on from where they were; where a short burn-in is enough, \code{bartMachine(num_burn_in = 50)} on all the data does as well.
#'
#' New levels of a factor and values that are missing for the first time (with \code{use_missing_data = TRUE}) are taken in. The columns of the model matrix
#' are matched by their names, and it is an error if one is gone or if the columns change in a model with a \code{cov_prior_vec}: fit those models again.
#'
#' Functions that fit further models with the settings of an updated one (such as \code{\link{var_selection_by_permute}}) do so from
#' scratch, with the burn-in of the first model.
#'
#' Models with additions to the sampler (\code{linear_covariates}, \code{random_intercepts}, \code{censored}, \code{heteroskedastic}, \code{quantile},
#' \code{nonparametric_errors}), a \code{response_transform}, \code{soft_splits}, more than two classes, and the models of the wrappers (such as
#' \code{\link{bart_machine_causal}}) cannot be updated yet. Neither can models without their training data: those read by
#' \code{\link{bart_machine_load}}, and by \code{\link{bart_machine_import}} unless they were exported with \code{include_training_data = TRUE}.
#'
#' @param bart_machine	An object of class ``bartMachine'' (regression or binary classification).
#' @param X_new			A data frame with the new records. It must have the columns of the training data, in any order.
#' @param y_new			Their responses: numbers for regression, or labels among the two levels of the model's response for classification.
#' @param num_burn_in	The number of Gibbs iterations of each chain that are discarded before draws are kept, at least 2.
#' @param seed			An integer that makes the update reproducible, as in \code{\link{bartMachine}}. The default \code{NULL} draws a fresh one.
#' @param verbose		If \code{TRUE}, progress is printed.
#'
#' @return
#' An object of class ``bartMachine'' for all the records, the old ones first.
#'
#' @seealso
#' \code{\link{bartMachine}}, \code{\link{bart_machine_export}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' X = data.frame(x1 = runif(300), x2 = runif(300))
#' y = 3 * X$x1 + rnorm(300)
#' bart_machine = bartMachine(X[1 : 200, ], y[1 : 200], num_trees = 10, verbose = FALSE)
#' bart_machine = bart_machine_update(bart_machine, X[201 : 300, ], y[201 : 300], verbose = FALSE)
#' bart_machine$n
#' @export
bart_machine_update = function(bart_machine, X_new, y_new, num_burn_in = 50, seed = NULL, verbose = getOption("bartMachine.verbose", TRUE)){
	assert_data_frame(X_new)
	assert_int(num_burn_in, lower = 2) #with 1, the first draw kept would have the split probabilities that the chain starts with
	assert_int(seed, null.ok = TRUE)
	assert_flag(verbose)
	old = training_data_to_update(bart_machine, "bart_machine_update()")
	if (nrow(X_new) == 0){
		stop("X_new has no rows.", call. = FALSE)
	}
	if (length(y_new) != nrow(X_new)){
		stop("y_new has ", length(y_new), " values but X_new has ", nrow(X_new), " rows: give one response per row.", call. = FALSE)
	}
	X = with_new_rows(old$X, X_new)
	y = with_new_responses(old$y, y_new, bart_machine)
	if (!is.null(old$cov_prior_vec)){
		features = data_to_model_matrix(X, bart_machine$use_missing_data_dummies_as_covars, factor_orders = old$factor_orders)$names
		if (!identical(features, bart_machine$training_data_features_with_missing_features)){
			stop("The new data change the columns of the model matrix, and cov_prior_vec has one weight for each of the old ones: ",
				"fit the model again with bartMachine() and a new cov_prior_vec.", call. = FALSE)
		}
	}

	assign("UPDATE_FROM", bart_machine, bartMachine_globals)
	on.exit(rm("UPDATE_FROM", envir = bartMachine_globals))
	updated = build_bart_machine(X, y,
		num_trees = bart_machine$num_trees, num_burn_in = num_burn_in, num_samples = bart_machine$num_iterations_after_burn_in,
		alpha = bart_machine$alpha, beta = bart_machine$beta, k = bart_machine$k, q = bart_machine$q, nu = bart_machine$nu,
		prob_rule_class = bart_machine$prob_rule_class, mh_prob_steps = bart_machine$mh_prob_steps, run_in_sample = isTRUE(bart_machine$run_in_sample),
		s_sq_y = old$s_sq_y, sig_sq_est = if (isTRUE(bart_machine$sig_sq_est_given)) bart_machine$sig_sq_est else NULL,
		cov_prior_vec = old$cov_prior_vec, interaction_constraints = old$interaction_constraints,
		use_missing_data = bart_machine$use_missing_data, missing_indicators = bart_machine$use_missing_data_dummies_as_covars,
		impute_for_lm = isTRUE(bart_machine$impute_missingness_with_x_j_bar_for_lm), mem_cache_for_speed = !isFALSE(bart_machine$mem_cache_for_speed),
		seed = seed, verbose = verbose, num_chains = bart_machine_get_num_chains(bart_machine), thin = bart_machine_get_thin(bart_machine),
		num_cuts = bart_machine$num_cuts, change_any_node = isTRUE(bart_machine$change_any_node), sample_k = isTRUE(bart_machine$sample_k),
		sparse = isTRUE(bart_machine$sparse), factor_orders = old$factor_orders, keep_leaf_y_avg = old$keep_leaf_y_avg)

	#models fitted from scratch with these settings (refit_settings()) need the burn-in and the starts of the first model
	updated$engine_settings$num_burn_in = old$num_burn_in
	updated$dispersed_starts = updated$engine_settings$dispersed_starts = isTRUE(bart_machine$dispersed_starts)
	updated$num_warm_start = updated$engine_settings$num_warm_start = if (is.null(bart_machine$num_warm_start)) 0L else as.integer(bart_machine$num_warm_start)
	updated$chains_follow_cores = !isFALSE(bart_machine$chains_follow_cores)
	updated
}

##private: the training data of a model that can be updated, with what else an update needs and the model does not hold in this form: the priors as the user
##gave them, k at the end of every chain, and the burn-in of a fit from scratch. It is what an exported file has
##as "training_data" (export_format.md). what: the function, for the errors
training_data_to_update = function(bart_machine, what){
	if (!inherits(bart_machine, "bartMachine") || !isTRUE(bart_machine$pred_type %in% c("regression", "classification"))){
		stop(what, " is for regression and binary classification models only: fit this model again with all the data.", call. = FALSE)
	}
	if (!is.null(bart_machine$additions) || models_log_response(bart_machine) || is_soft(bart_machine)){
		stop(what, " does not support models with additions to the sampler (such as linear_covariates, random_intercepts or quantile), a response_transform or soft_splits: ",
			"fit this model again with all the data.", call. = FALSE)
	}
	check_model(bart_machine)
	if (!is.null(bart_machine$training_data)){ #read from a file that has them
		return(bart_machine$training_data)
	}
	if (isTRUE(bart_machine$imported)){
		stop(what, " needs the training data, which this model does not have, as it was read from a file. Export the original model with ",
			"bart_machine_export(bart_machine, file, include_training_data = TRUE) and import that file, or fit the model again.", call. = FALSE)
	}
	factor_orders = if (is.null(bart_machine$factor_orders)) 0L else as.integer(bart_machine$factor_orders)
	matrix = data_to_model_matrix(bart_machine$X, bart_machine$use_missing_data_dummies_as_covars, factor_orders = factor_orders)
	#the default weights share the weight of a predictor among its dummies (default_weights() in src/bart_options.cpp): an update makes them anew
	default_weights = if (length(matrix$factor_lengths) > 0) ifelse(matrix$num_levels > 0, 1 / matrix$num_levels, 1) else NULL
	weights = bart_machine$cov_prior_vec
	last_row = function(record) if (is.null(record)) NULL else as.numeric(record[nrow(record), ])
	list(
		X = bart_machine$X,
		y = bart_machine$y,
		s_sq_y = if (is.null(bart_machine$s_sq_y_asked)) bart_machine$s_sq_y else bart_machine$s_sq_y_asked,
		cov_prior_vec = if (length(weights) == 0 || isTRUE(all.equal(as.numeric(weights), default_weights))) NULL else as.numeric(weights),
		interaction_constraints = if (length(bart_machine$interaction_constraints) == 0) NULL else
			lapply(bart_machine$interaction_constraints, function(columns) unique(names(bart_machine$X)[matrix$data_column[columns + 1L] + 1L])),
		factor_orders = factor_orders,
		keep_leaf_y_avg = isTRUE(bart_machine$keep_leaf_y_avg),
		num_burn_in = as.integer(bart_machine$engine_settings$num_burn_in),
		chain_ends = list(k = last_row(bart_machine$fit$ks))
	)
}

##private: where the chains of an update start, for bart_update_cpp. features: the columns of the new model matrix
update_start = function(bart_machine, features){
	old_features = bart_machine$training_data_features_with_missing_features
	columns = if (identical(old_features, features)) seq_along(features) else match(old_features, features)
	if (anyNA(columns) || anyDuplicated(columns)){
		stop("The columns of the model matrix with the new data cannot be matched with those of the model (", paste(old_features[is.na(columns)], collapse = ", "),
			"): fit the model again with all the data.", call. = FALSE)
	}
	ends = training_data_to_update(bart_machine, "bart_machine_update()")$chain_ends
	list(forest = bart_machine$fit$forest, kept_sigsqs = as.numeric(bart_machine$fit$kept_sigsqs), columns = columns - 1L, k = ends$k)
}

##private: the training data with the rows of X_new after them
with_new_rows = function(X, X_new){
	absent = setdiff(names(X), names(X_new))
	if (length(absent) > 0){
		stop("X_new does not have these columns of the training data: ", paste(absent, collapse = ", "), ".", call. = FALSE)
	}
	extra = setdiff(names(X_new), names(X))
	if (length(extra) > 0){
		warning("X_new has columns that are not in the training data, which are ignored: ", paste(extra, collapse = ", "), ".", call. = FALSE)
	}
	columns = lapply(names(X), function(name){
		old = X[[name]]
		new = X_new[[name]]
		if (length(dim(old)) == 2 || length(dim(new)) == 2){
			if (!identical(dim(old)[2], dim(new)[2])){
				stop("The column ", name, " of X_new is not a matrix like that of the training data.", call. = FALSE)
			}
			return(I(rbind(as.matrix(old), as.matrix(new))))
		}
		if (is.factor(old)){ #its levels first, as they are; a new one after them
			values = as.character(new)
			return(factor(c(as.character(old), values), levels = c(levels(old), setdiff(sort(unique(values)), levels(old))), ordered = is.ordered(old),
				exclude = if (anyNA(levels(old))) NULL else NA))
		}
		if (is.character(old)){
			return(c(old, as.character(new)))
		}
		if ((is.numeric(old) || is.logical(old)) && !(is.numeric(new) || is.logical(new))){
			stop("The column ", name, " is numeric in the training data but not in X_new.", call. = FALSE)
		}
		c(old, new)
	})
	names(columns) = names(X)
	structure(columns, class = "data.frame", row.names = .set_row_names(nrow(X) + nrow(X_new)))
}

##private: the responses with the new ones after them
with_new_responses = function(y, y_new, bart_machine){
	if (anyNA(y_new)){
		stop("y_new has ", sum(is.na(y_new)), " missing values: drop those rows before the update.", call. = FALSE) #same bits: a count of missing values, exact
	}
	if (bart_machine$pred_type == "regression"){
		if (!is.numeric(y_new)){
			stop("y_new must be numeric, as the model is a regression.", call. = FALSE)
		}
		return(c(as.numeric(y), as.numeric(y_new)))
	}
	unknown = setdiff(as.character(y_new), bart_machine$y_levels)
	if (length(unknown) > 0){
		stop("y_new has labels that are not among the model's classes (", paste(bart_machine$y_levels, collapse = ", "), "): ", paste(unknown, collapse = ", "), ".", call. = FALSE)
	}
	factor(c(as.character(y), as.character(y_new)), levels = bart_machine$y_levels)
}
