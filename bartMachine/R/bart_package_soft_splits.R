##Soft trees (soft_splits = TRUE), a prototype for regression: src/bart_soft.h has the model, calibration/soft_splits/ the study

##private: whether the model's trees are soft
is_soft = function(bart_machine) isTRUE(bart_machine$soft_splits)

##private: stops for what soft trees do not support, before anything is fitted. args: the arguments of build_bart_machine, y the response
stop_if_not_for_soft_splits = function(y, args){
	unsupported = c(
		"a response that is a factor (only regression)" = is.factor(y),
		"use_missing_data = TRUE" = args$use_missing_data,
		"missing_indicators = TRUE" = args$missing_indicators,
		"interaction_constraints" = !is.null(args$interaction_constraints),
		"num_cuts" = !is.null(args$num_cuts),
		"change_any_node = TRUE" = args$change_any_node,
		"dispersed_starts = TRUE" = args$dispersed_starts,
		"num_warm_start" = args$num_warm_start > 0,
		"linear_covariates" = !is.null(args$linear_covariates),
		"random_intercepts" = !is.null(args$random_intercepts),
		"censored or y_upper" = !is.null(args$censored) || !is.null(args$y_upper),
		"heteroskedastic = TRUE" = args$heteroskedastic,
		"quantile" = !is.null(args$quantile),
		"nonparametric_errors = TRUE" = !isFALSE(args$nonparametric_errors),
		"error_prior" = !is.null(args$error_prior),
		"response_transform" = args$response_transform != "none",
		"keep_leaf_y_avg = TRUE" = args$keep_leaf_y_avg,
		"print_tree_illustrations = TRUE" = args$print_tree_illustrations)
	if (any(unsupported)){
		stop("soft_splits = TRUE is a prototype that does not support ", paste(names(unsupported)[unsupported], collapse = ", "), ".", call. = FALSE)
	}
	if (isTRUE(get0("SKIP_GIBBS_SAMPLING", envir = bartMachine_globals, inherits = FALSE))){
		stop("soft_splits = TRUE is a prototype that does not support cross-validation.", call. = FALSE)
	}
}

##private: 95% and other intervals of a soft model, whose trees the other interval routines of the engine cannot read. sigsqs: NULL for f(x)
soft_intervals = function(bart_machine, new_data, conf_level, sigsqs = NULL, num_draws_per_row = NULL){
	bart_intervals_of_draws_cpp(posterior_draws(bart_machine, new_data), sigsqs, as.double(conf_level),
		if (is.null(num_draws_per_row)) 0L else as.integer(num_draws_per_row), bart_machine$engine_settings$seed, as.integer(bart_machine_num_cores()))
}
