##Quantile BART (the argument quantile of build_bart_machine): f(x) is a quantile of the response instead of its mean, through asymmetric Laplace errors
##(src/bart_quantile.h). It is an addition to the sampler: the component additions$quantile is the probability, absent from other models. The trees, their
##predictions, the credible intervals and the checks of convergence are as for a regression; what needs the mean of y or normal errors is either about the
##quantile here (the check loss instead of squared errors) or stops with stop_if_quantile().

##private: stops unless the quantile fits the response and the other arguments
check_quantile = function(quantile, y, censored, y_upper, heteroskedastic, response_transform, num_warm_start){
	if (is.null(quantile)){
		return(invisible(NULL))
	}
	if (quantile <= 0 || quantile >= 1){
		stop("quantile must be strictly between 0 and 1.", call. = FALSE)
	}
	if (!is.numeric(y)){
		stop("quantile is for regression: y must be numeric.", call. = FALSE)
	}
	if (!is.null(censored) || !is.null(y_upper)){
		stop("quantile does not support censored or y_upper.", call. = FALSE)
	}
	if (heteroskedastic){
		stop("quantile does not support heteroskedastic = TRUE: a quantile model needs no model of the variance, as each quantile has trees of its own.", call. = FALSE)
	}
	if (response_transform != "none"){
		stop("quantile does not support response_transform = \"", response_transform, "\": give log(y) as the response and take exp() of the predictions and ",
			"the ends of the credible intervals, as the quantiles of y are exp() of those of log(y).", call. = FALSE)
	}
	if (num_warm_start > 0){
		stop("quantile does not support num_warm_start.", call. = FALSE)
	}
	invisible(NULL)
}

##private: the probability of the quantile that a model is of, NULL for other models
model_quantile = function(bart_machine) bart_machine$additions$quantile

##private: for functions that need the mean of the response or normal errors
stop_if_quantile = function(bart_machine, what, advice = NULL){
	if (!is.null(model_quantile(bart_machine))){
		stop(what, " does not support quantile models (this one was built with quantile = ", model_quantile(bart_machine), ")", if (is.null(advice)) "." else paste0(": ", advice),
			call. = FALSE)
	}
	invisible(bart_machine)
}

##private: a quantile model with its in-sample statistics, which are those of the check loss
with_quantile_in_sample = function(bart_machine, y){
	errors = bart_quantile_errors_cpp(as.numeric(y), bart_machine$y_hat_train, model_quantile(bart_machine))
	bart_machine$check_loss_train = errors$check_loss
	bart_machine$PseudoR1 = errors$PseudoR1
	bart_machine$share_below_train = errors$share_below
	bart_machine
}

##private: k_fold_cv for a quantile model. The engine's cross-validation builds plain regressions only, so each fold's model is built here
k_fold_cv_quantile = function(X, y, folds_vec, args, verbose, summarize_posterior_via = "mean"){
	args$run_in_sample = NULL
	args$verbose = NULL
	if (is.null(args$num_chains)){ #one chain, as in every cross-validation of a regression: the result does not depend on the cores
		args$num_chains = 1L
	}
	y_hat = rep(NA_real_, length(y))
	for (fold in sort(unique(folds_vec))){
		held_out = folds_vec == fold
		model = do.call(build_bart_machine, c(list(X = X[!held_out, , drop = FALSE], y = y[!held_out], run_in_sample = FALSE, verbose = FALSE), args))
		y_hat[held_out] = predict(model, X[held_out, , drop = FALSE], verbose = FALSE, summarize_posterior_via = summarize_posterior_via)
		if (verbose){
			cat(".")
		}
	}
	if (verbose){
		cat("\n")
	}
	c(list(y_hat = y_hat), bart_quantile_errors_cpp(as.numeric(y), y_hat, args$quantile), list(folds = folds_vec))
}

##private: an export of version 3, which is version 2 of a quantile model, as version 2. The number is another so that a version of the package that does not know
##quantiles refuses the file: it would take the predictions for means
quantile_export_as_version_2 = function(exported){
	if (!identical(as.integer(exported$format_version), 3L)){
		return(exported)
	}
	quantile = exported$additions$description$quantile
	if (!is.numeric(quantile) || length(quantile) != 1 || !isTRUE(quantile > 0 && quantile < 1) || !identical(quantile, exported$additions$fit$quantile)){
		stop("The file has version 3 of the export format but not the quantile of a quantile model.", call. = FALSE)
	}
	exported$format_version = 2L
	exported
}
