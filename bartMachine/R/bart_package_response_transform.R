##Models of a transformed response (response_transform of build_bart_machine, 2.3.0). With "log" the model is one of log(y): its field y,
##its residuals and its sigma^2 are on the logarithmic scale, and so is everything that refits or inspects it (the checks of the assumptions,
##the tests, variable importance, partial dependence, convergence). Only predictions return to the scale of y: predict(),
##bart_machine_get_posterior(), calc_credible_intervals(), calc_prediction_intervals() and what is made of them. Off, the field
##response_transform is absent, as in the models made before the option.

RESPONSE_TRANSFORMS = c("none", "log")

##private: the response as it is modelled, after checking that the transform fits it
transform_response = function(y, response_transform, censored, y_upper){
	if (response_transform == "none"){
		return(y)
	}
	if (!is.numeric(y)){
		stop("response_transform = \"log\" is for regression: y must be numeric.", call. = FALSE)
	}
	if (!is.null(censored) || !is.null(y_upper)){
		stop("response_transform = \"log\" does not support censored or y_upper: give log(y) (and log(y_upper)) as the response instead.", call. = FALSE)
	}
	not_positive = sum(y <= 0, na.rm = TRUE) #same bits: a count, exact
	if (not_positive > 0){
		stop("response_transform = \"log\" needs y > 0, but ", not_positive, " of the ", length(y), " values are not. For a response with zeros see bart_machine_hurdle().", call. = FALSE)
	}
	log(y)
}

models_log_response = function(bart_machine){
	identical(bart_machine$response_transform, "log")
}

##private: the same model with its predictions left on the scale on which it was fitted
on_modelled_scale = function(bart_machine){
	bart_machine$response_transform = NULL
	bart_machine
}

##private: the response of the training data on the scale of the predictions
response_on_prediction_scale = function(bart_machine){
	if (models_log_response(bart_machine)) exp(bart_machine$y) else bart_machine$y
}

##private: functions that cannot hold or take a model of a transformed response
stop_if_response_transformed = function(bart_machine, what){
	if (models_log_response(bart_machine)){
		stop(what, " does not support models with response_transform = \"log\" yet: save them with saveRDS().", call. = FALSE)
	}
}

##private: draws of E(y | x) = exp(f(x) + sigma^2 / 2) at prepared rows of a model of log(y), a row per record and a column per kept
##sample. The variance is that of the draw, and of the row for a heteroskedastic model.
response_mean_draws = function(bart_machine, processed_data){
	if (is.null(bart_machine$additions)){
		f = posterior_draws(bart_machine, processed_data)
		return(exp(f + rep(bart_machine$fit$kept_sigsqs / 2, each = nrow(f))))
	}
	post = additions_posterior(bart_machine, processed_data)
	exp(post$draws + post$noise_variance / 2)
}

##private: summarize(draws of E(y | x), the prepared rows they are for) for a few rows at a time, so that the draws of many rows are never all in memory.
##combine: c for a vector, rbind for a matrix
summarize_response_mean = function(bart_machine, processed_data, summarize, combine){
	n = nrow(processed_data)
	rows_at_once = max(1, floor(MAX_CACHED_DRAWS / forest_num_samples(bart_machine$fit$forest)))
	if (n <= rows_at_once || !is.null(bart_machine$additions)){ #the additions carry the groups and linear covariates of all rows
		return(summarize(response_mean_draws(bart_machine, processed_data), processed_data))
	}
	starts = seq(1, n, by = rows_at_once)
	do.call(combine, lapply(starts, function(s){
		rows = processed_data[s : min(s + rows_at_once - 1, n), , drop = FALSE]
		summarize(response_mean_draws(bart_machine, rows), rows)
	}))
}

##private: k_fold_cv for a model of log(y). The engine's cross-validation returns means of f(x) only, and E(y | x) also needs the
##sigma^2 of every draw, so each fold's model is built here. The errors are on the scale of y, comparable with those of a model of y.
k_fold_cv_transformed = function(X, y, folds_vec, args, verbose){
	args$run_in_sample = NULL
	args$verbose = NULL
	transform_response(y, args$response_transform, args$censored, args$y_upper)
	y_hat = rep(NA_real_, length(y))
	for (fold in sort(unique(folds_vec))){
		held_out = folds_vec == fold
		model = do.call(build_bart_machine, c(list(X = X[!held_out, , drop = FALSE], y = y[!held_out], run_in_sample = FALSE, verbose = FALSE), args))
		y_hat[held_out] = predict(model, X[held_out, , drop = FALSE], verbose = FALSE)
		if (verbose){
			cat(".")
		}
	}
	if (verbose){
		cat("\n")
	}
	c(list(y_hat = y_hat), bart_errors_cpp(as.numeric(y), y_hat, FALSE, 0.5), list(folds = folds_vec))
}
