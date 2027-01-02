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
	bart_log_response_cpp(as.numeric(y)) #the engine's log, which gives the same bits on every platform and in every language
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
	if (models_log_response(bart_machine)) bart_exp_cpp(bart_machine$y) else bart_machine$y
}

##private: the AugmentedFit of a model of log(y) without additions to the sampler, as the files store it (bart_augment.h)
augmented_of_plain = function(bart_machine){
	list(num_samples = forest_num_samples(bart_machine$fit$forest), num_linear = 0L, linear_center = double(0), linear_scale = double(0), num_groups = 0L,
		num_levels = 0L, heteroskedastic = FALSE, variance_base = NaN, has_effect_forest = FALSE, draws = double(0),
		kept_sigsqs = as.double(bart_machine$fit$kept_sigsqs))
}

##private: a model of log(y) as the files store it: one with additions, possibly none of them
with_additions = function(bart_machine){
	if (is.null(bart_machine$additions)){
		bart_machine$additions = list(ordinal = FALSE, heteroskedastic = FALSE, num_variance_trees = 50L)
		bart_machine$fit$augmented = augmented_of_plain(bart_machine)
	}
	bart_machine
}

##private: draws of E(y | x) = exp(f(x) + sigma^2 / 2) at prepared rows of a model of log(y), a row per record and a column per kept
##sample. The variance is that of the draw, and of the row for a heteroskedastic model.
response_mean_draws = function(bart_machine, processed_data){
	if (is.null(bart_machine$additions)){
		return(bart_response_means_cpp(posterior_draws(bart_machine, processed_data), bart_machine$fit$kept_sigsqs))
	}
	post = additions_posterior(bart_machine, processed_data)
	bart_response_means_cpp(post$draws, post$noise_variance)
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
##sigma^2 of every draw, so each fold's model is built here. The errors are on the scale of y, comparable with those of a model of y, and so
##are the log densities (density).
k_fold_cv_transformed = function(X, y, folds_vec, args, verbose, density = FALSE, summarize_posterior_via = "mean"){
	args$run_in_sample = NULL
	args$verbose = NULL
	if (is.null(args$num_chains)){ #one chain, as in every cross-validation of a regression: the result does not depend on the cores
		args$num_chains = 1L
	}
	modelled = transform_response(y, args$response_transform, args$censored, args$y_upper)
	y_hat = rep(NA_real_, length(y))
	ln_density = if (density) y_hat
	num_unreliable = 0L
	for (fold in sort(unique(folds_vec))){
		held_out = folds_vec == fold
		model = do.call(build_bart_machine, c(list(X = X[!held_out, , drop = FALSE], y = y[!held_out], run_in_sample = FALSE, verbose = FALSE), args))
		predicted = summarize_posterior(model, prepare_prediction_data(model, X[held_out, , drop = FALSE]), summarize_posterior_via)
		y_hat[held_out] = predicted$y_hat
		num_unreliable = num_unreliable + predicted$num_unreliable
		if (density){
			ln_density[held_out] = regression_scores(model, prepare_prediction_data(model, X[held_out, , drop = FALSE]), modelled[held_out])$ln_density
		}
		if (verbose){
			cat(".")
		}
	}
	if (verbose){
		cat("\n")
	}
	warn_of_unreliable_means(num_unreliable, length(y)) #once, not for every fold
	c(list(y_hat = y_hat), bart_errors_cpp(as.numeric(y), y_hat, FALSE, 0.5), density_results(ln_density), list(folds = folds_vec))
}
