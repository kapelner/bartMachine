##what the models built on the existing fits share (causal effects, survival, competing risks, recurrent events, hurdle): they are fitted
##and summarized in the engine (src/bart_wrappers.h); R converts the data and the options and shapes the results

##the arguments of bartMachine() that the models of the wrappers take in ...
WRAPPER_FIT_ARGUMENTS = c("num_trees", "num_burn_in", "num_samples", "alpha", "beta", "k", "q", "nu", "mh_prob_steps", "num_chains", "thin",
	"num_cuts", "dispersed_starts", "change_any_node", "sample_k", "num_warm_start", "sparse", "mem_cache_for_speed", "seed", "s_sq_y",
	"sig_sq_est", "impute_for_lm", "cov_prior_vec", "interaction_constraints", "use_missing_data", "missing_indicators", "keep_leaf_y_avg")

##private: the options and the prior of the engine from the arguments in ..., with the defaults of bartMachine(). X: the covariates;
##added: the names of the columns the wrapper adds after them, which interaction_constraints may name too (see bart_wrappers.h)
wrapper_settings = function(dots, X, added = character(), own_defaults = list()){
	assert_data_frame(X, min.rows = 1, min.cols = 1, .var.name = "X")
	if (length(dots) && (is.null(names(dots)) || any(names(dots) == ""))){
		stop("The arguments in ... must be named.", call. = FALSE)
	}
	unknown = setdiff(names(dots), WRAPPER_FIT_ARGUMENTS)
	if (length(unknown)){
		stop("Unknown argument", if (length(unknown) > 1) "s", ": ", paste(unknown, collapse = ", "), ". The models take these arguments of bartMachine(): ",
			paste(WRAPPER_FIT_ARGUMENTS, collapse = ", "), ".", call. = FALSE)
	}
	defaults = lapply(as.list(formals(build_bart_machine))[WRAPPER_FIT_ARGUMENTS], eval, envir = list(quantile = NULL)) #the default of k depends on quantile, which these models do not take
	defaults[names(own_defaults)] = own_defaults #where a model's differ from those of bartMachine()
	a = defaults
	for (name in names(dots)){
		a[name] = list(dots[[name]])
	}
	if (is.null(a$num_samples)) a$num_samples = 1000 #the same for all models of a wrapper, as their draws are combined
	assert_int(a$num_trees, lower = 1)
	assert_int(a$num_burn_in, lower = 0)
	assert_int(a$num_samples, lower = 1)
	assert_number(a$alpha, lower = 0, upper = 1)
	assert_number(a$beta, lower = 0)
	assert_number(a$k, lower = .Machine$double.eps)
	assert_number(a$q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
	assert_number(a$nu, lower = .Machine$double.eps)
	assert_numeric(a$mh_prob_steps, len = 3, lower = .Machine$double.eps)
	assert_int(a$num_chains, lower = 1, null.ok = TRUE)
	assert_count(a$thin, positive = TRUE)
	assert_int(a$num_cuts, lower = 1, upper = 1e6, null.ok = TRUE)
	assert_flag(a$dispersed_starts)
	assert_flag(a$change_any_node)
	assert_flag(a$sample_k, null.ok = TRUE) #NULL: the engine draws k for the binary classification models only
	assert_int(a$num_warm_start, lower = 0, upper = a$num_burn_in)
	assert_flag(a$sparse)
	assert_flag(a$keep_leaf_y_avg)
	assert_flag(a$mem_cache_for_speed)
	assert_int(a$seed, null.ok = TRUE)
	assert_choice(a$s_sq_y, c("mse", "mse_df", "var"))
	assert_number(a$sig_sq_est, lower = .Machine$double.eps, finite = TRUE, null.ok = TRUE)
	assert_flag(a$impute_for_lm)
	assert_numeric(a$cov_prior_vec, lower = .Machine$double.eps, finite = TRUE, any.missing = FALSE, min.len = 1, null.ok = TRUE, .var.name = "cov_prior_vec")
	assert_flag(a$use_missing_data)
	assert_flag(a$missing_indicators)
	options = list(num_trees = as.integer(a$num_trees), num_burn_in = as.integer(a$num_burn_in), num_iterations_after_burn_in = as.integer(a$num_samples),
		alpha = a$alpha, beta = a$beta, k = a$k, q = a$q, nu = a$nu, mh_prob_steps = as.numeric(a$mh_prob_steps), thin = as.integer(a$thin),
		dispersed_starts = a$dispersed_starts, change_any_node = a$change_any_node, mem_cache_for_speed = a$mem_cache_for_speed,
		num_warm_start = as.integer(a$num_warm_start), sparse = a$sparse, sample_k = a$sample_k, keep_leaf_y_avg = a$keep_leaf_y_avg)
	if (!is.null(a$num_chains)) options$num_chains = as.integer(a$num_chains)
	if (!is.null(a$num_cuts)) options$num_cuts = as.integer(a$num_cuts)
	if (!is.null(a$seed)) options$seed = as.integer(a$seed)
	if (!is.null(a$cov_prior_vec)) options$cov_prior_vec = as.numeric(a$cov_prior_vec)
	if (!is.null(a$interaction_constraints)) options$interaction_constraints = constraint_columns(a$interaction_constraints, c(colnames(X), added), ncol(X))
	options$use_missing_data = a$use_missing_data
	options$missing_indicators = a$missing_indicators
	list(options = options, prior = list(s_sq_y = a$s_sq_y, impute = a$impute_for_lm, sig_sq_est = a$sig_sq_est), arguments = a)
}

##private: the arguments of a wrapper's models as the fit has them: built is NULL, or the chains and draws of one that was stopped early
settings_as_built = function(arguments, built){
	if (!is.null(built)){
		arguments[c("num_chains", "num_samples")] = built[c("num_chains", "num_samples")]
	}
	arguments
}

##private: the model of a wrapper, or its handle. complete(fit, built) makes it from what the engine returned; more: arguments of new_background_build
complete_or_background = function(wait, fit, complete, ...){
	if (wait) complete(fit, NULL) else new_background_fit(fit, function(fit, built, seconds) complete(fit, built), ...)
}

##private: the names that covariates have in the trees beside the columns that a model adds: a covariate of numbers with the name of one is "x_<name>", with more "x_" if that
##name is taken (the engine's beside_added_columns()). With features, those of a fit: renamed if the features have the new name and not the old one
names_beside_added = function(names, is_number, added, features = NULL){
	for (j in which(is_number & if (is.null(features)) names %in% added else !(names %in% features))){
		new = paste0("x_", names[j])
		while (new %in% names){
			new = paste0("x_", new)
		}
		if (is.null(features) || new %in% features){
			names[j] = new
		}
	}
	names
}

##private: says which covariates have another name in the trees
warn_of_added_columns = function(X, added){
	is_number = !vapply(X, function(column) is.factor(column) || is.character(column), NA)
	new = names_beside_added(names(X), is_number, added)
	for (j in which(new != names(X))){
		warning("The model adds a column \"", names(X)[j], "\" of its own, so the covariate \"", names(X)[j], "\" is called \"", new[j],
			"\" in the model (its trees and variable importances). New data keep the name \"", names(X)[j], "\".", call. = FALSE)
	}
	new
}

##private: interaction_constraints, a list of groups of names or numbers (from 1) of the covariates or of the columns the wrapper adds
##(names, in this order, after the num_covariates of X), as the engine's 0-based numbers
constraint_columns = function(interaction_constraints, names, num_covariates){
	if (!is.list(interaction_constraints) || length(interaction_constraints) == 0){
		stop("interaction_constraints must be a non-empty list of groups of columns.", call. = FALSE)
	}
	added = names[-seq_len(num_covariates)]
	lapply(seq_along(interaction_constraints), function(a){
		group = interaction_constraints[[a]]
		if (is.factor(group)){
			group = as.character(group)
		}
		if (length(group) == 0){
			stop("Group ", a, " of interaction_constraints is empty.", call. = FALSE)
		}
		if (is.character(group)){
			idx = match(group, names)
			if (anyNA(idx)){
				stop("Group ", a, " of interaction_constraints names ", paste(group[is.na(idx)], collapse = ", "), ", which ", if (sum(is.na(idx)) > 1) "are" else "is", #same bits: a count in an error message
					" neither a column of X", if (length(added)) paste0(" nor a column the model adds (", paste(added, collapse = ", "), ")"), ".", call. = FALSE)
			}
		} else if (is.numeric(group)){
			if (anyNA(group) || any(group %% 1 != 0 | group < 1 | group > length(names))){
				stop("Group ", a, " of interaction_constraints must have numbers among 1, ..., ", length(names), " (the columns of X",
					if (length(added)) paste0(", then ", paste(added, collapse = ", ")), ").", call. = FALSE)
			}
			idx = group
		} else {
			stop("Group ", a, " of interaction_constraints must be names or numbers of columns.", call. = FALSE)
		}
		as.integer(idx) - 1L
	})
}

##private: a data frame of covariates as the engine's columns (factors as their codes and levels, character columns as factors). Missing
##values only if allowed (use_missing_data)
wrapper_columns = function(X, what = "X", allow_missing = FALSE){
	assert_data_frame(X, min.rows = 1, min.cols = 1, .var.name = what)
	check_names_of_columns(X, what)
	if (!allow_missing && anyNA(X)){
		stop(what, " must not have missing values (unless the model is fitted with use_missing_data = TRUE).", call. = FALSE)
	}
	lapply(seq_along(X), function(j){
		column = X[[j]]
		if (is.character(column)){
			column = as.factor(column)
		}
		if (length(dim(column)) == 2 && ncol(column) == 1){ #as scale() makes them
			column = column[, 1]
		}
		if (!(is.numeric(column) || is.logical(column) || is.factor(column)) || length(dim(column)) == 2){
			stop("The column ", names(X)[j], " of ", what, " must be numeric, logical, character or a factor.", call. = FALSE)
		}
		list(name = names(X)[j], values = if (is.factor(column)) unclass(column) else if (is.logical(column)) column else as.numeric(column),
			levels = if (is.factor(column)) levels(column) else NULL)
	})
}

##private: the columns of new data in the order of the training data's (by name)
wrapper_new_columns = function(object, new_data, what = "new_data"){
	assert_data_frame(new_data, min.rows = 1, .var.name = what)
	at = match_columns(colnames(object$X), colnames(new_data))
	missing = unique(colnames(object$X)[is.na(at)])
	if (length(missing)){
		stop(what, " must have the columns of the covariates the model was fitted to; it lacks ", paste(missing, collapse = ", "), ".", call. = FALSE)
	}
	new_data = new_data[at]
	names(new_data) = colnames(object$X)
	#the levels of the training data, so that the dummies are the same, then those not seen in training, which have no dummy: predict.bartMachine does the same
	ignored = character(0)
	for (j in seq_along(new_data)){
		if (is.factor(object$X[[j]]) || is.character(object$X[[j]])){
			training_levels = levels(as.factor(object$X[[j]]))
			values = as.character(new_data[[j]])
			not_seen = setdiff(unique(values[!is.na(values)]), training_levels)
			ignored = c(ignored, if (length(not_seen)) paste(names(new_data)[j], not_seen, sep = "_"))
			new_data[[j]] = factor(values, levels = c(training_levels, not_seen))
		}
	}
	if (length(ignored) > 0){
		warning("The following features were found in records for prediction which were not found in the original training data:\n    ", paste(ignored, collapse = ", "),
			"\n  These features will be ignored during prediction.", call. = FALSE)
	}
	wrapper_columns(new_data, what, allow_missing = isTRUE(object$settings$use_missing_data))
}

##private: the posterior summary the engine returns as a data frame
summary_frame = function(s, sd = TRUE){
	out = data.frame(estimate = s$mean, sd = s$sd, lower = s$lower, upper = s$upper)
	if (!sd) out$sd = NULL
	out
}
