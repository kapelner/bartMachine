##models with additions to the sampler (linear part, random intercepts, ordinal responses, heteroskedastic BART) and Bayesian causal forests
##in the engine's model file (kinds 30-34 of inst/model_file_format.md; the engine's store_augmented_fit / augmented_fit_of in bart_augment.h)
##and in the .rds export (version 2 with "additions"). A censored fit (kind 35) predicts as a regression; it is a kind of its own so that it
##keeps its predictions bit for bit (they come from the engine's augmented_posterior) and its survival curves (bart_machine_aft_survival).

##the numbers of an AugmentedFit (bart_augment.h) in the file, in the R list of the fit's "augmented"
AUGMENTED_FIT_NAMES = c("num_samples", "num_linear", "linear_center", "linear_scale", "num_groups", "num_levels", "heteroskedastic",
	"variance_base", "has_effect_forest", "draws", "kept_sigsqs")

##the numbers of the error distribution of a model with nonparametric errors (bart_dpm.h), in the same list's "errors"
ERROR_NUMBERS = c("error_base", "error_concentration", "error_num_clusters", "error_clusters")

##private: whether the only addition of a model is censoring, which changes the fit and not the predictions
censoring_only = function(additions){
	is.null(additions$linear) && is.null(additions$group) && !isTRUE(additions$ordinal) && !isTRUE(additions$heteroskedastic) &&
		is.null(additions$quantile) && !isTRUE(additions$nonparametric_errors)
}

##private: the kind code of a model with additions, the most specific addition first (as bart::augmented_kind)
augmented_kind_name = function(augmented){
	if (!is.null(augmented$quantile)) "quantile" else if (isTRUE(augmented$has_effect_forest)) "bcf" else if (augmented$num_levels > 0) "ordinal" else if (!is.null(augmented$errors)) "nonparametric_errors" else if (isTRUE(augmented$heteroskedastic)) "heteroskedastic" else
		if (augmented$num_groups > 0) "random_intercepts" else if (augmented$num_linear > 0) "linear_part" else "censored"
}

augmented_numbers = function(augmented){
	stats::setNames(lapply(AUGMENTED_FIT_NAMES, function(name) as.numeric(augmented[[name]])), AUGMENTED_FIT_NAMES)
}

augmented_of_numbers = function(numbers){
	out = numbers[AUGMENTED_FIT_NAMES]
	for (name in c("num_samples", "num_linear", "num_groups", "num_levels")) out[[name]] = as.integer(out[[name]])
	for (name in c("heteroskedastic", "has_effect_forest")) out[[name]] = out[[name]] == 1
	out
}

##private: a second forest (variance or effect) as the file takes it: its arrays, no sigma^2 draws
second_forest_entry = function(second, features, num_chains, seed){
	forest = second
	forest$p = length(features)
	list(fit = list(forest = forest, kept_sigsqs = double(0), num_chains = as.integer(num_chains), seed = seed), features = as.character(features),
		num_chains = as.integer(num_chains), seed = seed)
}

##private: a model with additions as bart_model_save_cpp takes it
stored_additions = function(object){
	additions = object$additions
	augmented = object$fit$augmented
	regression = object$pred_type == "regression"
	num_chains = bart_machine_get_num_chains(object)
	seed = object$engine_settings$seed
	features = object$training_data_features_with_missing_features
	fit = list(forest = object$fit$forest, kept_sigsqs = if (regression) as.double(object$fit$kept_sigsqs) else double(0), num_chains = num_chains, seed = seed)
	forests = list(model = stored_forest(fit, features))
	if (isTRUE(additions$heteroskedastic)){
		forests$variance = second_forest_entry(object$fit$second_forest, features, num_chains, seed)
	}
	texts = list(pred_type = object$pred_type)
	if (!regression) texts$y_levels = as.character(object$y_levels)
	if (!is.null(additions$linear)) texts$linear_names = additions$linear$names
	if (!is.null(additions$group)){
		texts$group_name = additions$group$name
		texts$group_levels = additions$group$levels
	}
	list(kind = MODEL_KINDS[[if (models_log_response(object)) "log_response" else augmented_kind_name(augmented)]], use_missing_data = isTRUE(object$use_missing_data),
		missing_indicators = isTRUE(object$use_missing_data) && isTRUE(object$use_missing_data_dummies_as_covars), columns = stored_columns(object$X), forests = forests,
		numbers = c(augmented_numbers(augmented), list(num_variance_trees = as.numeric(additions$num_variance_trees),
			prob_rule_class = if (is.null(object$prob_rule_class)) 0.5 else object$prob_rule_class,
			censored = as.numeric(!is.null(additions$upper) || isTRUE(additions$censored))),
			#the prior of the variance forest if it is not the default, whose files keep their bytes
			if (isTRUE(additions$heteroskedastic) && variance_prior_sd_of(additions) != DEFAULT_VARIANCE_PRIOR_SD) list(variance_prior_sd = as.numeric(additions$variance_prior_sd)),
			#the cloglog link of an ordinal model (2.3.0d); absent for the probit link, whose files keep their bytes
			if (!is.null(augmented$ordinal_link)) list(ordinal_link = as.numeric(augmented$ordinal_link)),
			if (!is.null(augmented$quantile)) c(list(quantile = as.numeric(augmented$quantile)), if (!is.null(object$k)) list(k = as.numeric(object$k))),
			augmented$errors), #error_base, error_concentration, error_num_clusters and error_clusters
		texts = texts)
}

##private: the variance or effect trees of an export (version 2, "additions$second_trees")
second_trees_component = function(second){
	a = if (is.null(second$bytes)) second else bart_forest_arrays_cpp(second)
	leaf = a$split_attribute < 0L
	list(num_trees = as.integer(second$num_trees), tree_start = a$tree_start, nodes = data.frame(split_attribute = a$split_attribute,
		split_value = ifelse(leaf, NA_real_, a$value), missing_right = ifelse(leaf, NA, a$missing_right == as.raw(1)), left_child = a$left_child,
		right_child = ifelse(leaf, -1L, a$left_child + 1L), leaf_value = ifelse(leaf, a$value, NA_real_)))
}

##private: a model with additions from the file, made as bart_machine_import makes one from an export of version 2
loaded_additions = function(model, prob_rule_class){
	texts = model$texts
	numbers = model$numbers
	pred_type = texts$pred_type
	y_levels = if (is.null(texts$y_levels)) c("1", "0") else texts$y_levels
	exported = exported_of_file(model, model$forests$model, if (pred_type == "classification") y_levels else c("1", "0"),
		if (is.null(numbers$prob_rule_class)) prob_rule_class else numbers$prob_rule_class, pred_type)
	if (pred_type == "ordinal"){
		exported$response$y_levels = y_levels
	}
	augmented = augmented_of_numbers(numbers)
	description = list(ordinal = pred_type == "ordinal", heteroskedastic = augmented$heteroskedastic, num_variance_trees = as.integer(numbers$num_variance_trees),
		censored = isTRUE(numbers$censored == 1))
	if (model$kind == MODEL_KINDS[["log_response"]]){
		description$response_transform = "log"
	}
	if (augmented$heteroskedastic){
		description$variance_prior_sd = variance_prior_sd_of(numbers)
	}
	if (!is.null(numbers$ordinal_link)){
		augmented$ordinal_link = as.integer(numbers$ordinal_link)
		description$ordinal_link = "cloglog"
	}
	if (!is.null(numbers$quantile)){
		augmented$quantile = description$quantile = as.double(numbers$quantile)
		exported$settings$k = numbers$k #its default is not that of other models
	}
	if (model$kind == MODEL_KINDS[["nonparametric_errors"]]){
		augmented$errors = numbers[ERROR_NUMBERS]
		description$nonparametric_errors = TRUE
	}
	if (!is.null(texts$linear_names)) description$linear = list(names = texts$linear_names)
	if (!is.null(texts$group_name)) description$group = list(name = texts$group_name, levels = texts$group_levels)
	exported$format_version = 2L
	exported$additions = list(description = description, fit = augmented,
		second_trees = if (augmented$heteroskedastic) second_trees_component(model$forests$variance$fit$forest))
	bart_machine_import(exported)
}

##private: a Bayesian causal forest as bart_model_save_cpp takes it: the mu forest (its last feature the propensity), the effect forest and
##the propensity model, if the propensities were estimated
stored_bcf = function(object){
	num_chains = forest_num_chains(object)
	seed = object$engine_settings$seed
	fit = list(forest = object$fit$forest, kept_sigsqs = as.double(object$fit$kept_sigsqs), num_chains = num_chains, seed = seed)
	forests = list(mu = stored_forest(fit, object$training_data_features),
		effect = second_forest_entry(object$fit$second_forest, object$training_data_features, num_chains, seed))
	texts = list(features = object$training_data_features)
	if (!is.null(object$propensity_model)){
		pm = object$propensity_model
		forests$propensity = stored_forest(list(forest = pm$fit$forest, kept_sigsqs = double(0), num_chains = bart_machine_get_num_chains(pm),
			seed = pm$engine_settings$seed), pm$training_data_features_with_missing_features)
	}
	covariates = as_given(object$X, -ncol(object$X)) #without the propensity
	if (!is.null(object$covariate_names)){
		names(covariates) = object$covariate_names #as the user has them
	}
	list(kind = MODEL_KINDS[["bcf"]], use_missing_data = FALSE, missing_indicators = FALSE, columns = stored_columns(covariates), forests = forests,
		numbers = c(augmented_numbers(object$fit$augmented), list(num_units = bcf_count(object, "units"), num_treated = bcf_count(object, "treated"),
			ate_draws = as.numeric(object$ate_draws), num_effect_trees = as.numeric(object$num_effect_trees))),
		texts = texts)
}

forest_num_chains = function(object){
	if (!is.null(object$engine_settings$num_chains)) as.integer(object$engine_settings$num_chains) else 1L
}

##private: a Bayesian causal forest from the file
loaded_bcf = function(model){
	numbers = model$numbers
	X = stored_X(model$columns)
	covariate_names = names(X)
	names(X) = names_beside_added(names(X), !vapply(X, is.factor, NA), features = setdiff(model$texts$features, "propensity")) #which is the column that the model adds
	X$propensity = numeric(0)
	propensity_model = NULL
	if (!is.null(model$forests$propensity)){
		propensity = model
		propensity$forests = list(model = model$forests$propensity)
		propensity$columns = Map(function(column, name) replace(column, "name", name), model$columns, names(X)[seq_along(covariate_names)])
		propensity_model = loaded_bart_machine(propensity, c("1", "0"), 0.5)
	}
	mu = model$forests$mu
	effect = model$forests$effect$fit$forest
	second = c(effect[c("num_trees", "p", "classification", "y_min", "y_max")], bart_forest_arrays_cpp(effect))
	structure(list(fit = list(forest = mu$fit$forest, second_forest = second, augmented = augmented_of_numbers(numbers), kept_sigsqs = mu$fit$kept_sigsqs,
			id = bart_fresh_id_cpp()),
		engine_settings = list(num_chains = mu$num_chains, seed = mu$seed, num_trees = mu$fit$forest$num_trees), X = X,
		propensity_model = propensity_model, training_data_features = model$texts$features, use_missing_data = FALSE,
		use_missing_data_dummies_as_covars = FALSE, num_trees = mu$fit$forest$num_trees, num_effect_trees = as.integer(numbers$num_effect_trees),
		num_units = as.integer(numbers$num_units), num_treated = as.integer(numbers$num_treated), ate_draws = numbers$ate_draws, covariate_names = covariate_names, loaded = TRUE),
		class = "bartMachineBCF")
}

##private: the .rds export of a Bayesian causal forest: version 2 with "additions" (export_format.md): the mu forest as the model (its last
##feature the propensity), and in additions the description (bcf = TRUE), the AugmentedFit, the effect trees (second_trees) and the export of
##the propensity model, if the propensities were estimated. Made through the engine's model file, so that both hold the same.
export_list_bcf = function(object){
	model = bart_model_load_cpp(bart_model_save_cpp(stored_bcf(object), 2L))
	model$columns = Map(function(column, name) replace(column, "name", name), model$columns, names(object$X)[-ncol(object$X)])
	model$columns = c(unname(model$columns), list(list(name = "propensity", is_factor = FALSE, levels = NULL)))
	exported = exported_of_file(model, model$forests$mu, c("1", "0"), 0.5, "regression")
	exported$format_version = 2L
	exported$written_by = list(package = "bartMachine", version = as.character(utils::packageVersion("bartMachine")), R_version = R.version.string,
		date = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC", usetz = TRUE))
	exported$additions = list(
		description = list(bcf = TRUE, num_effect_trees = as.integer(object$num_effect_trees), num_units = bcf_count(object, "units"),
			num_treated = bcf_count(object, "treated"), covariate_names = object$covariate_names),
		fit = object$fit$augmented,
		second_trees = second_trees_component(object$fit$second_forest),
		propensity_model = if (!is.null(object$propensity_model)) export_list(object$propensity_model),
		ate_draws = as.numeric(object$ate_draws))
	exported
}

##private: a Bayesian causal forest from its export
import_bcf = function(exported){
	a = exported$additions
	if (is.null(a$fit) || is.null(a$second_trees)){
		stop("The file is incomplete: a Bayesian causal forest needs \"additions$fit\" and \"additions$second_trees\".", call. = FALSE)
	}
	shell = exported
	shell$format_version = BART_EXPORT_FORMAT_VERSION
	shell$additions = NULL
	mu = bart_machine_import(shell) #the mu forest and the columns, as a regression
	second = a$second_trees
	leaf = second$nodes$split_attribute < 0L
	effect = list(num_trees = as.integer(second$num_trees), p = as.integer(exported$model$p), classification = FALSE, y_min = -0.5, y_max = 0.5,
		tree_start = as.integer(second$tree_start), split_attribute = as.integer(second$nodes$split_attribute),
		value = ifelse(leaf, second$nodes$leaf_value, second$nodes$split_value), left_child = as.integer(second$nodes$left_child),
		missing_right = as.raw(!leaf & second$nodes$missing_right %in% TRUE))
	bart_tree_shapes_cpp(effect) #stops if the arrays are not trees
	structure(list(fit = list(forest = mu$fit$forest, second_forest = effect, augmented = a$fit, kept_sigsqs = mu$fit$kept_sigsqs, id = bart_fresh_id_cpp()),
		engine_settings = list(num_chains = exported$model$num_chains, seed = exported$settings$seed, num_trees = exported$model$num_trees),
		X = mu$X, propensity_model = if (!is.null(a$propensity_model)) bart_machine_import(a$propensity_model), training_data_features = mu$training_data_features,
		use_missing_data = FALSE, use_missing_data_dummies_as_covars = FALSE, num_trees = as.integer(exported$model$num_trees),
		num_effect_trees = as.integer(a$description$num_effect_trees), num_units = as.integer(a$description$num_units),
		num_treated = as.integer(a$description$num_treated), ate_draws = a$ate_draws, covariate_names = a$description$covariate_names, imported = TRUE), class = "bartMachineBCF")
}

##private: the number of training units or of treated ones of a Bayesian causal forest, fitted or read from a file
bcf_count = function(object, what){
	if (!is.null(object$treatment)) (if (what == "units") length(object$treatment) else sum(object$treatment)) else #same bits: a count of 0/1 values
		if (what == "units") object$num_units else object$num_treated
}
