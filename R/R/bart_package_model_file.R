##the model file of the engine (src/bart_model_file.h, inst/model_file_format.md): the same bytes in R and in every language bound to the engine

##the kind codes of the file
MODEL_KINDS = c(regression = 1L, classification = 2L, causal = 10L, survival = 11L, competing_risks = 12L, recurrent = 13L, hurdle = 14L, count = 15L,
	multiclass_sequential = 20L, multiclass_probit_independent = 21L, multiclass_probit = 22L, multiclass_logit = 23L,
	linear_part = 30L, random_intercepts = 31L, ordinal = 32L, heteroskedastic = 33L, bcf = 34L, censored = 35L, log_response = 36L,
	quantile = 37L, nonparametric_errors = 38L)

#' Save a Model in the File Every Language Reads
#'
#' @description
#' Writes a model to the file of bartMachine's engine, the one that \code{bart_save()} writes in Python, Julia, Go, Rust and the
#' other languages of bartMachine: a model built in R can be used there and the other way round (\code{\link{bart_machine_load}}).
#' For the same data, settings and seed every language writes the same bytes. It takes the models of \code{\link{bartMachine}}
#' (regression, classification, ordinal and multiclass, also with additions to the sampler such as a linear part or heteroskedastic
#' noise), of \code{\link{bart_machine_bcf}} and of the models built on the fits: \code{\link{bart_machine_causal}},
#' \code{\link{bart_machine_survival}}, \code{\link{bart_machine_competing_risks}}, \code{\link{bart_machine_recurrent}},
#' \code{\link{bart_machine_hurdle}} and \code{\link{bart_machine_count}}.
#'
#' @details
#' The file holds what prediction needs: the trees of the kept samples, the \eqn{\sigma^2} draws (regression), the columns of the
#' training data and the settings that define the model, and for the models built on the fits what their \code{predict} methods need
#' (the grid of times, whether the positive part of a hurdle model is on the log scale, ...). A tree that has the splits of the same
#' tree in the sample before, as most do, is written as its leaf values only, so the file is about half the size of the arrays of the
#' trees. Every number is kept exactly, so a loaded model predicts bit for bit as the saved one did. The layout is in
#' \code{system.file("model_file_format.md", package = "bartMachine")}.
#'
#' The file holds no leaves' average responses (models built with \code{keep_leaf_y_avg = TRUE} lose them; \code{\link{bart_machine_export}}
#' keeps them), so that every language writes the same bytes.
#'
#' The file holds no training data and no record of the burn-in, so what needs them needs the model itself (see
#' \code{\link{bart_machine_import}} for the list). A causal model keeps the draws of its ATE, ATT and ATC, but not the individual
#' effects of the training units, which \code{predict} gives at any covariates; survival, competing-risks, recurrent-events and hurdle
#' models predict for the rows given to \code{predict} (recurrent events: with their histories). The file of a
#' classification model of any kind (since 2.3.0) holds the labels of its classes, as text, the one whose probability is predicted
#' first, so that a model loaded in any language predicts the same classes.
#'
#' Models built with \code{factor_orders}, and models of bartMachine 1.x that replaced missing values with column means, cannot be
#' written, as the other languages could not use them. A causal model of \code{method = "bcf"} is saved as its Bayesian causal forest,
#' \code{bart_machine_save(object$bcf, file)}. \code{\link{bart_machine_export}} and
#' \code{\link{bart_machine_import}} keep writing and reading the \code{.rds} export of regression and classification models, for R alone.
#'
#' @param object	A model: of class ``bartMachine'' (multiclass models included), ``bartMachineBCF'', ``bartMachineCausal'',
#'   ``bartMachineSurvival'' (also competing risks and recurrent events), ``bartMachineHurdle'' or ``bartMachineCount''.
#' @param file		The file to write.
#'
#' @return
#' The model, invisibly.
#'
#' @seealso
#' \code{\link{bart_machine_load}}, \code{\link{bart_machine_export}}, \code{\link{saveRDS}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' X = data.frame(x1 = runif(100), x2 = runif(100))
#' y = 3 * X$x1 + rnorm(100)
#' bart_machine = bartMachine(X, y, num_trees = 10, verbose = FALSE)
#' file = tempfile(fileext = ".bart")
#' bart_machine_save(bart_machine, file)
#' loaded = bart_machine_load(file)
#' identical(predict(loaded, X), predict(bart_machine, X))
#' @export
bart_machine_save = function(object, file){
	assert_string(file)
	writeBin(bart_model_save_cpp(stored_model(object), 0L), file)
	invisible(object)
}

#' Load a Model from the File Every Language Reads
#'
#' @description
#' Reads a model file written by \code{\link{bart_machine_save}}, or by \code{bart_save()} in any other language of bartMachine, into a
#' model that predicts and summarises without refitting. Files of every earlier version of the engine are read.
#'
#' @details
#' The model is of the class it was saved from. A regression or classification model is an imported one: what needs the training data
#' or the burn-in is not available (see \code{\link{bart_machine_import}}).
#'
#' The file of a classification model holds the labels of its two classes, and the loaded model has them: \code{y_levels[1]} is the
#' class whose probability is predicted, in every language. The labels are text, whatever the response was (\code{"1"} for the number
#' 1, \code{"TRUE"} for \code{TRUE} in R). Two kinds of files have none: those of versions 1 and 2 of the format, written by
#' bartMachine 2.2 or by \code{bart_save_version()} of another language, and those of models fitted to 0/1 codes through the C or C++
#' interface. For these give \code{y_levels}, the label of the class coded 1 first; without it the classes are \code{"1"} and
#' \code{"0"}.
#'
#' Labels given for a file that has its own must be the same in the same order. Any others, also the same two in the other order,
#' are an error.
#'
#' @param file			The file to read.
#' @param y_levels		For a classification model whose file has no labels: the two class labels, the one whose probability the model
#'   predicts (coded 1) first. \code{NULL} (the default) takes the labels of the file, or \code{"1"} and \code{"0"} if it has none.
#'   Not used for regressions.
#' @param prob_rule_class	For classification: the probability above which a prediction is the first label.
#'
#' @return
#' The model: an object of class ``bartMachine'' (also for multiclass models), ``bartMachineBCF'', ``bartMachineCausal'',
#' ``bartMachineSurvival'' (and ``bartMachineRecurrent''), ``bartMachineHurdle'' or ``bartMachineCount''.
#'
#' @seealso
#' \code{\link{bart_machine_save}}, \code{\link{bart_machine_import}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' X = data.frame(x1 = runif(100), x2 = runif(100))
#' y = factor(ifelse(X$x1 > 0.5, "high", "low"), levels = c("high", "low"))
#' bart_machine = bartMachine(X, y, num_trees = 10, verbose = FALSE)
#' file = tempfile(fileext = ".bart")
#' bart_machine_save(bart_machine, file)
#' loaded = bart_machine_load(file)
#' identical(predict(loaded, X, type = "class"), predict(bart_machine, X, type = "class"))
#' @export
bart_machine_load = function(file, y_levels = NULL, prob_rule_class = 0.5){
	assert_string(file)
	assert_character(y_levels, min.len = 2, any.missing = FALSE, unique = TRUE, null.ok = TRUE)
	assert_number(prob_rule_class, lower = 0, upper = 1)
	size = file.size(file)
	if (is.na(size)){
		stop("Cannot read the file ", file, ".", call. = FALSE)
	}
	model = bart_model_load_cpp(readBin(file, "raw", size))
	kind = names(MODEL_KINDS)[match(model$kind, MODEL_KINDS)]
	in_file = if (kind == "multiclass_sequential" || kind == "multiclass_probit_independent" || kind == "multiclass_probit") model$texts$class_labels else model$texts$y_levels
	if (!is.null(y_levels) && length(in_file)){
		check_labels_of_file(y_levels, in_file)
	}
	switch(kind,
		regression = loaded_bart_machine(model, NULL, prob_rule_class),
		classification = loaded_classification(model, y_levels, prob_rule_class),
		causal = loaded_causal(model),
		survival = , competing_risks = , recurrent = loaded_events(model, kind),
		hurdle = loaded_hurdle(model),
		count = loaded_count(model),
		multiclass_sequential = , multiclass_probit_independent = , multiclass_probit = , multiclass_logit = loaded_multiclass(model),
		linear_part = , random_intercepts = , ordinal = , heteroskedastic = , censored = , log_response = , quantile = , nonparametric_errors = loaded_additions(model, prob_rule_class),
		bcf = loaded_bcf(model))
}

##private: labels given for a file that has its own must be these, in the same order: others would rename or swap the classes unnoticed
check_labels_of_file = function(y_levels, in_file){
	if (identical(enc2utf8(y_levels), in_file)){
		return(invisible(NULL))
	}
	quoted = function(labels) paste0("\"", labels, "\"", collapse = ", ")
	stop("The classes of the model in the file are ", quoted(in_file), ", and the labels given are ", quoted(y_levels),
		if (setequal(enc2utf8(y_levels), in_file)) ", in another order",
		if (length(in_file) == 2) paste0(". The model predicts the probability of ", quoted(in_file[1])), ". Leave out y_levels to use the labels of the file.", call. = FALSE)
}

##private: a classification of two classes from the file, with its labels, or those given for a file without them (versions 1 and 2), or "1" and "0"
loaded_classification = function(model, y_levels, prob_rule_class){
	in_file = model$texts$y_levels
	labels = if (!is.null(in_file)) in_file else if (!is.null(y_levels)) y_levels else c("1", "0")
	if (length(labels) != 2){
		stop("A model of two classes has two labels: give y_levels, the class whose probability is predicted first.", call. = FALSE)
	}
	bart_machine = loaded_bart_machine(model, labels, prob_rule_class)
	#names that nobody gave are not written into a file
	bart_machine$y_levels_unknown = if (is.null(in_file) && is.null(y_levels)) TRUE
	bart_machine
}

##private: the columns of training data as the file stores them, the levels of factors sorted by their bytes as every language lists them
stored_columns = function(X){
	X = without_matrix_columns(X)
	lapply(seq_along(X), function(j){
		column = X[[j]]
		categorical = is.factor(column) || is.character(column)
		list(name = names(X)[j], is_factor = categorical, levels = if (categorical) sort(levels(as.factor(column)), method = "radix") else NULL)
	})
}

##private: a data frame without rows with the columns of the file, which stands in for the training data
stored_X = function(columns){
	X = lapply(columns, function(c) if (c$is_factor) factor(character(0), levels = c$levels) else numeric(0))
	names(X) = vapply(columns, `[[`, "", "name")
	as.data.frame(X, stringsAsFactors = FALSE, optional = TRUE)
}

stored_forest = function(fit, features){
	list(fit = fit, features = as.character(features), num_chains = as.integer(fit$num_chains), seed = fit$seed)
}

##private: what bart_model_save_cpp takes
stored_model = function(object){
	if (inherits(object, "bartMachine") && identical(object$pred_type, "multiclass")){
		return(stored_multiclass(object))
	}
	if (inherits(object, "bartMachine")){
		check_model(object)
		if (!is.null(object$x_j_bar)){
			stop("This model, built by bartMachine 1.x, replaces missing values with column means, which the model file cannot hold.", call. = FALSE)
		}
		if (isTRUE(object$factor_orders > 0)){
			stop("This model was built with factor_orders, which the model file cannot hold: save it with saveRDS().", call. = FALSE)
		}
		if (models_log_response(object)){
			return(stored_additions(with_additions(object)))
		}
		if (!is.null(object$additions)){
			return(stored_additions(object))
		}
		regression = object$pred_type == "regression"
		fit = list(forest = object$fit$forest, kept_sigsqs = if (regression) as.double(object$fit$kept_sigsqs) else double(0),
			num_chains = bart_machine_get_num_chains(object), seed = object$engine_settings$seed)
		return(list(kind = MODEL_KINDS[[object$pred_type]], use_missing_data = isTRUE(object$use_missing_data),
			missing_indicators = isTRUE(object$use_missing_data) && isTRUE(object$use_missing_data_dummies_as_covars), columns = stored_columns(object$X),
			forests = list(model = stored_forest(fit, object$training_data_features_with_missing_features)),
			texts = if (!regression && !isTRUE(object$y_levels_unknown)) list(y_levels = as.character(object$y_levels))))
	}
	if (inherits(object, "bartMachineBCF")){
		return(stored_bcf(object))
	}
	if (!inherits(object, c("bartMachineCausal", "bartMachineSurvival", "bartMachineHurdle", "bartMachineCount"))){
		stop("bart_machine_save() takes models of bartMachine() and of the models built on the fits (bart_machine_causal(), ...).", call. = FALSE)
	}
	common = list(use_missing_data = isTRUE(object$settings$use_missing_data), missing_indicators = isTRUE(object$settings$use_missing_data) && isTRUE(object$settings$missing_indicators), #as every language writes them: as they take effect
		columns = stored_columns(object$X))
	if (inherits(object, "bartMachineCausal")){
		if (identical(object$method, "bcf")){
			stop("A causal model of method \"bcf\" is saved as its Bayesian causal forest: bart_machine_save(object$bcf, file).", call. = FALSE)
		}
		mode = if (!is.null(object$propensity_model)) 1 else if (!is.null(object$propensity)) 2 else 0
		forests = list(outcome = stored_forest(object$outcome_model, c(object$features, "treatment", if (mode > 0) "propensity_score")))
		if (mode == 1){
			forests$propensity = stored_forest(object$propensity_model, object$features)
		}
		e = object$estimates
		return(c(common, list(kind = MODEL_KINDS[["causal"]], forests = forests,
			numbers = list(binary = as.numeric(object$outcome == "binary"), propensity_mode = mode,
				overlap_rule = as.numeric(object$overlap_rule == "chisq"), overlap_cut = object$overlap_cut,
				exclude_flagged = as.numeric(object$exclude_flagged), conf_level = object$conf_level, ate_draws = object$ate_draws,
				att_draws = object$att_draws, atc_draws = object$atc_draws, estimates = c(e$estimate, e$sd, e$lower, e$upper),
				num_averaged = e$n, num_flagged = object$num_flagged, num_units = object$num_units, num_treated = object$num_treated),
			texts = list(features = object$features, event_level = if (is.null(object$event_level)) character(0) else object$event_level))))
	}
	if (inherits(object, "bartMachineSurvival")){
		kind = object$type
		extra = if (kind == "recurrent") c("time", "num_previous", "time_since") else "time"
		forests = lapply(object$models, stored_forest, features = c(object$features, extra))
		names(forests) = if (kind == "recurrent") "intensity" else paste0("event_", seq_along(forests))
		counts = object$counts
		return(c(common, list(kind = MODEL_KINDS[[kind]], forests = forests,
			numbers = c(list(times = object$times, conf_level = object$conf_level, num_subjects = counts$subjects, num_records = counts$records),
				if (kind == "recurrent") list(num_events = counts$events) else list(num_censored = counts$censored, event_counts = counts$events)),
			texts = list(features = object$features))))
	}
	if (inherits(object, "bartMachineCount")){
		return(c(common, list(kind = MODEL_KINDS[["count"]], forests = list(intensity = stored_forest(object$model, object$features)),
			numbers = list(ln_base_rate = object$ln_base_rate, dispersion = as.numeric(object$dispersion), prior_sd = object$prior_sd,
				conf_level = object$conf_level, num_rows = object$num_rows, dispersion_prior = as.numeric(object$dispersion_prior)),
			texts = list(features = object$features))))
	}
	c(common, list(kind = MODEL_KINDS[["hurdle"]],
		forests = list(zero = stored_forest(object$zero_model, object$features), positive = stored_forest(object$positive_model, object$features)),
		numbers = c(list(log_transform = as.numeric(object$log_transform), conf_level = object$conf_level, num_rows = object$num_rows,
			num_zeros = object$num_zeros), if (!is.null(object$seed)) list(seed = object$seed)),
		texts = list(features = object$features)))
}

##private: a regression or classification model from the file, made as bart_machine_import() makes one from an export
loaded_bart_machine = function(model, y_levels, prob_rule_class){
	bart_machine_import(exported_of_file(model, model$forests$model, y_levels, prob_rule_class))
}

##private: the export (bart_machine_export's list) of a forest of the file and the file's columns, which bart_machine_import reads
exported_of_file = function(model, f, y_levels, prob_rule_class, pred_type = NULL){
	forest = f$fit$forest
	arrays = bart_forest_arrays_cpp(forest)
	regression = !forest$classification
	columns = model$columns
	features = f$features
	is_factor = vapply(columns, `[[`, NA, "is_factor")
	names_of_columns = vapply(columns, `[[`, "", "name")
	factor_levels = stats::setNames(lapply(columns[is_factor], `[[`, "levels"), names_of_columns[is_factor])
	#how each feature is made from the columns: as bart_machine_export describes it, which bart_machine_import reads
	map = data.frame(name = features, kind = NA_character_, source = NA_character_, level = NA_character_, stringsAsFactors = FALSE)
	for (j in seq_along(features)){
		feature = features[j]
		if (sum(features[seq_len(j)] == feature) <= sum(names_of_columns[!is_factor] == feature)){ #same bits: counts (the columns of numbers come first)
			map[j, c("kind", "source")] = c("numeric", feature)
		} else if (startsWith(feature, "M_") && substring(feature, 3) %in% features[seq_len(j - 1)]){
			map[j, c("kind", "source")] = c("missing_dummy", substring(feature, 3))
		} else {
			for (column in names(factor_levels)){
				level = substring(feature, nchar(column) + 2)
				if (startsWith(feature, paste0(column, "_")) && level %in% factor_levels[[column]]){
					map[j, ] = list(feature, "dummy", column, level)
					break
				}
			}
			if (is.na(map$kind[j])){
				stop("The file is damaged: its feature \"", feature, "\" is not made from its columns.", call. = FALSE)
			}
		}
	}
	is_leaf = arrays$split_attribute < 0L
	num_samples = f$num_samples
	samples_per_chain = ceiling(num_samples / f$num_chains)
	exported = list(
		format = "bartMachine_export",
		format_version = BART_EXPORT_FORMAT_VERSION,
		written_by = list(package = "bartMachine engine model file", model_file_version = model$version),
		model = list(pred_type = if (!is.null(pred_type)) pred_type else if (regression) "regression" else "classification", n = NA_integer_, p = length(features),
			num_trees = forest$num_trees, num_samples = num_samples, num_chains = f$num_chains, chains_follow_cores = FALSE,
			num_burn_in = NA_integer_, num_iterations_after_burn_in = num_samples),
		response = list(y_min = if (regression) forest$y_min else NA_real_, y_max = if (regression) forest$y_max else NA_real_,
			y_levels = if (regression) NULL else y_levels, prob_rule_class = prob_rule_class),
		features = list(model_matrix = map,
			training_columns = data.frame(name = names_of_columns, class = ifelse(is_factor, "factor", "numeric"), is_factor = is_factor,
				is_character = rep(FALSE, length(columns)), stringsAsFactors = FALSE),
			factor_levels = factor_levels),
		missing_data = list(use_missing_data = model$use_missing_data, use_missing_data_dummies_as_covars = model$missing_indicators,
			replace_missing_data_with_x_j_bar = FALSE, impute_missingness_with_rf_impute = FALSE, impute_missingness_with_x_j_bar_for_lm = FALSE),
		trees = list(tree_start = arrays$tree_start, nodes = data.frame(split_attribute = arrays$split_attribute,
			split_value = ifelse(is_leaf, NA_real_, arrays$value), missing_right = ifelse(is_leaf, NA, arrays$missing_right == 1),
			left_child = arrays$left_child, right_child = ifelse(is_leaf, -1L, arrays$left_child + 1L), leaf_value = ifelse(is_leaf, arrays$value, NA_real_))),
		samples = data.frame(chain = as.integer((seq_len(num_samples) - 1) %/% samples_per_chain + 1),
			sigsq = if (regression) f$fit$kept_sigsqs else rep(NA_real_, num_samples)),
		settings = list(seed = f$seed, num_chains = f$num_chains))
	exported
}

loaded_settings = function(model){
	f = model$forests[[1]]
	list(num_trees = f$fit$forest$num_trees, num_samples = f$num_samples, num_chains = f$num_chains, seed = f$seed,
		use_missing_data = model$use_missing_data, missing_indicators = model$missing_indicators)
}

loaded_causal = function(model){
	n = model$numbers
	mode = n$propensity_mode
	estimates = matrix(n$estimates, 3)
	structure(list(
		estimates = data.frame(estimand = c("ATE", "ATT", "ATC"), estimate = estimates[, 1], sd = estimates[, 2], lower = estimates[, 3],
			upper = estimates[, 4], n = as.integer(n$num_averaged)),
		ate_draws = n$ate_draws, att_draws = n$att_draws, atc_draws = n$atc_draws, num_flagged = as.integer(n$num_flagged),
		outcome_model = model$forests$outcome$fit, propensity_model = if (mode == 1) model$forests$propensity$fit else NULL,
		propensity = if (mode > 0) numeric(0) else NULL, features = model$texts$features, X = stored_X(model$columns),
		outcome = if (n$binary == 1) "binary" else "continuous", event_level = if (length(model$texts$event_level)) model$texts$event_level else NULL,
		conf_level = n$conf_level, overlap_rule = if (n$overlap_rule == 1) "chisq" else "sd", overlap_cut = n$overlap_cut,
		exclude_flagged = n$exclude_flagged == 1, num_units = as.integer(n$num_units), num_treated = as.integer(n$num_treated),
		settings = loaded_settings(model), loaded = TRUE), class = "bartMachineCausal")
}

loaded_events = function(model, kind){
	n = model$numbers
	counts = if (kind == "recurrent") list(subjects = n$num_subjects, records = n$num_records, events = n$num_events) else
		list(subjects = n$num_subjects, records = n$num_records, censored = n$num_censored, events = n$event_counts)
	structure(list(models = unname(lapply(model$forests, `[[`, "fit")), features = model$texts$features, times = n$times,
		num_events = if (kind == "recurrent") 1L else length(model$forests), type = kind, X = stored_X(model$columns), conf_level = n$conf_level,
		settings = loaded_settings(model), counts = counts, loaded = TRUE),
		class = if (kind == "recurrent") c("bartMachineRecurrent", "bartMachineSurvival") else "bartMachineSurvival")
}

loaded_hurdle = function(model){
	n = model$numbers
	structure(list(zero_model = model$forests$zero$fit, positive_model = model$forests$positive$fit, features = model$texts$features,
		log_transform = n$log_transform == 1, X = stored_X(model$columns), conf_level = n$conf_level,
		seed = if (is.null(n$seed)) NULL else as.integer(n$seed), settings = loaded_settings(model),
		num_rows = as.integer(n$num_rows), num_zeros = as.integer(n$num_zeros), loaded = TRUE), class = "bartMachineHurdle")
}

loaded_count = function(model){
	n = model$numbers
	poisson = length(n$dispersion) == 0
	structure(list(model = model$forests$intensity$fit, features = model$texts$features, family = if (poisson) "poisson" else "negative_binomial",
		base_rate = bart_exp_cpp(n$ln_base_rate), ln_base_rate = n$ln_base_rate, prior_sd = n$prior_sd, dispersion = if (poisson) NULL else n$dispersion,
		dispersion_prior = n$dispersion_prior, X = stored_X(model$columns), conf_level = n$conf_level, settings = loaded_settings(model),
		num_rows = as.integer(n$num_rows), loaded = TRUE), class = "bartMachineCount")
}

##private: a multiclass model as bart_model_save_cpp takes it (kinds 20-23 of model_file_format.md): a forest per binary model or
##utility (forest_1, ...), the class of each, the class left to the end or the reference class, the class labels and the covariances
stored_multiclass = function(object){
	if (isTRUE(object$factor_orders > 0)){
		stop("This model was built with factor_orders, which the model file cannot hold: save it with saveRDS().", call. = FALSE)
	}
	fit = object$fit
	features = object$training_data_features_with_missing_features
	num_chains = bart_machine_get_num_chains(object)
	#the file holds a variance per kept sample of every forest that is not on the probit scale: the utilities' have none, 1 stands for it
	forests = lapply(fit$forests, function(f) stored_forest(list(forest = f, kept_sigsqs = if (isTRUE(f$classification)) double(0) else rep(1, forest_num_samples(f)), num_chains = num_chains,
		seed = object$engine_settings$seed), features))
	names(forests) = paste0("forest_", seq_along(forests))
	list(kind = MODEL_KINDS[[paste0("multiclass_", object$multiclass_method)]], use_missing_data = isTRUE(object$use_missing_data),
		missing_indicators = isTRUE(object$use_missing_data) && isTRUE(object$use_missing_data_dummies_as_covars), columns = stored_columns(object$X), forests = forests,
		numbers = c(list(forest_class = as.numeric(fit$forest_class), last_class = as.numeric(fit$last_class),
				num_mc = as.numeric(if (is.null(object$probit_num_mc)) PROBIT_NUM_MC_DEFAULT else object$probit_num_mc)),
			if (!is.null(fit$covariances)) list(covariances = as.numeric(fit$covariances))),
		texts = list(class_labels = object$y_levels))
}

##private: a multiclass model from the file, made as bart_machine_import() makes one from an export: the model matrix of the first
##forest's shell, and the forests of all classes
loaded_multiclass = function(model){
	labels = model$texts$class_labels
	method = sub("^multiclass_", "", names(MODEL_KINDS)[match(model$kind, MODEL_KINDS)])
	first = model
	first$forests = list(model = model$forests[[1]])
	bart_machine = loaded_bart_machine(first, labels[1 : 2], 0.5)
	n = model$numbers
	forests = unname(lapply(model$forests, function(f) f$fit$forest))
	d = length(forests)
	covariances = NULL
	if (!is.null(n$covariances)){
		covariances = array(n$covariances, c(d, d, length(n$covariances) / (d * d)))
		utility_classes = labels[n$forest_class + 1L]
		dimnames(covariances) = list(utility_classes, utility_classes, NULL)
	}
	last = as.integer(n$last_class)
	bart_machine$fit = list(method = method, num_classes = length(labels), forests = forests, forest_class = as.integer(n$forest_class),
		last_class = last, covariances = covariances, id = bart_fresh_id_cpp())
	bart_machine$pred_type = "multiclass"
	bart_machine$multiclass_method = method
	bart_machine$y_levels = labels
	bart_machine$class_order = if (method == "sequential") labels[c(n$forest_class, last) + 1L] else NULL
	bart_machine$reference_class = if (method == "probit") labels[last + 1L] else NULL
	bart_machine$probit_num_mc = if (is.null(n$num_mc)) PROBIT_NUM_MC_DEFAULT else as.integer(n$num_mc)
	bart_machine$run_in_sample = FALSE
	bart_machine
}
