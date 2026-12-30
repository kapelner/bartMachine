##What the functions that refit a model (cross-validation, the searches, variable importance, interactions and selection, the covariate test) and
##pd_plot() do for an ordinal model: the response an ordered factor with K > 2 levels (bart_package_sampler_additions.R), with or without linear covariates and
##random intercepts. The loops over the fits are the engine's (src/bart_ordinal.h), as for the other models; R checks the arguments and names the results.

##private: the model matrix of the training data with the linear covariates and the groups, which are not among the trees' predictors, as its attributes
##(as prepare_prediction_data() gives it)
training_design = function(bart_machine){
	x = training_predictors(bart_machine)
	attr(x, "linear") = bart_machine$training_linear
	attr(x, "groups") = bart_machine$training_groups
	x
}

##private: what the engine needs of an ordinal model beside its predictors and settings: the levels, the link, the linear covariates and the groups
ordinal_parts = function(bart_machine) additions_for_engine(bart_machine$additions, training_design(bart_machine), bart_machine$y)

##private: settings with a seed. Without one it depends on R's random numbers, so that set.seed() works. Every fit gets a seed of its own (bart::refit_seed)
with_seed = function(settings, seed){
	settings$seed = seed_or_from_r(seed)
	settings
}

##private: the errors of class probabilities (n x K) for the levels y, see bart::OrdinalErrors; named by the loss functions of bartMachineCV()
ordinal_errors = function(y, y_levels, probabilities) bart_ordinal_errors_cpp(match(as.character(y), y_levels) - 1L, unname(probabilities))

##private: a model of all the rows that is set up but not sampled, whose data and settings the models of the folds take, and the folds from 1
ordinal_cv_setup = function(X, y, folds_vec, first_point, args, chain_share){
	template = do.call(build_bart_machine_without_gibbs_sampling, c(list(X = X, y = y, run_in_sample = FALSE, verbose = FALSE), first_point, args))
	if (length(folds_vec) != template$n){
		stop("folds_vec must give the fold of each row: a vector of integers, one per row of X.", call. = FALSE)
	}
	folds = sort(unique(folds_vec))
	if (length(folds) < 2){
		stop("folds_vec must have at least two folds.", call. = FALSE)
	}
	list(template = template, x = training_predictors(template), parts = ordinal_parts(template), fold = match(folds_vec, folds), num_folds = length(folds),
		settings = with_seed(refit_settings(template, chain_share = chain_share), args$seed))
}

##private: cross_validate_grid() for an ordinal response: the out-of-fold class probabilities at every point of the grid (an n x K x points array)
##and the template. A fold's models have the same seed at every point.
cross_validate_ordinal_grid = function(X, y, folds_vec, grid, args, verbose, chain_share = 1){
	setup = ordinal_cv_setup(X, y, folds_vec, if (!is.null(grid)) as.list(grid[1, c("num_trees", "k", "alpha")]), args, chain_share)
	if (is.null(grid)){
		grid = as.data.frame(setup$template[c("num_trees", "k", "alpha")])
	}
	probabilities = cross_validate_by_engine("bart_ordinal_cross_validate_cpp", setup$template, setup$x, setup$settings, setup$parts, setup$fold, setup$num_folds,
		cbind(grid$k, grid$alpha, grid$num_trees), as.integer(bart_machine_num_cores()), verbose)
	dimnames(probabilities) = list(NULL, setup$template$y_levels, NULL)
	list(probabilities = probabilities, template = setup$template)
}

##private: search_hyperparameters() for an ordinal response
search_ordinal_hyperparameters = function(X, y, folds_vec, grid, method, budget, loss, args, verbose, chain_share = 1){
	setup = ordinal_cv_setup(X, y, folds_vec, as.list(grid[1, c("num_trees", "k", "alpha")]), args, chain_share)
	trials_data_frame(cross_validate_by_engine("bart_ordinal_search_cpp", setup$template, setup$x, setup$settings, setup$parts, setup$fold, setup$num_folds, search_ranges(grid), method, budget, loss,
		setup$settings$seed, as.integer(bart_machine_num_cores()), verbose))
}

##private: the most probable level of every row
ordinal_labels = function(bart_machine, probabilities){
	factor(bart_machine$y_levels[max.col(probabilities, ties.method = "first")], levels = bart_machine$y_levels, ordered = TRUE)
}

##private: what k_fold_cv() returns for an ordinal response
out_of_fold_results_ordinal = function(template, y, p_hat, folds_vec){
	errors = multiclass_errors(template, y, p_hat)
	list(y_hat = ordinal_labels(template, p_hat), phat = p_hat, confusion_matrix = errors$confusion_matrix,
		misclassification_error = errors$misclassification_error,
		ranked_probability_score = ordinal_errors(y, template$y_levels, p_hat)[["RPS"]],
		brier_score = errors$brier_score, log_loss = errors$log_loss, folds = folds_vec)
}

##private: as bart_replicate_inclusion_cpp, for an ordinal model
replicate_inclusion_ordinal = function(bart_machine, settings, num_models, count_trees, verbose){
	bart_ordinal_replicate_inclusion_cpp(training_predictors(bart_machine), with_seed(settings, bart_machine$seed), ordinal_parts(bart_machine),
		as.integer(num_models), count_trees, as.integer(bart_machine_num_cores()), verbose)
}

##private: as bart_replicate_interactions_cpp
replicate_interactions_ordinal = function(bart_machine, settings, num_models, verbose){
	bart_ordinal_replicate_interactions_cpp(training_predictors(bart_machine), with_seed(settings, bart_machine$seed), ordinal_parts(bart_machine),
		as.integer(num_models), as.integer(bart_machine_num_cores()), verbose)
}

##private: as bart_permuted_inclusion_cpp: row 1 the average proportions of num_replicates models of the data, the others those on permuted responses
permuted_inclusion_ordinal = function(bart_machine, settings, num_replicates, num_permutations, verbose){
	bart_ordinal_permuted_inclusion_cpp(training_predictors(bart_machine), with_seed(settings, bart_machine$seed), ordinal_parts(bart_machine),
		as.integer(num_replicates), as.integer(num_permutations), as.integer(bart_machine_num_cores()), verbose)
}

##private: as bart_cross_validate_selection_cpp: the sums of the ranked probability scores of the held-out records, by fold and rule
cross_validate_selection_ordinal = function(bart_machine, settings_permuted, settings_final, fold, num_folds, num_replicates, num_permutations, alpha, verbose){
	bart_ordinal_cross_validate_selection_cpp(training_predictors(bart_machine), with_seed(settings_permuted, bart_machine$seed), settings_final,
		ordinal_parts(bart_machine), fold, num_folds, as.integer(num_replicates), as.integer(num_permutations), alpha,
		as.integer(bart_machine_num_cores()), verbose)
}

##private: the statistic of the covariate test, the in-sample ranked probability score, of the model itself
observed_loss_ordinal = function(bart_machine){
	p_hat = if (!is.null(bart_machine$p_hat_train)) bart_machine$p_hat_train else additions_posterior(bart_machine, training_design(bart_machine))$class_probs
	ordinal_errors(bart_machine$y, bart_machine$y_levels, p_hat)[["RPS"]]
}

##private: what the covariates of the covariate test are: columns of the model matrix, linear covariates (their numbers) or the groups
ordinal_test_columns = function(bart_machine, covariates){
	linear = bart_machine$additions$linear$names
	group = bart_machine$additions$group$name
	other = if (is.character(covariates)) intersect(covariates, c(linear, group)) else character(0)
	list(predictors = as.integer(unlist(lapply(covariates[!(covariates %in% other)], columns_of_covariate, bart_machine = bart_machine))),
		linear = match(setdiff(other, group), linear), groups = !is.null(group) && group %in% other)
}

##private: that of models with the settings of bart_machine and the rows of the columns (none: the response) permuted; it ends early with stop_alpha
permuted_losses_ordinal = function(bart_machine, columns, num_permutations, stop_alpha, limit, verbose){
	bart_ordinal_permuted_losses_cpp(training_predictors(bart_machine), with_seed(bart_machine$engine_settings, bart_machine$seed), ordinal_parts(bart_machine),
		columns$predictors - 1L, columns$linear - 1L, columns$groups, as.integer(num_permutations),
		if (is.null(stop_alpha)) NA_real_ else as.numeric(stop_alpha), limit, as.integer(bart_machine_num_cores()), verbose)
}

##private: pd_plot() of an ordinal model: the class probabilities, a panel per level, and in the result also the latent mean, both averaged over the
##records (a random share prop_data of them, drawn for each value) with the predictor set to each value, for every posterior draw.
##column: of the model matrix, or if there is no such column (NA) name is that of a linear covariate; zeroed: its missingness indicator, if there is one
pd_plot_ordinal = function(bart_machine, column, name, zeroed, x_j_quants, lower_ci, upper_ci, prop_data, verbose){
	design = additions_design(bart_machine$additions, training_design(bart_machine))
	pd = bart_ordinal_partial_dependence_cpp(bart_machine$fit$forest, bart_machine$fit$augmented, training_predictors(bart_machine), design$L, design$groups,
		if (is.na(column)) -1L else as.integer(column - 1), if (is.na(column)) match(name, bart_machine$additions$linear$names) - 1L else -1L, as.integer(zeroed - 1),
		as.numeric(x_j_quants), prop_data, if (max(1, round(bart_machine$n * prop_data)) < bart_machine$n) seed_or_from_r(bart_machine$seed) else 0L,
		as.integer(bart_machine_num_cores()))
	out = class_partial_dependence(pd$probabilities, x_j_quants, bart_machine$y_levels, name, lower_ci, upper_ci, verbose)
	invisible(c(out, list(prop_data = prop_data, bart_avg_latent_by_quantile = engine_row_means(pd$latent),
		bart_avg_latent_lower = as.numeric(matrixStats::rowQuantiles(pd$latent, probs = lower_ci)),
		bart_avg_latent_upper = as.numeric(matrixStats::rowQuantiles(pd$latent, probs = upper_ci)))))
}
