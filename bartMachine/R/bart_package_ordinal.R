##What the functions that refit a model (cross-validation, variable importance and selection, the covariate test) and pd_plot() do for an ordinal
##model: the response an ordered factor with K > 2 levels (bart_package_sampler_additions.R). Every fit, permutation and error is the engine's; here
##are only the loops over the fits, which are built one after another, each with its chains in parallel.

##private: whether the model is an ordinal one whose only addition to the sampler is the ordinal response
is_plain_ordinal = function(bart_machine){
	a = bart_machine$additions
	identical(bart_machine$pred_type, "ordinal") && is.null(a$linear) && is.null(a$group)
}

##private: the seeds of num fits made from one model: spread out, so that they are neither the model's own seed nor those of the fits made from a
##model with the next seed. Without a seed they depend on R's random numbers, so that set.seed() works.
refit_seeds = function(seed, num){
	as.integer((seed_or_from_r(seed) + 1000003 * seq_len(num)) %% .Machine$integer.max)
}

##private: the engine's random permutation of 1, ..., n (n folds of one record each)
engine_permutation = function(n, seed) bart_random_folds_cpp(as.integer(n), as.integer(n), seed)

##private: an ordinal model of the predictors x and the levels y with other settings than those of bart_machine; what additions_posterior() needs of it
refit_ordinal = function(bart_machine, x, y, settings, seed){
	settings$seed = seed
	fit = bart_build_augmented_cpp(x, as.double(as.integer(y) > 1), settings, additions_for_engine(bart_machine$additions, x, y),
		as.integer(bart_machine_num_cores()), FALSE, FALSE)
	list(fit = fit, additions = bart_machine$additions)
}

##private: progress of the loops, as the engine shows it for the other models
show_refit = function(verbose) if (verbose) cat(".")

##private: the errors of class probabilities (n x K) for the levels y. The ranked probability score (Epstein 1969) is the sum over the K - 1
##cutpoints of the Brier scores of P(y <= level k), so for two levels it is the Brier score of binary classification
ordinal_errors = function(y, y_levels, probabilities){
	level = match(as.character(y), y_levels)
	e = bart_multiclass_errors_cpp(level - 1L, unname(probabilities))
	below = numeric(length(level))
	rps = 0
	for (k in seq_len(length(y_levels) - 1)){
		below = below + probabilities[, k]
		rps = rps + bart_errors_cpp(as.numeric(level <= k), below, TRUE, 0.5)$brier_score
	}
	list(ranked_probability_score = rps, brier_score = e$brier_score, log_loss = e$log_loss, misclassification_error = e$misclassified)
}

##private: cross_validate_grid() for an ordinal response: the out-of-fold class probabilities at every point of the grid (a list of n x K matrices)
##and the template. A fold's models have the same seed at every point.
cross_validate_ordinal_grid = function(X, y, folds_vec, grid, args, verbose, chain_share = 1){
	template = do.call(build_bart_machine_without_gibbs_sampling, c(list(X = X, y = y, run_in_sample = FALSE, verbose = FALSE),
		if (!is.null(grid)) as.list(grid[1, c("num_trees", "k", "alpha")]), args))
	if (is.null(grid)){
		grid = as.data.frame(template[c("num_trees", "k", "alpha")])
	}
	if (length(folds_vec) != template$n){
		stop("folds_vec must give the fold of each row: a vector of integers, one per row of X.", call. = FALSE)
	}
	x = training_predictors(template)
	folds = sort(unique(folds_vec))
	if (length(folds) < 2){
		stop("folds_vec must have at least two folds.", call. = FALSE)
	}
	seeds = refit_seeds(args$seed, length(folds))
	probabilities = lapply(seq_len(nrow(grid)), function(g){
		settings = refit_settings(template, num_trees = grid$num_trees[g], chain_share = chain_share)
		settings$k = as.double(grid$k[g])
		settings$alpha = as.double(grid$alpha[g])
		p_hat = matrix(NA_real_, template$n, length(template$y_levels), dimnames = list(NULL, template$y_levels))
		for (f in seq_along(folds)){
			held_out = folds_vec == folds[f]
			model = refit_ordinal(template, x[!held_out, , drop = FALSE], y[!held_out], settings, seeds[f])
			p_hat[held_out, ] = additions_posterior(model, x[held_out, , drop = FALSE])$class_probs
			show_refit(verbose)
		}
		p_hat
	})
	list(probabilities = probabilities, template = template)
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
		ranked_probability_score = ordinal_errors(y, template$y_levels, p_hat)$ranked_probability_score,
		brier_score = errors$brier_score, log_loss = errors$log_loss, folds = folds_vec)
}

##private: the inclusion proportions of num models of the data, or of permuted responses: a row per model
replicate_inclusion_ordinal = function(bart_machine, settings, seeds, count_trees, permute, verbose){
	x = training_predictors(bart_machine)
	y = bart_machine$y
	props = lapply(seeds, function(seed){
		model = refit_ordinal(bart_machine, x, if (permute) y[engine_permutation(length(y), seed)] else y, settings, seed)
		show_refit(verbose)
		bart_inclusion_shares_cpp(model$fit$forest, count_trees)
	})
	matrix(unlist(props), nrow = length(seeds), ncol = ncol(x), byrow = TRUE)
}

##private: as bart_permuted_inclusion_cpp: row 1 the average proportions of num_replicates models of the data, the others those on permuted responses
permuted_inclusion_ordinal = function(bart_machine, settings, num_replicates, num_permutations, verbose){
	seeds = refit_seeds(bart_machine$seed, num_replicates + num_permutations)
	on_data = seq_len(num_replicates)
	rbind(engine_col_means(replicate_inclusion_ordinal(bart_machine, settings, seeds[on_data], FALSE, FALSE, verbose)),
		replicate_inclusion_ordinal(bart_machine, settings, seeds[-on_data], FALSE, TRUE, verbose))
}

##private: the statistic of the covariate test, the in-sample ranked probability score, of the model itself
observed_loss_ordinal = function(bart_machine){
	p_hat = if (!is.null(bart_machine$p_hat_train)) bart_machine$p_hat_train else
		additions_posterior(bart_machine, training_predictors(bart_machine))$class_probs
	ordinal_errors(bart_machine$y, bart_machine$y_levels, p_hat)$ranked_probability_score
}

##private: that of models with the settings of bart_machine and the rows of the columns (none: the response) permuted. With stop_alpha it ends as
##the engine's permuted_fit does (permutation_stop_after() in src/bart_refits.h): once so many are at most limit that the test cannot reject
permuted_losses_ordinal = function(bart_machine, columns, num_permutations, stop_alpha, limit, verbose){
	x = training_predictors(bart_machine)
	y = bart_machine$y
	stop_after = if (is.null(stop_alpha)) Inf else max(1, floor(stop_alpha * (num_permutations + 1) + 1e-8))
	losses = numeric(0)
	as_good = 0
	for (seed in refit_seeds(bart_machine$seed, num_permutations)){
		rows = engine_permutation(length(y), seed)
		x_b = x
		y_b = y
		if (length(columns) == 0){
			y_b = y[rows]
		} else {
			x_b[, columns] = x[rows, columns]
		}
		model = refit_ordinal(bart_machine, x_b, y_b, bart_machine$engine_settings, seed)
		loss = ordinal_errors(y_b, bart_machine$y_levels, additions_posterior(model, x_b)$class_probs)$ranked_probability_score
		show_refit(verbose)
		losses = c(losses, loss)
		as_good = as_good + (loss <= limit)
		if (as_good >= stop_after){
			break
		}
	}
	losses
}

##private: pd_plot() of an ordinal model: the class probabilities, a panel per level, and in the result also the latent mean, both averaged over the
##records (a random share prop_data of them, drawn for each value) with the predictor set to each value, for every posterior draw.
##column: of the model matrix; zeroed: its missingness indicator, if there is one
pd_plot_ordinal = function(bart_machine, column, zeroed, x_j_quants, lower_ci, upper_ci, prop_data, verbose){
	x = training_predictors(bart_machine)
	n = nrow(x)
	K = length(bart_machine$y_levels)
	num_samples = forest_num_samples(bart_machine$fit$forest)
	num_values = length(x_j_quants)
	used = max(1, round(n * prop_data))
	seeds = if (used < n) refit_seeds(bart_machine$seed, num_values)
	rows_at_once = max(1, floor(MAX_CACHED_DRAWS / (num_samples * K))) #the draws of all rows need not fit into memory
	probabilities = array(0, c(num_values, num_samples, K))
	latent = matrix(0, num_values, num_samples)
	for (v in seq_len(num_values)){
		rows = if (used < n) which(engine_permutation(n, seeds[v]) <= used) else seq_len(n)
		for (block in split(rows, ceiling(seq_along(rows) / rows_at_once))){
			x_v = x[block, , drop = FALSE]
			x_v[, column] = x_j_quants[v]
			x_v[, zeroed] = 0
			post = additions_posterior(bart_machine, x_v, class_draws = TRUE)
			probabilities[v, , ] = probabilities[v, , ] + engine_col_sums(matrix(post$class_draws, nrow = length(block)))
			latent[v, ] = latent[v, ] + engine_col_sums(post$draws)
		}
	}
	probabilities = probabilities / used
	latent = latent / used
	out = class_partial_dependence(probabilities, x_j_quants, bart_machine$y_levels, bart_machine$training_data_features_with_missing_features[column],
		lower_ci, upper_ci, verbose)
	invisible(c(out, list(prop_data = prop_data, bart_avg_latent_by_quantile = engine_row_means(latent),
		bart_avg_latent_lower = as.numeric(matrixStats::rowQuantiles(latent, probs = lower_ci)),
		bart_avg_latent_upper = as.numeric(matrixStats::rowQuantiles(latent, probs = upper_ci)))))
}
