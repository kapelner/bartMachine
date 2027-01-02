BART_NUM_CORES_DEFAULT = 1 #Stay conservative as a default

#' @rdname bartMachine
#' @export
##build a BART model
build_bart_machine = function(X = NULL, y = NULL, Xy = NULL, 
		num_trees = 50, #found many times to not get better after this value... so let it be the default, it's faster too 
		num_burn_in = 250, 
		num_samples = NULL, 
		alpha = 0.95,
		beta = 2,
		k = if (is.null(quantile)) 2 else 5, #as in bartMachine()
		q = 0.9,
		nu = 3.0,
		prob_rule_class = 0.5,
		mh_prob_steps = c(2.5, 2.5, 4) / 9, #only the first two matter
		debug_log = FALSE,
		run_in_sample = TRUE,
		s_sq_y = "mse", # "mse", "mse_df" or "var"
		sig_sq_est = NULL, #you can pass this in to speed things up if you have an idea about what you want to use a priori
		print_tree_illustrations = FALSE, #POWER USERS ONLY
		cov_prior_vec = NULL,
		interaction_constraints = NULL,
		use_missing_data = FALSE,
		missing_indicators = FALSE,
		impute_for_lm = TRUE,
		mem_cache_for_speed = TRUE,
		flush_indices_to_save_RAM = TRUE,
		serialize = FALSE,
		seed = NULL,
		use_xoshiro = FALSE,
		verbose = getOption("bartMachine.verbose", TRUE),
		num_chains = NULL,
		dispersed_starts = FALSE,
		thin = 1L,
		num_cuts = NULL,
		change_any_node = FALSE,
		sample_k = NULL,
		num_warm_start = 0L,
		sparse = TRUE,
		factor_orders = 0L,
		linear_covariates = NULL,
		random_intercepts = NULL,
		censored = NULL,
		y_upper = NULL,
		heteroskedastic = FALSE,
		num_variance_trees = 50L,
		variance_prior_sd = 1.5,
		ordinal_link = "probit",
		multiclass_method = "probit_independent",
		class_order = NULL,
		reference_class = NULL,
		keep_leaf_y_avg = FALSE,
		response_transform = "none",
		quantile = NULL,
		nonparametric_errors = FALSE,
		error_prior = NULL,
		soft_splits = FALSE,
		wait = TRUE,
		...){
  accept_old_names(list(...))

  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_int(num_trees, lower = 1)
  assert_int(num_burn_in, lower = 0)
  assert_int(num_samples, lower = 1, null.ok = TRUE)
  assert_number(alpha, lower = 0, upper = 1)
  assert_number(beta, lower = 0)
  assert_number(k, lower = .Machine$double.eps)
  assert_number(q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
  assert_number(nu, lower = .Machine$double.eps)
  assert_number(prob_rule_class, lower = 0, upper = 1)
  assert_numeric(mh_prob_steps, len = 3, lower = .Machine$double.eps)
  assert_flag(debug_log)
  assert_flag(run_in_sample)
  assert_choice(s_sq_y, c("mse", "mse_df", "var"))
  assert_number(sig_sq_est, lower = .Machine$double.eps, finite = TRUE, null.ok = TRUE)
  assert_flag(print_tree_illustrations)
  assert_numeric(cov_prior_vec, lower = .Machine$double.eps, finite = TRUE, any.missing = FALSE, min.len = 1, null.ok = TRUE)
  assert_list(interaction_constraints, null.ok = TRUE)
  assert_flag(use_missing_data)
  assert_flag(missing_indicators)
  assert_flag(impute_for_lm)
  assert_flag(mem_cache_for_speed)
  assert_flag(flush_indices_to_save_RAM)
  assert_flag(serialize)
  assert_int(seed, null.ok = TRUE)
  assert_flag(use_xoshiro)
  assert_flag(verbose)
  assert_int(num_chains, lower = 1, null.ok = TRUE)
  assert_flag(dispersed_starts)
  assert_count(thin, positive = TRUE)
  assert_int(num_cuts, lower = 1, upper = 1e6, null.ok = TRUE)
  assert_flag(change_any_node)
  assert_flag(sample_k, null.ok = TRUE)
  assert_flag(sparse)
  assert_flag(keep_leaf_y_avg)
  assert_choice(response_transform, RESPONSE_TRANSFORMS)
  assert_number(quantile, lower = 0, upper = 1, null.ok = TRUE)
  assert_flag(soft_splits)
  assert_flag(wait)
  assert_int(factor_orders, lower = 0)
  assert_int(num_warm_start, lower = 0, upper = num_burn_in)
  check_variance_prior_sd(variance_prior_sd, heteroskedastic)
  assert_choice(multiclass_method, MULTICLASS_METHODS)
  #settings that only meant something to the Java engine of 1.x: a warning once per session
  warn_ignored_settings(list(use_xoshiro = use_xoshiro, debug_log = debug_log))

	if (verbose){
		cat("bartMachine initializing with", num_trees, "trees...\n")	
	}	
	t0 = Sys.time()
	
	if ((is.null(X) && is.null(Xy)) || is.null(y) && is.null(Xy)){
		stop("Give the training data as X (a data frame) and y, or as a data frame Xy whose response is the column named \"y\".", call. = FALSE)
	} else if (!is.null(X) && !is.null(y) && !is.null(Xy)){
		stop("Give X and y, or Xy, not both.", call. = FALSE)		
	} else if (is.null(X) && is.null(y)){ #they specified Xy, so now just pull out X,y
		#first ensure it's a dataframe
		if (!inherits(Xy, "data.frame")){
			stop(paste("The training data Xy must be a data frame."), call. = FALSE)	
		}
		parts = split_Xy(Xy)
		y = parts$y
		X = parts$X
	}
	
	#make sure it's a data frame
	if (!inherits(X, "data.frame")){
		stop(paste("The training data X must be a data frame."), call. = FALSE)	
	}
	X = own_data(X)
	if (soft_splits){ #a prototype (bart_package_soft_splits.R)
		stop_if_not_for_soft_splits(y, as.list(environment()))
	}
	if (!wait){
		stop_if_not_for_background()
	}
	check_quantile(quantile, y, censored, y_upper, heteroskedastic, response_transform, num_warm_start)
	y = transform_response(y, response_transform, censored, y_upper) #from here on, the response as it is modelled
	#an unordered factor with more than two levels: several forests (bart_package_multiclass.R); an ordered one is an ordinal model
	if (is.factor(y) && !is.ordered(y) && nlevels(y) > 2){
		check_error_prior(nonparametric_errors, error_prior, y, NULL, FALSE, FALSE, "none") #refused
		return(build_bart_machine_multiclass(X, y, multiclass_method, class_order, reference_class,
			mget(multiclass_passed_arguments(), envir = environment())))
	}
	#the additions to the sampler of 2.3.0 (bart_package_sampler_additions.R); the column of the random intercepts is not a predictor of the trees
	additions = setup_sampler_additions(X, y, linear_covariates, random_intercepts, censored, y_upper, heteroskedastic, num_variance_trees, ordinal_link,
		quantile = quantile, nonparametric_errors = nonparametric_errors, error_prior = error_prior, response_transform = response_transform,
		variance_prior_sd = variance_prior_sd)
	if (isTRUE(additions$nonparametric_errors) && num_warm_start > 0){
		stop("nonparametric_errors = TRUE does not go with num_warm_start.", call. = FALSE)
	}
	group_values = NULL
	linear_values = NULL
	X_given = X
	if (!is.null(additions$group)){
		group_values = X[[additions$group$name]]
		X = without_columns(X, additions$group$name)
	}
	if (!is.null(additions$linear)){ #the linear covariates are not predictors of the trees either
		linear_values = as.matrix(X[, additions$linear$names, drop = FALSE])
		X = without_columns(X, additions$linear$names)
	}
	if (verbose){
		cat("bartMachine vars checked...\n")
	}	
	#now take care of classification or regression
	y_levels = levels(y)
	if (inherits(y, "numeric") || inherits(y, "integer")){ #if y is numeric, then it's a regression problem
		if (inherits(y, "integer")){
			if (verbose){
				cat("Warning: The response y is integer, bartMachine will run regression.\n")
			}
		}
		if (inherits(y, "integer")){
			y = as.numeric(y)
		}		
		y_remaining = y
		pred_type = "regression"
	} else if (isTRUE(additions$ordinal)){ #an ordered factor with three or more levels: a cumulative probit model
		y_remaining = as.numeric(as.integer(y) > 1) #the engine ignores it, as it samples the latent variables from the levels
		pred_type = "ordinal"
	} else if (inherits(y, "factor") & length(y_levels) == 2){ #if y is a factor and binary
		#convenience for users that use 0/1 variables to ensure positive category is first as a level and a label (i.e. the naive expectation)
		if (all(sort(levels(factor(y))) == c("0", "1"))){
			y = factor(y, levels = c(1, 0), labels = c(1, 0))
			y_levels = levels(y)
		}		
		y_remaining = ifelse(y == y_levels[1], 1, 0)
		pred_type = "classification"
	} else { #otherwise throw an error
		stop("y must be numeric or a factor; this one is ", class(y)[1], ". For classification, convert it with factor(y).", call. = FALSE)
	}
	
	if (ncol(X) == 0){
		stop("X has no columns: give at least one predictor.", call. = FALSE)
	}
	if (nrow(X) == 0){
		stop("X has no rows.", call. = FALSE)
	}
	if (!is.null(colnames(X))){
		check_names_of_columns(X, "X")
	}
	if (length(y) != nrow(X)){
		stop("y has ", length(y), " values but X has ", nrow(X), " rows: give one response per row.", call. = FALSE)
	}
	#if no column names, make up names
	if (is.null(colnames(X))){
		colnames(X) = paste("V", seq(from = 1, to = ncol(X), by = 1), sep = "")
	}
	
	if (any(mh_prob_steps < 0)){
		stop("mh_prob_steps (the weights of grow, prune and change) must all be greater than 0.", call. = FALSE)
	}
	
	#now we should regenerate the factors for the factor columns
	predictors_which_are_factors = names(which(sapply(X, is.factor)))
	for (predictor in predictors_which_are_factors){
		X[, predictor] = factor(X[, predictor])
	}
	if (verbose){
		cat("bartMachine factors created...\n")
	}
	
	if (anyNA(y_remaining)){
		stop("y has ", sum(is.na(y)), " missing values: drop those rows (e.g. with complete.cases()) before fitting.", call. = FALSE) #same bits: a count of missing values, exact
	}
	if (pred_type == "regression"){
		if (any(is.infinite(y_remaining))){
			stop("y has infinite values: drop or correct those rows before fitting.", call. = FALSE)
		}
		if (max(y_remaining) == min(y_remaining)){
			stop("y is constant, so there is nothing to model.", call. = FALSE)
		}
	}
	
	#if we're not using missing data, there must not be any
	if (!use_missing_data){
		rows_with_missing = nrow(X) - nrow(na.omit(X))
		if (rows_with_missing > 0){
			stop("You have ", rows_with_missing, " observations with missing data. \nYou must either omit your missing data using \"na.omit()\" or turn on the\n\"use_missing_data\" feature in order to use bartMachine.\n")
		}
	}
	if (verbose){
		cat("bartMachine before preprocess...\n")
	}
	
	pre_process_obj = pre_process_training_data(X, missing_indicators, factor_orders)
	model_matrix_training_data = cbind(pre_process_obj$data, y_remaining)
	p = ncol(model_matrix_training_data) - 1 # we subtract one because we tacked on the response as the last column
	if (verbose){
		cat("bartMachine after preprocess...", p, "total features...\n")
	}
	null_cov_prior_vec = is.null(cov_prior_vec) #the default shares the weight of a predictor among the dummies of a factor

	if (!is.null(interaction_constraints)){
		if (!inherits(interaction_constraints, "list")){
			stop("specified parameter \"interaction_constraints\" must be a list")
		} else if (length(interaction_constraints) == 0){
			stop("interaction_constraints list cannot be empty")
		}
		
		col_names = colnames(X)
		for (a in 1 : length(interaction_constraints)){
			vars_a = interaction_constraints[[a]]
			vars_a_converted = integer(length(vars_a))
			#check if the constraint components are valid features
			for (b in 1 : length(vars_a)){
				var = vars_a[[b]]
				if (inherits(var, "factor")){
					var = as.character(var)
				}
				if (inherits(var, "character")){
					idx = match(var, col_names)
					if (is.na(idx)){
						stop(paste("Element", var, "in interaction_constraints vector number", a, "is a string but not one of the column names of X."))
					}
					vars_a_converted[b] = idx - 1
				} else if (inherits(var, "numeric") || inherits(var, "integer")){
					if (var %% 1 != 0 || var < 1 || var > ncol(X)){
						stop(paste("Element", var, "in interaction_constraints vector number", a, "is numeric but not one of 1, ...,", ncol(X), "where", ncol(X), "is the number of columns in X."))
					}
					vars_a_converted[b] = as.integer(var) - 1
				} else {
					stop(paste("Element", var, "in interaction_constraints vector number", a, "has unsupported type."))
				}
			}
			interaction_constraints[[a]] = vars_a_converted
		}
	}
	#print("interaction_constraints:"); print(interaction_constraints)

	#set the std deviation of y to use
	if (ncol(model_matrix_training_data) - 1 >= nrow(model_matrix_training_data)){
		if (verbose){
			cat("warning: cannot use MSE of linear model for s_sq_y if p > n. bartMachine will use sample var(y) instead.\n")
		}
		s_sq_y = "var"
		
	}
	
  	##estimate sigma^2 to be given to the BART model
	sig_sq_est_given = !is.null(sig_sq_est)
	sample_var_y = NA_real_
	if (pred_type == "regression"){
		#the estimate on the scale of the transformed response; a sig_sq_est the user passes is on the scale of y
		#(as the sig_sq_est of a model is), so it is transformed with this y's range
		sample_var_y = bart_prior_variance_cpp(unname(model_matrix_training_data[, seq_len(p), drop = FALSE]), as.double(y),
				list(s_sq_y = s_sq_y, impute = impute_for_lm, sig_sq_est = sig_sq_est), as.integer(bart_machine_num_cores()))
		if (!sig_sq_est_given){
			sig_sq_est = sample_var_y * (max(y) - min(y))^2
		}
		if (verbose){
			if (sig_sq_est_given){
				cat("bartMachine using previous sigsq estimated...\n")
			} else {
				cat("bartMachine sigsq estimated...\n") #only print for regression
			}
		}
	}

	
	#if the user hasn't set a number of cores, set it here
	if (!exists("BART_NUM_CORES", envir = bartMachine_globals)){
		assign("BART_NUM_CORES", BART_NUM_CORES_DEFAULT, bartMachine_globals)
	}
	#load the number of cores the user set
	num_cores = get("BART_NUM_CORES", bartMachine_globals)
	#the number of Gibbs chains: one per core unless the user set it (then the model does not depend on the number of cores)
	chains_follow_cores = is.null(num_chains)
	if (chains_follow_cores){
		num_chains = num_cores
	}

	mh_prob_steps = mh_prob_steps / engine_sum(mh_prob_steps) #make sure it's a prob vec (the sum by the engine, the same bits everywhere)
	
	if (length(cov_prior_vec) != 0){
		#put in checks here for user to make sure the covariate prior vec is the correct length
		if (length(cov_prior_vec) < p){
			warning(paste("covariate prior vector length =", length(cov_prior_vec), "has to be equal to p =", p, "(the vector was lengthened with 1's)"))
			cov_prior_vec = c(cov_prior_vec, rep(1, p - length(cov_prior_vec)))
		}
		if (length(cov_prior_vec) > p){
			warning(paste("covariate prior vector length =", length(cov_prior_vec), "has to be equal to p =", p, "(the vector was shortened)"))
			cov_prior_vec = cov_prior_vec[1 : p]
		}
	}
	
	#sample_k = NULL: the engine draws k for binary classification; ordinal models, like multiclass ones, keep it fixed (it was studied for binary models only)
	if (is.null(sample_k) && pred_type == "ordinal"){
		sample_k = FALSE
	}
	#everything the engine needs to know besides the data, checked and completed there (src/bart_options.h)
	engine_settings = bart_settings_cpp(list(num_trees = num_trees, num_burn_in = num_burn_in,
			num_iterations_after_burn_in = num_samples, alpha = alpha, beta = beta, k = k, q = q, nu = nu,
			mh_prob_steps = mh_prob_steps, cov_prior_vec = cov_prior_vec, interaction_constraints = interaction_constraints,
			num_chains = if (chains_follow_cores) NULL else num_chains, thin = thin, num_cuts = num_cuts, dispersed_starts = dispersed_starts,
			change_any_node = change_any_node, sample_k = sample_k, num_warm_start = num_warm_start, sparse = sparse, mem_cache_for_speed = mem_cache_for_speed, seed = seed,
			keep_leaf_y_avg = keep_leaf_y_avg),
		pre_process_obj, pred_type != "regression", sample_var_y, as.integer(num_cores))
	num_samples = engine_settings$num_samples #NULL: resolved by the engine, 1500 for binary classification with a sampled k, else 1000
	num_gibbs = num_burn_in + num_samples
	cov_prior_vec = engine_settings$cov_split_prior
	interaction_constraints = engine_settings$interaction_groups #by column of the model matrix from here on
	
	#build the bart machine and let the user know what type of BART this is
	if (verbose){
		cat("Now building bartMachine for", pred_type)
		if (pred_type == "classification"){
			cat(" where \"", y_levels[1], "\" is considered the target level", sep = "")
		}
		cat("...")
		if (length(cov_prior_vec) != 0){
			cat("Covariate importance prior ON. ")
		}
		if (use_missing_data){
			cat("Missing data feature ON. ")
		}
		if (dispersed_starts){
			cat("Dispersed starting trees ON. ")
		}
		if (thin != 1){
			cat("Thinning ON (thin = ", thin, "). ", sep = "")
		}
		if (!is.null(num_cuts)){
			cat("Split point grid ON (num_cuts = ", num_cuts, "). ", sep = "")
		}
		if (missing_indicators){
			cat("Missingness used as covariates. ")
		}
		cat("\n")
	}
	#if the user wants in-sample statistics, have the engine average the in-sample predictions during the Gibbs sampling
	#so the forest need not be evaluated on the training data again afterwards
	#a model built by build_bart_machine_without_gibbs_sampling (for k_fold_cv) is set up as usual but not sampled
	gibbs_sample = !isTRUE(get0("SKIP_GIBBS_SAMPLING", envir = bartMachine_globals, inherits = FALSE))
	run_in_sample = run_in_sample && gibbs_sample
	fit = NULL
	background = NULL #the identifier of a model that is built in the background
	if (gibbs_sample){
		if (soft_splits){
			fit = bart_soft_build_cpp(unname(model_matrix_training_data[, seq_len(p), drop = FALSE]), as.double(y_remaining), engine_settings, list(bandwidth_mean = 0.1),
				as.integer(num_cores), run_in_sample, verbose, background = !wait)
			if (!wait){
				background = fit$id
			}
		} else if (is.null(additions) && !wait){
			background = start_in_background(unname(model_matrix_training_data[, seq_len(p), drop = FALSE]), as.double(y_remaining), engine_settings, NULL,
				as.integer(num_cores), run_in_sample)
		} else if (is.null(additions)){
			fit = bart_build_cpp(unname(model_matrix_training_data[, seq_len(p), drop = FALSE]), as.double(y_remaining), engine_settings, as.integer(num_cores), run_in_sample, verbose)
		} else {
			training_matrix = model_matrix_training_data[, seq_len(p), drop = FALSE]
			if (!is.null(group_values)){
				attr(training_matrix, "groups") = group_codes(additions, group_values)
			}
			if (!is.null(linear_values)){
				attr(training_matrix, "linear") = linear_values
			}
			if (isTRUE(additions$nonparametric_errors)){ #the scale of the clusters' means, from the residuals of the regression behind sig_sq_est
				additions$error_prior$largest_residual = bart_largest_residual_cpp(unname(training_matrix), as.double(y_remaining), impute_for_lm, s_sq_y)
			}
			if (wait){
				fit = bart_build_augmented_cpp(unname(training_matrix), as.double(y_remaining), engine_settings,
					additions_for_engine(additions, training_matrix, y), as.integer(num_cores), run_in_sample, verbose)
			} else {
				background = start_in_background(unname(training_matrix), as.double(y_remaining), engine_settings,
					additions_for_engine(additions, training_matrix, y), as.integer(num_cores), run_in_sample)
			}
		}
	}
	
	#the rest needs the draws, so for a model that is built in the background it is done by bart_machine_wait()
	complete = function(){
		#identifies the fit in the cache of predictions; a copy or a reloaded model has the same trees and so the same id
		if (gibbs_sample){
			fit$id = bart_fresh_id_cpp()
			if (sparse){
				names(fit$split_probs) = colnames(model_matrix_training_data)[seq_len(p)]
			}
		}
		#now once it's done, let's extract things that are related to diagnosing the build of the BART model
	
		bart_machine = list(
				fit = fit,
				engine_settings = engine_settings,
				training_data_features = colnames(model_matrix_training_data)[1 : ifelse(use_missing_data && missing_indicators, (p / 2), p)],
				training_data_features_with_missing_features = colnames(model_matrix_training_data)[1 : p], #always return this even if there's no missing features
				X = X,
				y = y,
				y_levels = y_levels,
				pred_type = pred_type,
				model_matrix_training_data = model_matrix_training_data,
				n = nrow(model_matrix_training_data),
				p = p,
				data_column = pre_process_obj$data_column, #the number (0-based) of the column of X behind each column of the model matrix
				num_cores = cores_in_use(num_cores),
				num_chains = num_chains,
				chains_follow_cores = chains_follow_cores,
				dispersed_starts = dispersed_starts,
				thin = as.integer(thin),
				num_cuts = if (is.null(num_cuts)) NULL else as.integer(num_cuts),
				change_any_node = change_any_node,
				sample_k = engine_settings$sample_k, #NULL resolved by the engine: TRUE for classification, FALSE for regression
				num_warm_start = as.integer(num_warm_start),
				sparse = sparse,
				factor_orders = as.integer(factor_orders),
				num_trees = num_trees,
				num_burn_in = num_burn_in,
				num_iterations_after_burn_in = num_samples, 
				num_gibbs = num_gibbs,
				alpha = alpha,
				beta = beta,
				k = k,
				q = q,
				nu = nu,
				prob_rule_class = prob_rule_class,
				mh_prob_steps = mh_prob_steps,
				s_sq_y = s_sq_y,
				run_in_sample = run_in_sample,
				sig_sq_est = sig_sq_est,
				sig_sq_est_given = sig_sq_est_given,
				time_to_build = time_to_build,
				cov_prior_vec = cov_prior_vec,
				interaction_constraints = interaction_constraints,
				use_missing_data = use_missing_data,
				use_missing_data_dummies_as_covars = missing_indicators,
				impute_missingness_with_x_j_bar_for_lm = impute_for_lm,
				#removed in bartMachine >= 2.0; kept as fields because other packages (bartXViz) read them
				replace_missing_data_with_x_j_bar = FALSE,
				impute_missingness_with_rf_impute = FALSE,
				verbose = verbose,
				serialize = serialize,
				mem_cache_for_speed = mem_cache_for_speed,
				flush_indices_to_save_RAM = flush_indices_to_save_RAM,
				seed = seed,
				additions = additions
		)
		#the columns that are not predictors of the trees and so not in X: training_data() puts them back
		columns = c(additions$linear$names, additions$group$name)
		if (length(columns) > 0){
			bart_machine$X_additions = X_given[, columns, drop = FALSE]
		}
		if (keep_leaf_y_avg){ #absent when off, as in the models of 2.3.0 before the option
			bart_machine$keep_leaf_y_avg = TRUE
		}
		if (response_transform != "none"){ #absent when off, as in the models made before the option
			bart_machine$response_transform = response_transform
		}
		if (soft_splits){ #absent when off
			bart_machine$soft_splits = TRUE
		}
		if (pred_type == "ordinal"){ #for the functions that refit the model: what the trees do not see and X therefore does not have. Absent without them
			bart_machine$training_linear = linear_values
			if (!is.null(group_values)){
				bart_machine$training_groups = group_codes(additions, group_values)
			}
		}
		#if the user used a cov prior vec, pass it back
		if (!null_cov_prior_vec){
			bart_machine$cov_prior_vec = cov_prior_vec
		}
	
		#once its done gibbs sampling, see how the training data does if user wants
		bart_machine$fit$in_sample_mean = NULL #it is y_hat_train or p_hat_train below
		bart_machine$fit$noise_sd = NULL #it is noise_sd_train below
		if (run_in_sample){
			if (verbose){
				cat("evaluating in sample data...")
			}
			#the posterior mean of the in-sample predictions, computed during the Gibbs sampling
			in_sample_posterior_mean = fit$in_sample_mean
			if (pred_type == "regression"){
				#to get y_hat.. just take straight mean of posterior samples
				y_hat_train = in_sample_posterior_mean
				#return a bunch more stuff
				bart_machine$y_hat_train = y_hat_train
				bart_machine$residuals = y_remaining - bart_machine$y_hat_train
				bart_machine$noise_sd_train = fit$noise_sd #num_rows, min, median, max of the posterior means of s(x), for summary(); only of a heteroskedastic model
			}
			if (pred_type == "regression" && !is.null(quantile)){ #the check loss instead of squared errors
				bart_machine = with_quantile_in_sample(bart_machine, y_remaining)
			} else if (pred_type == "regression"){
				errors = bart_errors_cpp(y_remaining, y_hat_train, FALSE, prob_rule_class)
				bart_machine$L1_err_train = errors$L1_err
				bart_machine$L2_err_train = errors$L2_err
				bart_machine$PseudoRsq = errors$PseudoRsq
				bart_machine$rmse_train = errors$rmse
			} else if (pred_type == "classification"){
				#to get y_hat.. just take straight mean of posterior samples
				p_hat_train = in_sample_posterior_mean
				y_hat_train = labels_to_y_levels(bart_machine, p_hat_train > prob_rule_class)
				#return a bunch more stuff
				bart_machine$p_hat_train = p_hat_train
				bart_machine$y_hat_train = y_hat_train
			
				bart_machine$confusion_matrix = as.data.frame(confusion_matrix(bart_errors_cpp(y_remaining, p_hat_train, TRUE, prob_rule_class)$counts, y_levels))
				bart_machine$misclassification_error = bart_machine$confusion_matrix[3, 3]
			}
			if (pred_type == "ordinal"){
				p_hat_train = predict_ordinal(structure(bart_machine, class = "bartMachine"), X_given, "prob")
				bart_machine$p_hat_train = p_hat_train
				bart_machine$y_hat_train = factor(y_levels[max.col(p_hat_train, ties.method = "first")], levels = y_levels, ordered = TRUE)
				bart_machine$misclassification_error = sum(as.character(bart_machine$y_hat_train) != as.character(y)) / length(y) #same bits: a count of logicals (an integer) divided once
			}
			if (verbose){
				cat("done\n")
			}
		}
	
	
		#use R's S3 object orientation
		class(bart_machine) = "bartMachine"
		if (print_tree_illustrations && gibbs_sample){
			print_tree_illustrations_to_files(bart_machine, verbose = verbose)
		}
		bart_machine
	}
	if (is.null(background)){
		time_to_build = Sys.time() - t0
		return(complete())
	}
	num_samples_asked = num_samples
	new_background_build(background, num_burn_in = num_burn_in, num_samples = num_samples, num_chains = num_chains, thin = thin, watched = !soft_splits,
		complete = function(result, seconds){
			fit <<- result$fit
			time_to_build <<- seconds
			stopped_early = result$num_samples < num_samples_asked
			if (stopped_early){ #the model is one with the chains and the draws that there are
				num_samples <<- engine_settings$num_samples <<- result$num_samples
				num_chains <<- engine_settings$num_chains <<- result$num_chains
				num_gibbs <<- num_burn_in + num_samples
			}
			model = complete()
			if (stopped_early){ #absent otherwise
				model$stopped_early = TRUE
			}
			model
		})
}

##private: build_bart_machine(...) with everything set up (the preprocessing of the data, the estimate of sigma^2 and
##every setting of the engine) but without the Gibbs sampling, so the model cannot predict. k_fold_cv for regression
##uses this as the template whose data and settings its fold builds copy.
build_bart_machine_without_gibbs_sampling = function(...){
	assign("SKIP_GIBBS_SAMPLING", TRUE, bartMachine_globals)
	on.exit(assign("SKIP_GIBBS_SAMPLING", FALSE, bartMachine_globals))
	template = build_bart_machine(...)
	stop_if_quantile(template, "Cross-validation")
	if (!supports_k_fold_cv(template)){
		stop("Cross-validation does not support models with linear_covariates, random_intercepts, censoring or nonparametric_errors = TRUE, unless the response is ordinal.",
			call. = FALSE)
	}
	template
}

##private: the 3 x 3 table of actual (rows) and predicted levels with the error rates in its margins
confusion_matrix = function(counts, y_levels){
	m = matrix(0, 3, 3, dimnames = list(c(paste("actual", y_levels), "use errors"), c(paste("predicted", y_levels), "model errors")))
	m[1 : 2, 1 : 2] = counts
	m[3, 1 : 2] = round(c(m[2, 1], m[1, 2]) / colSums(m[1 : 2, 1 : 2]), 3) #same bits: sums of counts, exact
	m[1 : 2, 3] = round(c(m[1, 2], m[2, 1]) / rowSums(m[1 : 2, 1 : 2]), 3) #same bits: sums of counts, exact
	m[3, 3] = round((m[1, 2] + m[2, 1]) / sum(counts), 3) #same bits: a sum of counts, exact
	m
}

##private: the response and the predictors of Xy: the response is the column named y or, as ever, the last one if there is none of that name
split_Xy = function(Xy){
	if (ncol(Xy) < 2){
		stop("Xy must have a column of the response, named \"y\", and at least one predictor.", call. = FALSE)
	}
	at = match("y", names(Xy), nomatch = ncol(Xy))
	X = as.data.frame(Xy)[-at]
	names(X) = names(Xy)[-at] #as they were: [ makes those that two columns share unique
	unnamed = which(names(X) == "")
	names(X)[unnamed] = paste0("V", unnamed)
	list(X = X, y = as.data.frame(Xy)[[at]])
}

##private: what the functions that build many models from the data and settings of one (see src/bart_refits.h) hand to the engine

##the response as the engine takes it: 1 for the first level of a classification model's response
engine_response = function(bart_machine){
	if (bart_machine$pred_type == "regression") as.numeric(bart_machine$y) else as.numeric(bart_machine$y == bart_machine$y_levels[1])
}

##how the prior of sigma^2 is set from the data of each model
prior_variance_settings = function(bart_machine){
	list(s_sq_y = bart_machine$s_sq_y, impute = isTRUE(bart_machine$impute_missingness_with_x_j_bar_for_lm),
		sig_sq_est = if (isTRUE(bart_machine$sig_sq_est_given)) bart_machine$sig_sq_est else NULL)
}

##the model's own settings, with the number of chains that a new build would have: the one the user set, otherwise one per core
##or, with one_chain, one; chain_share: the share of its burn-in and of its kept draws
refit_settings = function(bart_machine, one_chain = FALSE, num_trees = NULL, chain_share = 1){
	settings = bart_machine$engine_settings
	if (!isFALSE(bart_machine$chains_follow_cores)){
		settings$num_chains = if (one_chain) 1L else as.integer(bart_machine_num_cores())
	}
	if (!is.null(num_trees)){
		settings$num_trees = as.integer(num_trees)
	}
	#shorter chains, but never fewer than 20 draws of each (or than the user asked for)
	if (chain_share < 1){
		settings$num_burn_in = as.integer(round(settings$num_burn_in * chain_share))
		settings$num_samples = as.integer(max(round(settings$num_samples * chain_share), min(settings$num_samples, 20 * settings$num_chains)))
	}
	settings
}

##those of the models on permuted data: at most 250 burn-in and at least 100 further iterations, and whatever the model's number of
##chains, one for regression and one per core for classification. Always with uniform split probabilities (sparse = FALSE):
##selection by permutation compares inclusion proportions with their permutation distribution, and the sparse prior piles the
##splits of every model, permuted ones included, onto a few predictors, which raises the null cutoffs until hardly anything is
##selected (on Friedman's function with n 500, 1 of 5 useful predictors by the local rule and none by the global rules, against
##all 5 with sparse = FALSE; calibration/inference/var_selection_study.R)
permutation_settings = function(bart_machine, num_trees = NULL){
	settings = refit_settings(bart_machine, num_trees = num_trees)
	settings$num_chains = if (bart_machine$pred_type == "regression") 1L else as.integer(bart_machine_num_cores())
	settings$num_burn_in = min(settings$num_burn_in, 250L)
	settings$num_samples = max(settings$num_samples, 100L)
	settings$sparse = FALSE
	settings
}


#build a BART-cv model
#' @rdname bartMachineCV
#' @export
build_bart_machine_cv = function(X = NULL, y = NULL, Xy = NULL, 
   ...,
		num_trees_cvs = c(50, 200),
		k_cvs = NULL,
		nu_q_cvs = NULL,
		k_folds = 5, 
		folds_vec = NULL, 
		use_xoshiro = FALSE,
		verbose = getOption("bartMachine.verbose", TRUE),
		loss_function = "Brier",
		num_chains = NULL,
		dispersed_starts = FALSE,
		thin = 1L,
		alpha_cvs = c(0.95),
		search = "grid",
		search_budget = NULL,
		cv_chain_share = 1,
		share_models = TRUE,
		num_cuts_cvs = list(NULL),
		sample_k_cvs = NULL,
		sparse_cvs = NULL,
		heteroskedastic_cvs = NULL,
		wait = TRUE){
  assert_flag(wait)
  if (!wait){
    caller = parent.frame()
    return(cross_validate_in_background(lapply(as.list(match.call())[-1], eval, envir = caller), verbose))
  }
  dots = accept_old_names(list(...), pass_on = TRUE)
  for (name in intersect(c("num_trees", "k", "nu", "q"), names(dots))){
    name_cvs = c(num_trees = "num_trees_cvs", k = "k_cvs", nu = "nu_q_cvs", q = "nu_q_cvs")[[name]]
    stop("bartMachineCV cross-validates ", name, ": give \"", name_cvs, "\", not \"", name, "\" (use a single value to fix it, e.g. ",
      if (name_cvs == "nu_q_cvs") "nu_q_cvs = list(c(3, 0.9))" else paste0(name_cvs, " = ", dots[[name]][1]), ").", call. = FALSE)
  }
	
  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_integerish(num_trees_cvs, lower = 1, any.missing = FALSE, min.len = 1)
  assert_int(dots$seed, null.ok = TRUE, .var.name = "seed")
  assert_numeric(k_cvs, lower = .Machine$double.eps, any.missing = FALSE, min.len = 1, null.ok = TRUE)
  assert_list(nu_q_cvs, null.ok = TRUE)
  assert_number(k_folds, lower = 2) # Inf: leave-one-out
  assert_integerish(folds_vec, null.ok = TRUE)
  assert_flag(use_xoshiro)
  assert_flag(verbose)
  loss_given = !missing(loss_function)
  assert_choice(loss_function, c("Brier", "Log", "misclassification", "RPS", REGRESSION_LOSSES))
  assert_int(num_chains, lower = 1, null.ok = TRUE)
  assert_flag(dispersed_starts)
  assert_count(thin, positive = TRUE)
  assert_choice(search, c("grid", "random", "halving", "bayesopt"))
  assert_count(search_budget, positive = TRUE, null.ok = TRUE)
  assert_number(cv_chain_share, upper = 1)
  assert_flag(share_models)
  if (cv_chain_share <= 0){
    stop("\"cv_chain_share\" must be above 0 and at most 1.", call. = FALSE)
  }
  if (search == "grid" && !is.null(search_budget)){
    stop("\"search_budget\" is for search = \"random\", \"halving\" or \"bayesopt\": a grid search tries every point of its grid.", call. = FALSE)
  }
  if (!is.null(dots$quantile)){
    stop("bartMachineCV does not support quantile models: compare settings with k_fold_cv(quantile = ...), which returns the check loss.", call. = FALSE)
  }
  #alpha is cross-validated over alpha_cvs, so it cannot also go to every model through ...
  alpha_resolved = resolve_alpha_cvs(alpha_cvs, alpha_cvs_given = !missing(alpha_cvs), dots = dots)
  alpha_cvs = alpha_resolved$alpha_cvs
  dots = alpha_resolved$dots
  #likewise num_cuts over num_cuts_cvs
  cuts_resolved = resolve_num_cuts_cvs(num_cuts_cvs, num_cuts_cvs_given = !missing(num_cuts_cvs), dots = dots)
  num_cuts_cvs = cuts_resolved$num_cuts_cvs
  dots = cuts_resolved$dots
  #num_cuts is shown (describe, cv_stats, cv_trials) only when it is cross-validated or set
  show_cuts = length(num_cuts_cvs) > 1 || !is.null(num_cuts_cvs[[1]])
  #sample_k, sparse and heteroskedastic are compared (and shown) only with both values; one value is the argument of bartMachine
  dots = resolve_flag_cvs("sample_k", sample_k_cvs, dots)
  dots = resolve_flag_cvs("sparse", sparse_cvs, dots)
  show_sample_k = length(sample_k_cvs) > 1
  show_sparse = length(sparse_cvs) > 1
  dots = resolve_flag_cvs("heteroskedastic", heteroskedastic_cvs, dots)
  show_heteroskedastic = length(heteroskedastic_cvs) > 1

	if ((is.null(X) && is.null(Xy)) || is.null(y) && is.null(Xy)){
		stop("Give the training data as X (a data frame) and y, or as a data frame Xy whose response is the column named \"y\".", call. = FALSE)
	} else if (!is.null(X) && !is.null(y) && !is.null(Xy)){
		stop("Give X and y, or Xy, not both.", call. = FALSE)	
	} else if (is.null(X) && is.null(y)){ #they specified Xy, so now just pull out X,y
		if (!inherits(Xy, "data.frame")){
			stop(paste("The training data Xy must be a data frame."), call. = FALSE)	
		}
		parts = split_Xy(Xy)
		y = parts$y
		X = parts$X
	}	
	if (!is.null(folds_vec) & !inherits(folds_vec, "integer")){
		stop("folds_vec must give the fold of each row: a vector of integers, one per row of X.", call. = FALSE)  
	}
	
	if (!is.numeric(y)){
		if (loss_given && loss_function %in% REGRESSION_LOSSES){
			stop("loss_function = \"", loss_function, "\" is for regression", if (loss_function == "log_density") ": the log loss (\"Log\") is its counterpart for a factor", ".",
				call. = FALSE)
		}
		if (show_heteroskedastic){
			stop("heteroskedastic_cvs is for regression: a factor has no noise whose variance could depend on the predictors.", call. = FALSE)
		}
	}
	is_ordinal = is.ordered(y) && nlevels(y) > 2
	if (is_ordinal && !loss_given){ #the Brier score of binary classification, for ordered levels
		loss_function = "RPS"
	}
	if (loss_function == "RPS" && !is_ordinal){
		stop("loss_function = \"RPS\" (the ranked probability score) is for ordered factors with three or more levels.", call. = FALSE)
	}
	#an unordered factor with more than two levels: a multiclass model, cross-validated in the engine (bart_package_multiclass.R)
	if (is.factor(y) && !is.ordered(y) && nlevels(y) > 2){
		return(build_bart_machine_cv_multiclass(X, y, dots, num_trees_cvs, k_cvs, nu_q_cvs, k_folds, folds_vec, verbose, loss_function,
			num_chains, dispersed_starts, thin, alpha_cvs, search, num_cuts_cvs, sample_k_cvs, sparse_cvs))
	}
	y_levels = levels(y)
	if (inherits(y, "numeric") || inherits(y, "integer")){ #if y is numeric, then it's a regression problem
		pred_type = "regression"
	} else if (is_ordinal){
		pred_type = "ordinal"
		if (identical(dots$ordinal_link, "cloglog")){ #its leaves have a gamma prior, which has no k
			if (length(k_cvs) > 1 || show_sample_k){
				stop("k has no effect with ordinal_link = \"cloglog\": leave k_cvs and sample_k_cvs out.", call. = FALSE)
			}
			k_cvs = if (is.null(k_cvs)) 2 else k_cvs
		}
	} else if (inherits(y, "factor") & length(y_levels) == 2){ #if y is a factor and and binary, then it's a classification problem
		pred_type = "classification"
	} else { #otherwise throw an error
		stop("bartMachineCV needs a numeric response or a factor with at least two levels.\n")
	}
	
	#every model finds its own k: sample_k = TRUE, or by default (NULL) for classification
	if (is.null(k_cvs) && !show_sample_k && (isTRUE(dots$sample_k) || (is.null(dots$sample_k) && pred_type == "classification"))){
		k_cvs = 2
	}
	if (pred_type != "regression"){
		if (!is.null(nu_q_cvs)){
			stop("For classification, \"nu_q_cvs\" must be set to NULL (the default).")
		}
		nu_q_cvs = list(c(3, 0.9)) #ensure we only do this once, the 3 and the 0.9 don't actually matter, they just need to be valid numbers for the hyperparameters
		if (is.null(k_cvs)){ #for classification, k below the default 2 often lowers the Brier score and larger k rarely helps
			k_cvs = c(0.5, 1, 2)
		}
	} else { #i.e. regression...
		#the RMSE sees the mean only, so it cannot tell whether the noise varies. The losses of classification mean nothing here and count as not given
		loss_function = if (loss_given && loss_function %in% REGRESSION_LOSSES) loss_function else if (show_heteroskedastic) "log_density" else "rmse"
		if (is.null(k_cvs)){
			k_cvs = c(2, 3, 5)
		}
		if (is.null(nu_q_cvs)){ #set it equal to a good default if user didn't specify
			nu_q_cvs = list(c(3, 0.9), c(3, 0.99), c(10, 0.75))
		}
	}
	
	if (k_folds == Inf){ #leave-one-out
		k_folds = nrow(X)
	}
	folds_vec = check_or_draw_folds(folds_vec, k_folds, nrow(X), dots$seed)

	#alpha is the outermost loop: a tie in the out-of-fold error goes to the earlier alpha in alpha_cvs
	grid = expand.grid(num_trees = num_trees_cvs, nu_q = seq_along(nu_q_cvs), k = k_cvs, alpha = alpha_cvs)
	grid$nu = vapply(nu_q_cvs, `[`, 0, 1)[grid$nu_q]
	grid$q = vapply(nu_q_cvs, `[`, 0, 2)[grid$nu_q]
	describe = function(g, what){ #names alpha only when it is cross-validated
		paste0("  bartMachine CV ", what, ": k: ", grid$k[g], if (pred_type == "regression") paste0(" nu, q: ", grid$nu[g], ", ", grid$q[g]), " m: ",
			grid$num_trees[g], if (length(alpha_cvs) > 1) paste0(" alpha: ", grid$alpha[g]),
			if (show_cuts) paste0(" num_cuts: ", if (is.na(grid$num_cuts[g])) "none" else grid$num_cuts[g]),
			if (show_sample_k) paste0(" sample_k: ", grid$sample_k[g]), if (show_sparse) paste0(" sparse: ", grid$sparse[g]),
			if (show_heteroskedastic) paste0(" heteroskedastic: ", grid$heteroskedastic[g]), " \n")
	}
	more_args = c(list(use_xoshiro = use_xoshiro, num_chains = num_chains, dispersed_starts = dispersed_starts, thin = thin), dots)
	#num_cuts, sparse, sample_k and heteroskedastic are settings of the whole model, not of a grid point, so the grid or the search is run once per variant, a
	#combination of their values, with the same folds and seed. num_cuts is the outermost loop, then sparse, sample_k and heteroskedastic: a tie in the
	#out-of-fold error goes to the earlier value. A NULL is not passed on. Where k is drawn it is only the start, so that one k is tried; a variance forest takes
	#the place of sigma^2 and its prior, so that one pair of nu and q is tried, the first
	grid_of = function(sample_k, heteroskedastic){
		if (isTRUE(sample_k)){
			grid$k = 2
		}
		if (isTRUE(heteroskedastic)){
			grid$nu_q = 1L
			grid$nu = nu_q_cvs[[1]][1]
			grid$q = nu_q_cvs[[1]][2]
		}
		if (isTRUE(sample_k) || isTRUE(heteroskedastic)) unique(grid) else grid
	}
	variants = list()
	for (cuts in num_cuts_cvs){
		for (sparse in if (show_sparse) sparse_cvs else list(NULL)){
			for (sample_k in if (show_sample_k) sample_k_cvs else list(NULL)){
				for (heteroskedastic in if (show_heteroskedastic) heteroskedastic_cvs else list(NULL)){
					#the prior of the variance forest is not for models without one
					given = if (show_heteroskedastic && !heteroskedastic) more_args[setdiff(names(more_args), "variance_prior_sd")] else more_args
					variants[[length(variants) + 1]] = list(args = c(given, list(num_cuts = cuts)[!is.null(cuts)], list(sparse = sparse)[!is.null(sparse)],
							list(sample_k = sample_k)[!is.null(sample_k)], list(heteroskedastic = heteroskedastic)[!is.null(heteroskedastic)]),
						grid = grid_of(sample_k, if (show_heteroskedastic) heteroskedastic else dots$heteroskedastic),
						shown = data.frame(num_cuts = if (is.null(cuts)) NA_integer_ else as.integer(cuts), sample_k = isTRUE(sample_k), sparse = isTRUE(sparse),
							heteroskedastic = isTRUE(heteroskedastic), variant = length(variants) + 1L))
				}
			}
		}
	}
	with_variant = function(d, v) cbind(d, v$shown[rep(1, nrow(d)), ], row.names = NULL)
	trials = NULL
	if (search != "grid"){ #the values given are the ends of the ranges, and the grid that they would make is the default budget
		budget_of = function(v) if (is.null(search_budget)) nrow(v$grid) else as.integer(search_budget)
		if (verbose){
			budgets = unique(vapply(variants, budget_of, 0L))
			compared = c("num_cuts", "sample_k", "sparse", "heteroskedastic")[c(length(num_cuts_cvs) > 1, show_sample_k, show_sparse, show_heteroskedastic)]
			cat(paste0("  bartMachine CV searches (", search, ") with the work of ", paste(budgets, collapse = " or "), " settings",
				if (length(variants) > 1) paste0(" for each of the ", length(variants), if (length(compared) == 1) " values of " else " combinations of ",
					paste(compared, collapse = ", ")), "\n"))
		}
		trials = do.call(rbind, lapply(variants, function(v){
			with_variant(if (pred_type == "ordinal") search_ordinal_hyperparameters(X, y, folds_vec, v$grid, search, budget_of(v), loss_function, v$args,
				verbose, cv_chain_share) else search_hyperparameters(X, y, folds_vec, v$grid, search, budget_of(v),
				loss_function, v$args, verbose, cv_chain_share, share_models), v)
		}))
		#every setting once, with the error from its longest chains
		grid = trials[order(-trials$share, trials$round), ]
		grid = grid[!duplicated(grid[, c("k", "nu", "q", "num_trees", "alpha", "variant")]), ]
		oos_errors = grid$oos_error
		trials = trials[, setdiff(names(trials), c("variant", "num_cuts"[!show_cuts], "sample_k"[!show_sample_k], "sparse"[!show_sparse],
			"heteroskedastic"[!show_heteroskedastic]))]
	} else {
		grid = do.call(rbind, lapply(variants, function(v) with_variant(v$grid, v)))
		if (verbose){
			cat(paste0(vapply(seq_len(nrow(grid)), describe, "", what = "try"), collapse = ""))
		}
		#out-of-fold error: the chosen loss_function; for "log_density", which is better the larger it is, its negative
		density = loss_function == "log_density"
		oos_errors = unlist(lapply(variants, function(v){
			if (pred_type == "ordinal"){
				cv = cross_validate_ordinal_grid(X, y, folds_vec, v$grid, v$args, verbose, cv_chain_share)
				return(vapply(seq_len(nrow(v$grid)), function(g) ordinal_errors(y, y_levels, cv$probabilities[, , g])[[loss_function]], 0))
			}
			cv = cross_validate_grid(X, y, folds_vec, v$grid, v$args, verbose, cv_chain_share, share_models, density)
			vapply(seq_len(nrow(v$grid)), function(g){
				if (density){
					return(-bart_log_score_cpp(cv$ln_density[, g])[["mean"]])
				}
				results = out_of_fold_results(cv$template, y, cv$y_hat[, g], folds_vec)
				if (pred_type == "regression"){
					results$rmse
				} else {
					switch(loss_function, Brier = results$brier_score, Log = results$log_loss, misclassification = results$misclassification_error)
				}
			}, 0)
		}))
	}
	if (verbose){
		cat("\n")
	}
	#only settings whose chains had their full length can win
	full_length = if (is.null(trials)) rep(TRUE, nrow(grid)) else grid$share == 1
	best = which.min(ifelse(full_length, oos_errors, NA))
	if (length(best) == 0){
		stop("The out-of-fold error is not defined for any of the hyperparameters tried.", call. = FALSE)
	}
	if (verbose){
		cat(describe(best, "win"))
	}
	#now that we've found the best settings, return that bart machine
	bart_machine_cv = build_chosen_model(c(list(X, y, num_trees = grid$num_trees[best], k = grid$k[best], nu = grid$nu[best],
			q = grid$q[best], alpha = grid$alpha[best], verbose = verbose), variants[[grid$variant[best]]]$args))

	#give the user some cv_stats ordered by the best (ie lowest) out-of-fold error; alpha is the last column so that the columns before it keep
	#their positions from before alpha_cvs existed. The negated log density can be of any sign, so the percentage is that of its exponential, which is on the scale
	#of y as the RMSE is: how much larger the density of a held-out response is, as a geometric mean, with the best settings
	percent_diff = if (loss_function == "log_density") (bart_exp_cpp(oos_errors - oos_errors[best]) - 1) * 100 else
		(oos_errors - oos_errors[best]) / oos_errors[best] * 100
	cv_stats = cbind(k = grid$k, nu = grid$nu, q = grid$q, num_trees = grid$num_trees, oos_error = oos_errors,
		"% diff with lowest" = percent_diff, alpha = grid$alpha)
	if (show_cuts){ #after alpha, for the same reason; NA: the nodes' distinct values
		cv_stats = cbind(cv_stats, num_cuts = grid$num_cuts)
	}
	if (show_sample_k){ #1: k is drawn, and the column k is where it starts
		cv_stats = cbind(cv_stats, sample_k = grid$sample_k)
	}
	if (show_sparse){
		cv_stats = cbind(cv_stats, sparse = grid$sparse)
	}
	if (show_heteroskedastic){ #1: nu and q are those of the model, on which they have no effect
		cv_stats = cbind(cv_stats, heteroskedastic = grid$heteroskedastic)
	}
	bart_machine_cv$cv_stats = cv_stats[order(!full_length, oos_errors), , drop = FALSE] #drop = FALSE keeps a one-row grid a matrix
	bart_machine_cv$cv_trials = trials #NULL for a grid, so not there
	bart_machine_cv$cv_loss_function = loss_function
	bart_machine_cv$folds = folds_vec
	bart_machine_cv
}

##private: the arguments passed on with sample_k, sparse or heteroskedastic (name) in them if its _cvs argument has one value. Nothing changes if that is NULL, and
##it is an error to give both arguments
resolve_flag_cvs = function(name, values, dots){
	if (is.null(values)){
		return(dots)
	}
	name_cvs = paste0(name, "_cvs")
	assert_logical(values, any.missing = FALSE, min.len = 1, max.len = 2, unique = TRUE, .var.name = name_cvs)
	if (!is.null(dots[[name]])){
		stop("Give \"", name_cvs, "\" or \"", name, "\", not both: bartMachineCV cross-validates ", name, " over ", name_cvs, ".", call. = FALSE)
	}
	if (length(values) == 1){
		dots[[name]] = values
	}
	dots
}

##private: the num_cuts values build_bart_machine_cv cross-validates over, as a list whose NULL means the nodes' distinct values.
##num_cuts given through ... is used as the one-value list when num_cuts_cvs is not given (or NULL), and it is an error to give
##both. Returns the list and the other arguments without num_cuts.
resolve_num_cuts_cvs = function(num_cuts_cvs, num_cuts_cvs_given, dots){
	num_cuts_cvs_given = num_cuts_cvs_given && !is.null(num_cuts_cvs)
	if ("num_cuts" %in% names(dots)){
		if (num_cuts_cvs_given){
			stop("Give \"num_cuts_cvs\" or \"num_cuts\", not both: bartMachineCV cross-validates num_cuts over num_cuts_cvs (use a single value, e.g. num_cuts_cvs = list(",
				if (is.null(dots$num_cuts)) "NULL" else dots$num_cuts, "), to fix it).", call. = FALSE)
		}
		#build_bart_machine validates this num_cuts as it did before num_cuts_cvs existed
		num_cuts_cvs = list(dots$num_cuts)
		dots$num_cuts = NULL
		return(list(num_cuts_cvs = num_cuts_cvs, dots = dots))
	}
	if (is.null(num_cuts_cvs)){
		num_cuts_cvs = list(NULL)
	}
	if (is.numeric(num_cuts_cvs)){ #e.g. c(50, 100): no NULL among them
		num_cuts_cvs = as.list(num_cuts_cvs)
	}
	assert_list(num_cuts_cvs, min.len = 1, .var.name = "num_cuts_cvs")
	for (cuts in num_cuts_cvs){
		assert_int(cuts, lower = 1, upper = 1e6, null.ok = TRUE, .var.name = "each element of num_cuts_cvs")
	}
	keys = vapply(num_cuts_cvs, function(cuts) if (is.null(cuts)) "NULL" else as.character(as.integer(cuts)), "")
	if (anyDuplicated(keys)){
		stop("num_cuts_cvs must not contain a value twice.", call. = FALSE)
	}
	list(num_cuts_cvs = lapply(num_cuts_cvs, function(cuts) if (is.null(cuts)) NULL else as.integer(cuts)), dots = dots)
}

##private: the alpha values build_bart_machine_cv cross-validates over. alpha given through ... (as before alpha_cvs
##existed) is used as the one-value grid when alpha_cvs is not given (or NULL), and it is an error to give both.
##Returns the grid and the other arguments without alpha.
resolve_alpha_cvs = function(alpha_cvs, alpha_cvs_given, dots){
	alpha_cvs_given = alpha_cvs_given && !is.null(alpha_cvs)
	if ("alpha" %in% names(dots)){
		if (alpha_cvs_given){
			stop("Give \"alpha_cvs\" or \"alpha\", not both: bartMachineCV cross-validates alpha over alpha_cvs (use a single value, e.g. alpha_cvs = ", dots$alpha, ", to fix it).", call. = FALSE)
		}
		#build_bart_machine validates this alpha as it did before alpha_cvs existed
		assert_number(dots$alpha, lower = 0, upper = 1, .var.name = "alpha")
		alpha_cvs = dots$alpha
		dots$alpha = NULL
		return(list(alpha_cvs = alpha_cvs, dots = dots))
	}
	if (is.null(alpha_cvs)){
		alpha_cvs = 0.95
	}
	assert_numeric(alpha_cvs, lower = 0, upper = 1, any.missing = FALSE, min.len = 1, .var.name = "alpha_cvs")
	if (any(alpha_cvs <= 0 | alpha_cvs >= 1)){
		stop("alpha_cvs must be numbers strictly between 0 and 1.", call. = FALSE)
	}
	list(alpha_cvs = alpha_cvs, dots = dots)
}

##private: names of arguments before 2.1.0 and what they are called now. They are accepted with a warning until version 4.0.0, where they become
##errors: remove this table, and accept_old_names' use of it, then.
RENAMED_ARGUMENTS = c(
	num_iterations_after_burn_in = "num_samples", use_missing_data_dummies_as_covars = "missing_indicators",
	impute_missingness_with_x_j_bar_for_lm = "impute_for_lm", num_tree_cvs = "num_trees_cvs",
	Xtest = "new_data", ytest = "new_y", ci_conf = "conf_level", pi_conf = "conf_level", interval_confidence_level = "conf_level",
	plot_CI = "conf_level", num_samples_per_data_point = "num_draws_per_row",
	num_replicates_for_avg = "num_replicates", num_reps_for_avg = "num_replicates", num_permutation_samples = "num_permutations",
	num_permute_samples = "num_permutations", num_trees_bottleneck = "num_trees", num_trees_for_permute = "num_trees",
	num_trees_pred_cv = "num_trees_final", tree_list = "num_trees", holdout_pctg = "holdout_share"
)

##private: called first by the exported functions, with their "..." as a list. An old name of one of the function's arguments sets that argument, with
##a warning once per session. Anything else in "..." is an error, as it would be without "...", unless pass_on says that the
##function hands it to another one: then it is returned. also: further old names that the function deals with itself (returned too).
accept_old_names = function(dots, pass_on = FALSE, also = NULL){
	caller = parent.frame()
	arguments = names(formals(sys.function(sys.parent())))
	given = names(dots)
	if (length(dots) > 0 && (is.null(given) || any(given == ""))){
		stop("An argument is given by its position only. Write its name, e.g. k_folds = 10.", call. = FALSE)
	}
	left = list()
	names(dots) = given = complete_old_names(given, arguments, pass_on)
	for (old in given){
		new = unname(RENAMED_ARGUMENTS[old])
		if (!is.na(new) && new %in% arguments){
			if (!eval(call("missing", as.name(new)), caller)){
				stop("Give \"", new, "\" or its old name \"", old, "\", not both.", call. = FALSE)
			}
			warn_old_name(old, paste0("use \"", new, "\""))
			assign(new, dots[[old]], caller)
		} else if (old %in% also){
			warn_old_name(old, "use \"conf_level\"")
			left[old] = dots[old]
		} else if (pass_on){
			left[old] = dots[old]
		} else {
			stop("unused argument (", old, ")", call. = FALSE)
		}
	}
	left
}

##private: R completed abbreviated names, so num_iter was num_iterations_after_burn_in (MachineShop calls it that). Completes the names that begin
##exactly one old name of the function's arguments; not those that are for another function
complete_old_names = function(given, arguments, pass_on){
	if (pass_on || length(given) == 0){
		return(given)
	}
	old_names = names(RENAMED_ARGUMENTS)[RENAMED_ARGUMENTS %in% arguments]
	full = old_names[pmatch(given, old_names, duplicates.ok = TRUE)]
	ifelse(is.na(full), given, full)
}

warn_old_name = function(old, advice){
	warned = get0("WARNED_OLD_NAMES", envir = bartMachine_globals, inherits = FALSE)
	if (!old %in% warned){
		assign("WARNED_OLD_NAMES", c(warned, old), bartMachine_globals)
		warning("The argument \"", old, "\" was renamed in bartMachine 2.1.0 and will be an error in 4.0.0: ", advice,
			". This warning is shown once per session.", call. = FALSE)
	}
}

##private: the arguments and options of 1.x that only meant something to the Java engine, with their defaults. They are still
##accepted (for this release) and ignored; setting one to another value warns, once per session for each. Not listed:
##flush_indices_to_save_RAM and serialize are accepted without a warning, as every model now does what they asked for, and
##mem_cache_for_speed still works.
IGNORED_SETTINGS = list(
	use_xoshiro = list(default = FALSE, reason = "the C++ engine has a single random number generator"),
	debug_log = list(default = FALSE, reason = "the C++ engine writes no log file"),
	bartMachine.use_gpu = list(default = TRUE, option = TRUE,
		reason = "a GPU is asked for with set_bart_machine_gpu()")
)

##private: warns, once per session for each setting, when one of IGNORED_SETTINGS is set to a value other than its
##default. "args" is a named list of arguments (other names are ignored); the options in the list are read with getOption.
warn_ignored_settings = function(args){
	warned = get0("WARNED_IGNORED_SETTINGS", envir = bartMachine_globals, inherits = FALSE, ifnotfound = character(0))
	newly_warned = character(0)
	for (setting in names(IGNORED_SETTINGS)){
		spec = IGNORED_SETTINGS[[setting]]
		value = if (isTRUE(spec$option)) getOption(setting) else args[[setting]]
		if (is.null(value) || identical(value, spec$default) || setting %in% warned){
			next
		}
		newly_warned = c(newly_warned, setting)
		described = if (isTRUE(spec$option)) paste0("The option \"", setting, "\"") else paste0("\"", setting, " = ", deparse(value), "\"")
		warning(described, " is ignored by bartMachine >= 2.0, as ", spec$reason, ". This warning is shown once per session.", call. = FALSE)
	}
	if (length(newly_warned) > 0){
		assign("WARNED_IGNORED_SETTINGS", c(warned, newly_warned), envir = bartMachine_globals)
	}
	invisible(newly_warned)
}
