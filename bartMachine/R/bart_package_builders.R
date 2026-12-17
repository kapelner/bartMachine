BART_MAX_MEM_MB_DEFAULT = 1100 #1.1GB is the most a 32bit machine can give without throwing an error or crashing
BART_NUM_CORES_DEFAULT = 1 #Stay conservative as a default

#' @rdname bartMachine
#' @export
##build a BART model
build_bart_machine = function(X = NULL, y = NULL, Xy = NULL, 
		num_trees = 50, #found many times to not get better after this value... so let it be the default, it's faster too 
		num_burn_in = 250, 
		num_iterations_after_burn_in = 1000, 
		alpha = 0.95,
		beta = 2,
		k = 2,
		q = 0.9,
		nu = 3.0,
		prob_rule_class = 0.5,
		mh_prob_steps = c(2.5, 2.5, 4) / 9, #only the first two matter
		debug_log = FALSE,
		run_in_sample = TRUE,
		s_sq_y = "mse", # "mse" or "var"
		sig_sq_est = NULL, #you can pass this in to speed things up if you have an idea about what you want to use a priori
		print_tree_illustrations = FALSE, #POWER USERS ONLY
		cov_prior_vec = NULL,
		interaction_constraints = NULL,
		use_missing_data = FALSE,
		covariates_to_permute = NULL, #PRIVATE
		num_rand_samps_in_library = 10000, #DEPRECATED in 1.4.5 and ignored (the draws are made directly in Java); removed in bartMachine >= 2.0
		use_missing_data_dummies_as_covars = FALSE,
		replace_missing_data_with_x_j_bar = FALSE,
		impute_missingness_with_rf_impute = FALSE,
		impute_missingness_with_x_j_bar_for_lm = TRUE,
		mem_cache_for_speed = TRUE,
		flush_indices_to_save_RAM = TRUE,
		serialize = FALSE,
		seed = NULL,
		use_xoshiro = FALSE,
		verbose = TRUE,
		num_chains = NULL,
		dispersed_starts = FALSE,
		thin = 1L,
		num_cuts = NULL){

  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_int(num_trees, lower = 1)
  assert_int(num_burn_in, lower = 0)
  assert_int(num_iterations_after_burn_in, lower = 1)
  assert_number(alpha, lower = 0, upper = 1)
  assert_number(beta, lower = 0)
  assert_number(k, lower = .Machine$double.eps)
  assert_number(q, lower = .Machine$double.eps, upper = 1 - .Machine$double.eps)
  assert_number(nu, lower = .Machine$double.eps)
  assert_number(prob_rule_class, lower = 0, upper = 1)
  assert_numeric(mh_prob_steps, len = 3, lower = .Machine$double.eps)
  assert_flag(debug_log)
  assert_flag(run_in_sample)
  assert_choice(s_sq_y, c("mse", "var"))
  assert_number(sig_sq_est, lower = .Machine$double.eps, null.ok = TRUE)
  assert_flag(print_tree_illustrations)
  assert_numeric(cov_prior_vec, lower = .Machine$double.eps, null.ok = TRUE)
  assert_list(interaction_constraints, null.ok = TRUE)
  assert_flag(use_missing_data)
  if (!missing(num_rand_samps_in_library)){
    warn_num_rand_samps_in_library_deprecated()
  }
  assert_flag(use_missing_data_dummies_as_covars)
  assert_flag(replace_missing_data_with_x_j_bar)
  assert_flag(impute_missingness_with_rf_impute)
  assert_flag(impute_missingness_with_x_j_bar_for_lm)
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
  #settings that bartMachine >= 2.0 ignores: a warning once per session (not for the models the package builds internally)
  warn_settings_ignored_from_2_0_0(list(use_xoshiro = use_xoshiro,
    replace_missing_data_with_x_j_bar = replace_missing_data_with_x_j_bar,
    impute_missingness_with_rf_impute = impute_missingness_with_rf_impute))

	if (verbose){
		cat("bartMachine initializing with", num_trees, "trees...\n")	
	}	
	t0 = Sys.time()
	
	if (use_missing_data_dummies_as_covars && replace_missing_data_with_x_j_bar){
		stop("You cannot impute by averages and use missing data as dummies simultaneously.")
	}
	
	if ((is.null(X) && is.null(Xy)) || is.null(y) && is.null(Xy)){
		stop("You need to give bartMachine a training set either by specifying X and y or by specifying a matrix Xy which contains the response named \"y.\"\n")
	} else if (!is.null(X) && !is.null(y) && !is.null(Xy)){
		stop("You cannot specify both X,y and Xy simultaneously.")		
	} else if (is.null(X) && is.null(y)){ #they specified Xy, so now just pull out X,y
		#first ensure it's a dataframe
		if (!inherits(Xy, "data.frame")){
			stop(paste("The training data Xy must be a data frame."), call. = FALSE)	
		}
		y = Xy[, ncol(Xy)]
		for (cov in 1 : (ncol(Xy) - 1)){
			if (colnames(Xy)[cov] == ""){
				colnames(Xy)[cov] = paste("V", cov, sep = "")
			}
		}
		X = as.data.frame(Xy[, 1 : (ncol(Xy) - 1)])
		colnames(X) = colnames(Xy)[1 : (ncol(Xy) - 1)]
	}
	
	#make sure it's a data frame
	if (!inherits(X, "data.frame")){
		stop(paste("The training data X must be a data frame."), call. = FALSE)	
	}
	if (verbose){
		cat("bartMachine vars checked...\n")
	}	
	#we are about to construct a bartMachine object. Previous bartMachine objects that are no longer in use keep
	#their (large) Java objects alive until R garbage collects their handles, and R's garbage collector does not
	#"see" the size of Java objects, so e.g. building models in a loop can run Java out of memory. Thus we let R
	#garbage collect here -- but only when the Java heap is filling up, as a full R gc() costs a noticeable fraction
	#of a small fit. Delete at your own risk!
	free_unused_java_objects_if_heap_filling()

	#now take care of classification or regression
	y_levels = levels(y)
	if (inherits(y, "numeric") || inherits(y, "integer")){ #if y is numeric, then it's a regression problem
		if (inherits(y, "integer")){
			if (verbose){
				cat("Warning: The response y is integer, bartMachine will run regression.\n")
			}
		}
		#java expects doubles, not ints, so we need to cast this now to avoid errors later
		if (inherits(y, "integer")){
			y = as.numeric(y)
		}		
		java_bart_machine = .jnew("bartMachine.bartMachineRegressionMultThread")
		y_remaining = y
		pred_type = "regression"
	} else if (inherits(y, "factor") & length(y_levels) == 2){ #if y is a factor and binary
		#convenience for users that use 0/1 variables to ensure positive category is first as a level and a label (i.e. the naive expectation)
		if (all(sort(levels(factor(y))) == c("0", "1"))){
			y = factor(y, levels = c(1, 0), labels = c(1, 0))
			y_levels = levels(y)
		}		
		java_bart_machine = .jnew("bartMachine.bartMachineClassificationMultThread")
		y_remaining = ifelse(y == y_levels[1], 1, 0)
		pred_type = "classification"
	} else { #otherwise throw an error
		stop("Your response must be either numeric, an integer or a factor with two levels.\n")
	}
	
	num_gibbs = num_burn_in + num_iterations_after_burn_in
	
	if (ncol(X) == 0){
		stop("Your data matrix must have at least one attribute.")
	}
	if (nrow(X) == 0){
		stop("Your data matrix must have at least one observation.")
	}
	if (length(y) != nrow(X)){
		stop("The number of responses must be equal to the number of observations in the training data.")
	}
	if (verbose){
		cat("bartMachine java init...\n")
	}
	
	#if no column names, make up names
	if (is.null(colnames(X))){
		colnames(X) = paste("V", seq(from = 1, to = ncol(X), by = 1), sep = "")
	}
	
	if (any(mh_prob_steps < 0)){
		stop("The grow, prune, change ratio parameter vector must all be greater than 0.")
	}
	
	#now we should regenerate the factors for the factor columns
	predictors_which_are_factors = names(which(sapply(X, is.factor)))
	for (predictor in predictors_which_are_factors){
		X[, predictor] = factor(X[, predictor])
	}
	if (verbose){
		cat("bartMachine factors created...\n")
	}
	
	if (sum(is.na(y_remaining)) > 0){
		stop("You cannot have any missing data in your response vector.")
	}
	
	rf_imputations_for_missing = NULL
	if (impute_missingness_with_rf_impute){
		if (nrow(na.omit(X)) == nrow(X)){ #for the cases where it doesn't impute
			warning("No missing entries in the training data to impute.")
			rf_imputations_for_missing = X
		} else {
			#just use cols that HAVE missing data
			predictor_colnums_with_missingness = names(which(colSums(is.na(X)) > 0))
			
			rf_imputations_for_missing = randomForest::rfImpute(X, y)
			rf_imputations_for_missing = rf_imputations_for_missing[, 2 : ncol(rf_imputations_for_missing), drop = FALSE]
			rf_imputations_for_missing = rf_imputations_for_missing[, predictor_colnums_with_missingness, drop = FALSE]
		}
		colnames(rf_imputations_for_missing) = paste(colnames(rf_imputations_for_missing), "_imp", sep = "")
		if (verbose){
			cat("bartMachine after rf imputations...\n")
		}	
	}
	
	#if we're not using missing data, go on and get rid of it
	if (!use_missing_data && !replace_missing_data_with_x_j_bar){
		rows_before = nrow(X)
		X = na.omit(X)
		rows_after = nrow(X)
		if (rows_before - rows_after > 0){
			stop("You have ", rows_before - rows_after, " observations with missing data. \nYou must either omit your missing data using \"na.omit()\" or turn on the\n\"use_missing_data\" or \"replace_missing_data_with_x_j_bar\" feature in order to use bartMachine.\n")
		}
	} else if (replace_missing_data_with_x_j_bar){
		X = imputeMatrixByXbarjContinuousOrModalForBinary(X, X)
		if (verbose){
			cat("Imputed missing data using attribute averages.\n")
		}
	}
	if (verbose){
		cat("bartMachine before preprocess...\n")
	}
	
	pre_process_obj = pre_process_training_data(X, use_missing_data_dummies_as_covars, rf_imputations_for_missing)
	model_matrix_training_data = cbind(pre_process_obj$data, y_remaining)
	p = ncol(model_matrix_training_data) - 1 # we subtract one because we tacked on the response as the last column
	factor_lengths = pre_process_obj$factor_lengths
	if (verbose){
		cat("bartMachine after preprocess...", p, "total features...\n")
	}
	#now create a default cov_prior_vec that factors in the levels of the factors
	null_cov_prior_vec = is.null(cov_prior_vec)
	if (null_cov_prior_vec && length(factor_lengths) > 0){
		#begin with the uniform
		cov_prior_vec = rep(1, p)
		j_factor_begin = p - sum(factor_lengths) + 1
		for (l in 1 : length(factor_lengths)){
			factor_length = factor_lengths[l]
			cov_prior_vec[j_factor_begin : (j_factor_begin + factor_length - 1)] = 1 / factor_length
			j_factor_begin = j_factor_begin + factor_length
		}
	}	
	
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
					if (var %% 1 != 0 || var < 1 || var > p){
						stop(paste("Element", var, "in interaction_constraints vector number", a, "is numeric but not one of 1, ...,", p, "where", p, "is the number of columns in X."))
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

	#this is a private parameter ONLY called by cov_importance_test
	if (!is.null(covariates_to_permute)){
		#first check if these covariates are even in the matrix to begin with
		for (cov in covariates_to_permute){
			if (!(cov %in% colnames(model_matrix_training_data)) && inherits(cov, "character")){
				stop("Covariate \"", cov, "\" not found in design matrix.")
			}
		}
		permuted_order = sample(1 : nrow(model_matrix_training_data), nrow(model_matrix_training_data))
		model_matrix_training_data[, covariates_to_permute] = model_matrix_training_data[permuted_order, covariates_to_permute]
	}
	
	#now set whether we want the program to log to a file
	if (debug_log & verbose){
		cat("warning: printing out the log file will slow down the runtime significantly.\n")
		.jcall(java_bart_machine, "V", "writeStdOutToLogFile")
	}
	#set whether we want there to be tree illustrations
	if (print_tree_illustrations){
		if (verbose){
			cat("warning: printing tree illustrations is excruciatingly slow.\n")
		}
		.jcall(java_bart_machine, "V", "printTreeIllustations")
	}
	
	#set the std deviation of y to use
	if (ncol(model_matrix_training_data) - 1 >= nrow(model_matrix_training_data)){
		if (verbose){
			cat("warning: cannot use MSE of linear model for s_sq_y if p > n. bartMachine will use sample var(y) instead.\n")
		}
		s_sq_y = "var"
		
	}
	
  	##estimate sigma^2 to be given to the BART model
	sig_sq_est_given = !is.null(sig_sq_est)
	if (pred_type == "regression"){
		#the estimate on the scale of the transformed response; a sig_sq_est the user passes is on the scale of y
		#(as the sig_sq_est of a model is), so it is transformed with this y's range
		sample_var_y_obj = estimate_sample_var_y(model_matrix_training_data[, 1 : (ncol(model_matrix_training_data) - 1), drop = FALSE],
				y, s_sq_y, sig_sq_est, impute_missingness_with_x_j_bar_for_lm)
		.jcall(java_bart_machine, "V", "setSampleVarY", sample_var_y_obj$sample_var_y)
		sig_sq_est = sample_var_y_obj$sig_sq_est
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

	#build bart to spec with what the user wants
	.jcall(java_bart_machine, "V", "setNumCores", as.integer(num_cores)) #this must be set FIRST!!!
	if (!chains_follow_cores){
		.jcall(java_bart_machine, "V", "setNumChains", as.integer(num_chains)) #this must be set right after the number of cores
	}
	.jcall(java_bart_machine, "V", "setNumTrees", as.integer(num_trees))
	.jcall(java_bart_machine, "V", "setNumGibbsBurnIn", as.integer(num_burn_in))
	.jcall(java_bart_machine, "V", "setNumGibbsTotalIterations", as.integer(num_gibbs))
	.jcall(java_bart_machine, "V", "setAlpha", alpha)
	.jcall(java_bart_machine, "V", "setBeta", beta)
	.jcall(java_bart_machine, "V", "setK", k)
	.jcall(java_bart_machine, "V", "setQ", q)
	.jcall(java_bart_machine, "V", "setNU", nu)
	mh_prob_steps = mh_prob_steps / sum(mh_prob_steps) #make sure it's a prob vec
	.jcall(java_bart_machine, "V", "setProbGrow", mh_prob_steps[1])
	.jcall(java_bart_machine, "V", "setProbPrune", mh_prob_steps[2])
	.jcall(java_bart_machine, "V", "setVerbose", verbose)
	.jcall(java_bart_machine, "V", "setMemCacheForSpeed", mem_cache_for_speed)
	.jcall(java_bart_machine, "V", "setFlushIndicesToSaveRAM", flush_indices_to_save_RAM)
	.jcall(java_bart_machine, "V", "setUseXoshiro", use_xoshiro)
	.jcall(java_bart_machine, "V", "setUseGpu", isTRUE(getOption("bartMachine.use_gpu", TRUE)))
	if (dispersed_starts){
		#each chain starts from trees drawn from the tree prior (by default from stumps)
		.jcall(java_bart_machine, "V", "setDispersedStarts", TRUE)
	}
	if (thin != 1){
		#each chain keeps only the last of every thin sweeps after burn-in (set after the numbers of chains and iterations)
		.jcall(java_bart_machine, "V", "setThin", as.integer(thin))
	}
	if (!is.null(num_cuts)){
		#split values drawn from a uniform grid of num_cuts cuts over each predictor's range (by default the node's distinct values)
		.jcall(java_bart_machine, "V", "setNumCuts", as.integer(num_cuts))
	}
	
#	cat("seed", seed, "\n")
	if (!is.null(seed)){
		#set the seed in Java
		.jcall(java_bart_machine, "V", "setSeed", as.integer(seed))
	}
	
	if (length(cov_prior_vec) != 0){
		#put in checks here for user to make sure the covariate prior vec is the correct length
		offset = length(cov_prior_vec) - (ncol(model_matrix_training_data) - 1) 
		if (offset < 0){
			warning(paste("covariate prior vector length =", length(cov_prior_vec), "has to be equal to p =", ncol(model_matrix_training_data) - 1, "(the vector was lengthened with 1's)"))
			cov_prior_vec = c(cov_prior_vec, rep(1, -offset))
		}
		if (length(cov_prior_vec) != ncol(model_matrix_training_data) - 1){
			warning(paste("covariate prior vector length =", length(cov_prior_vec), "has to be equal to p =", ncol(model_matrix_training_data) - 1, "(the vector was shortened)"))
			cov_prior_vec = cov_prior_vec[1 : (ncol(model_matrix_training_data) - 1)]		
		}		
		if (sum(cov_prior_vec > 0) != ncol(model_matrix_training_data) - 1){
			stop("covariate prior vector has to have all its elements be positive", call. = FALSE)
			return(TRUE)
		}
		.jcall(java_bart_machine, "V", "setCovSplitPrior", .jarray(as.numeric(cov_prior_vec)))
	}
	
	if (!is.null(interaction_constraints)){
		.jcall(java_bart_machine, "V", "intializeInteractionConstraints", length(interaction_constraints))
		for (interaction_constraint_vector in interaction_constraints){
			for (b in 1 : length(interaction_constraint_vector)){
				.jcall(java_bart_machine, "V", "addInteractionConstraint",
						as.integer(interaction_constraint_vector[b]),
						.jarray(as.integer(interaction_constraint_vector[-b])))
			}
		}
	}
	
	#now load the training data into BART: the whole matrix (response in the last column) is sent at once as 
	#exact doubles in column-major order so Java trains on exactly the values prediction later sees (NA / NaN are missing)
	.jcall(java_bart_machine, "V", "setTrainingData", as.double(model_matrix_training_data), 
			as.integer(nrow(model_matrix_training_data)), as.integer(ncol(model_matrix_training_data)))
	if (verbose){
		cat("bartMachine training data finalized...\n")
	}
	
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
		if (use_missing_data_dummies_as_covars){
			cat("Missingness used as covariates. ")
		}
		if (impute_missingness_with_rf_impute){
			cat("Missing values imputed via rfImpute. ")
		}
		cat("\n")
	}
	#if the user wants in-sample statistics, have Java average the in-sample predictions during the Gibbs sampling
	#so the forest need not be evaluated on the training data again afterwards
	#a model built by build_bart_machine_without_gibbs_sampling (for k_fold_cv) is set up as usual but not sampled
	gibbs_sample = !isTRUE(get0("SKIP_GIBBS_SAMPLING", envir = bartMachine_globals, inherits = FALSE))
	run_in_sample = run_in_sample && gibbs_sample
	if (run_in_sample){
		.jcall(java_bart_machine, "V", "setComputeInSamplePosteriorMean", TRUE)
	}
	if (gibbs_sample){
		bart_java_call(.jcall(java_bart_machine, "V", "Build"), "building the model")
	}
	
	#now once it's done, let's extract things that are related to diagnosing the build of the BART model
	
	bart_machine = list(java_bart_machine = java_bart_machine,
			training_data_features = colnames(model_matrix_training_data)[1 : ifelse(use_missing_data && use_missing_data_dummies_as_covars, (p / 2), p)],
			training_data_features_with_missing_features = colnames(model_matrix_training_data)[1 : p], #always return this even if there's no missing features
			X = X,
			y = y,
			y_levels = y_levels,
			pred_type = pred_type,
			model_matrix_training_data = model_matrix_training_data,
			n = nrow(model_matrix_training_data),
			p = p,
			num_cores = num_cores,
			num_chains = num_chains,
			chains_follow_cores = chains_follow_cores,
			dispersed_starts = dispersed_starts,
			thin = as.integer(thin),
			num_cuts = if (is.null(num_cuts)) NULL else as.integer(num_cuts),
			num_trees = num_trees,
			num_burn_in = num_burn_in,
			num_iterations_after_burn_in = num_iterations_after_burn_in, 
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
			time_to_build = Sys.time() - t0,
			cov_prior_vec = cov_prior_vec,
			interaction_constraints = interaction_constraints,
			use_missing_data = use_missing_data,
			use_missing_data_dummies_as_covars = use_missing_data_dummies_as_covars,
			replace_missing_data_with_x_j_bar = replace_missing_data_with_x_j_bar,
			impute_missingness_with_rf_impute = impute_missingness_with_rf_impute,
			impute_missingness_with_x_j_bar_for_lm = impute_missingness_with_x_j_bar_for_lm,			
			verbose = verbose,
			serialize = serialize,
			mem_cache_for_speed = mem_cache_for_speed,
			flush_indices_to_save_RAM = flush_indices_to_save_RAM,
			debug_log = debug_log,
			seed = seed,
			use_xoshiro = use_xoshiro
	)
	#if the user used a cov prior vec, pass it back
	if (!null_cov_prior_vec){
		bart_machine$cov_prior_vec = cov_prior_vec
	}
	
	#once its done gibbs sampling, see how the training data does if user wants
	if (run_in_sample){
		if (verbose){
			cat("evaluating in sample data...")
		}
		#the posterior mean of the in-sample predictions (computed during the Gibbs sampling, otherwise from all posterior samples)
		in_sample_posterior_mean = .jcall(bart_machine$java_bart_machine, "[D", "getInSamplePosteriorMean")
		if (length(in_sample_posterior_mean) != nrow(model_matrix_training_data)){
			in_sample_posterior_mean = rowMeans(
				bart_java_matrix(bart_java_call(.jcall(bart_machine$java_bart_machine, "[D", "getGibbsSamplesForPredictionColumnMajor", .jarray(model_matrix_training_data, dispatch = TRUE), as.integer(num_cores)), "predicting the training data"), nrow = nrow(model_matrix_training_data))
			)
		}
		if (pred_type == "regression"){
			#to get y_hat.. just take straight mean of posterior samples
			y_hat_train = in_sample_posterior_mean
			#return a bunch more stuff
			bart_machine$y_hat_train = y_hat_train
			bart_machine$residuals = y_remaining - bart_machine$y_hat_train
			bart_machine$L1_err_train = sum(abs(bart_machine$residuals))
			bart_machine$L2_err_train = sum(bart_machine$residuals^2)
			bart_machine$PseudoRsq = 1 - bart_machine$L2_err_train / sum((y_remaining - mean(y_remaining))^2) #pseudo R^2 acc'd to our dicussion with Ed and Shane
			bart_machine$rmse_train = sqrt(bart_machine$L2_err_train / bart_machine$n)
		} else if (pred_type == "classification"){
			#to get y_hat.. just take straight mean of posterior samples
			p_hat_train = in_sample_posterior_mean
			y_hat_train = labels_to_y_levels(bart_machine, p_hat_train > prob_rule_class)
			#return a bunch more stuff
			bart_machine$p_hat_train = p_hat_train
			bart_machine$y_hat_train = y_hat_train
			
			#calculate confusion matrix
			confusion_matrix = as.data.frame(matrix(NA, nrow = 3, ncol = 3))
			rownames(confusion_matrix) = c(paste("actual", y_levels), "use errors")
			colnames(confusion_matrix) = c(paste("predicted", y_levels), "model errors")
			
			confusion_matrix[1 : 2, 1 : 2] = as.integer(table(y, y_hat_train)) 
			confusion_matrix[3, 1] = round(confusion_matrix[2, 1] / (confusion_matrix[1, 1] + confusion_matrix[2, 1]), 3)
			confusion_matrix[3, 2] = round(confusion_matrix[1, 2] / (confusion_matrix[1, 2] + confusion_matrix[2, 2]), 3)
			confusion_matrix[1, 3] = round(confusion_matrix[1, 2] / (confusion_matrix[1, 1] + confusion_matrix[1, 2]), 3)
			confusion_matrix[2, 3] = round(confusion_matrix[2, 1] / (confusion_matrix[2, 1] + confusion_matrix[2, 2]), 3)
			confusion_matrix[3, 3] = round((confusion_matrix[1, 2] + confusion_matrix[2, 1]) / sum(confusion_matrix[1 : 2, 1 : 2]), 3)
			
			bart_machine$confusion_matrix = confusion_matrix
#			bart_machine$num_classification_errors = confusion_matrix[1, 2] + confusion_matrix[2, 1]
			bart_machine$misclassification_error = confusion_matrix[3, 3]
		}
		if (verbose){
			cat("done\n")
		}
	}
	
	
	#Let's serialize the object if the user wishes
	if (serialize){
		if (verbose){
			cat("serializing in order to be saved for future R sessions...")
		}
		.jcache(bart_machine$java_bart_machine)
		if (verbose){
			cat("done\n")
		}
	}
	
	#use R's S3 object orientation
	class(bart_machine) = "bartMachine"
	bart_machine
}

##private: build_bart_machine(...) with everything set up (the preprocessing of the data, the estimate of sigma^2 and
##every setting of the Java object, which also gets the training data) but without the Gibbs sampling, so the model
##cannot predict. k_fold_cv for regression uses this as the template whose data and settings its fold builds copy in
##Java (runKFoldCV), which read nothing that the Gibbs sampling makes or changes.
build_bart_machine_without_gibbs_sampling = function(...){
	assign("SKIP_GIBBS_SAMPLING", TRUE, bartMachine_globals)
	on.exit(assign("SKIP_GIBBS_SAMPLING", FALSE, bartMachine_globals))
	build_bart_machine(...)
}

##private function that creates a duplicate of an existing bartMachine object. Every argument left NULL is taken from
##the model: interaction_constraints are the model's, moved to the columns of X (see duplicate_interaction_constraints),
##and num_chains is the model's if the user set it (otherwise the duplicate has one chain per core as usual).
bart_machine_duplicate = function(bart_machine, X = NULL, y = NULL, cov_prior_vec = NULL, num_trees = NULL, run_in_sample = NULL, covariates_to_permute = NULL, verbose = NULL, use_missing_data_dummies_as_covars = NULL, interaction_constraints = NULL, num_chains = NULL, ...){	
	if (is.null(X)){
		X = bart_machine$X
	}
	if (is.null(y)){
		y = bart_machine$y
	}
	if (is.null(cov_prior_vec)){
		cov_prior_vec = bart_machine$cov_prior_vec
	}
	if (is.null(num_trees)){
		num_trees = bart_machine$num_trees
	}	
	if (is.null(run_in_sample)){
		run_in_sample = FALSE
	}
	if (is.null(covariates_to_permute)){
		covariates_to_permute = bart_machine$covariates_to_permute
	}
	if (is.null(verbose)){
		verbose = FALSE
	}	
	#an X that is already a model matrix (e.g. the model's model_matrix_training_data) has the missingness dummies
	#as columns, so its caller sets this to FALSE: adding them again would duplicate them
	if (is.null(use_missing_data_dummies_as_covars)){
		use_missing_data_dummies_as_covars = bart_machine$use_missing_data_dummies_as_covars
	}
	if (is.null(interaction_constraints)){
		interaction_constraints = duplicate_interaction_constraints(bart_machine, X)
	}
	#keep the number of chains if the user set it, otherwise the duplicate has one chain per core as usual;
	#num_chains = NA asks for one chain per core whatever the model has (the permutation tests' builds)
	if (is.null(num_chains) && isFALSE(bart_machine$chains_follow_cores)){
		num_chains = bart_machine$num_chains
	}
	if (length(num_chains) == 1 && is.na(num_chains)){
		num_chains = NULL
	}
	#the duplicate repeats the settings of a model the user built, so it does not warn about them again
	as_internal_build(build_bart_machine(X, y,
		num_trees = num_trees, #found many times to not get better after this value... so let it be the default, it's faster too 
		num_burn_in = bart_machine$num_burn_in, 
		num_iterations_after_burn_in = bart_machine$num_iterations_after_burn_in, 
		alpha = bart_machine$alpha,
		beta = bart_machine$beta,
		k = bart_machine$k,
		q = bart_machine$q,
		nu = bart_machine$nu,
		prob_rule_class = bart_machine$prob_rule_class,
		mh_prob_steps = bart_machine$mh_prob_steps, #only the first two matter
		run_in_sample = run_in_sample,
		s_sq_y =  bart_machine$s_sq_y, # "mse" or "var"
		#an estimate of sigma^2 the user gave is kept (otherwise it is estimated again on the duplicate's data)
		sig_sq_est = if (isTRUE(bart_machine$sig_sq_est_given)) bart_machine$sig_sq_est else NULL,
		cov_prior_vec = cov_prior_vec,
		interaction_constraints = interaction_constraints,
		use_missing_data = bart_machine$use_missing_data,
		covariates_to_permute = covariates_to_permute, #PRIVATE
		use_missing_data_dummies_as_covars = use_missing_data_dummies_as_covars,
		replace_missing_data_with_x_j_bar = bart_machine$replace_missing_data_with_x_j_bar,
		impute_missingness_with_rf_impute = bart_machine$impute_missingness_with_rf_impute,
		impute_missingness_with_x_j_bar_for_lm = bart_machine$impute_missingness_with_x_j_bar_for_lm,
		mem_cache_for_speed = bart_machine$mem_cache_for_speed,
		serialize = FALSE, #we do not want to waste CPU time here since these are created internally by us
		use_xoshiro = bart_machine$use_xoshiro,
		verbose = verbose,
		num_chains = num_chains,
		#models built before dispersed_starts existed started from stumps
		dispersed_starts = isTRUE(bart_machine$dispersed_starts),
		#models built before thin existed were not thinned
		thin = bart_machine_get_thin(bart_machine),
		#models built before num_cuts existed used the node's distinct values (NULL)
		num_cuts = bart_machine$num_cuts))
}

##private: the interaction constraints of bart_machine (kept as 0-based columns of its model matrix) for a duplicate of it
##built on X, as 1-based column numbers (as build_bart_machine takes them), or NULL if the model has none. If X has the
##columns of the model's X, the duplicate's model matrix has the model's columns, so they are the model's columns. Otherwise
##X is a set of columns of the model's model matrix (e.g. the variables var_selection_by_permute_cv selected for a model of
##fewer variables): every variable of a constraint is moved by its name to its column of X and the variables not in X are
##dropped, as is a constraint with none of its variables left (NULL if no constraint is left).
duplicate_interaction_constraints = function(bart_machine, X){
	constraints = bart_machine$interaction_constraints
	if (is.null(constraints)){
		return(NULL)
	}
	if (identical(colnames(X), colnames(bart_machine$X))){
		return(lapply(constraints, function(vars) as.integer(vars) + 1L))
	}
	features = bart_machine$training_data_features_with_missing_features
	constraints = lapply(constraints, function(vars){
		cols = match(features[as.integer(vars) + 1L], colnames(X))
		as.integer(cols[!is.na(cols)])
	})
	constraints = constraints[lengths(constraints) > 0]
	if (length(constraints) == 0) NULL else constraints
}

##private: the number of chains of the models that permutation tests (var_selection_by_permute, cov_importance_test)
##build in R with bart_machine_duplicate: always one chain per core (NA, see bart_machine_duplicate), whatever the model's
##num_chains. These models are built one after another, so their chains are how they use the cores; the Java builds
##of these tests for regression instead run many one-chain models at once.
permutation_refit_num_chains = function(bart_machine){
	NA
}

#build a BART-cv model
#' @rdname bartMachineCV
#' @export
build_bart_machine_cv = function(X = NULL, y = NULL, Xy = NULL, 
		num_tree_cvs = c(50, 200),
		k_cvs = NULL,
		nu_q_cvs = NULL,
		k_folds = 5, 
		folds_vec = NULL, 
		use_xoshiro = FALSE,
		verbose = TRUE,
		loss_function = "Brier",
		num_chains = NULL,
		dispersed_starts = FALSE,
		thin = 1L,
		alpha_cvs = c(0.95),
		...){
	
  # Validate arguments
  assert_data_frame(X, null.ok = TRUE)
  if (!is.null(y)) assert_atomic_vector(y)
  assert_data_frame(Xy, null.ok = TRUE)
  assert_integerish(num_tree_cvs, lower = 1, min.len = 1)
  assert_numeric(k_cvs, lower = 0, min.len = 1, null.ok = TRUE)
  assert_list(nu_q_cvs, null.ok = TRUE)
  assert_count(k_folds, positive = TRUE)
  assert_integerish(folds_vec, null.ok = TRUE)
  assert_flag(use_xoshiro)
  assert_flag(verbose)
  assert_choice(loss_function, c("Brier", "Log", "misclassification"))
  assert_int(num_chains, lower = 1, null.ok = TRUE)
  assert_flag(dispersed_starts)
  assert_count(thin, positive = TRUE)
  #the other arguments go to every k_fold_cv and build_bart_machine call: warn about a deprecated one once, here
  dots = drop_num_rand_samps_in_library(list(...))
  #alpha is cross-validated over alpha_cvs, so it cannot also go to every model through ...
  alpha_resolved = resolve_alpha_cvs(alpha_cvs, alpha_cvs_given = !missing(alpha_cvs), dots = dots)
  alpha_cvs = alpha_resolved$alpha_cvs
  dots = alpha_resolved$dots

	if ((is.null(X) && is.null(Xy)) || is.null(y) && is.null(Xy)){
		stop("You need to give bartMachine a training set either by specifying X and y or by specifying a matrix Xy which contains the response named \"y.\"\n")
	} else if (!is.null(X) && !is.null(y) && !is.null(Xy)){
		stop("You cannot specify both X,y and Xy simultaneously.")	
	} else if (is.null(X) && is.null(y)){ #they specified Xy, so now just pull out X,y
		if (!inherits(Xy, "data.frame")){
			stop(paste("The training data Xy must be a data frame."), call. = FALSE)	
		}
		y = Xy$y
		Xy$y = NULL
		X = Xy
	}	
	if (!is.null(folds_vec) & !inherits(folds_vec, "integer")){
		stop("folds_vec must be an a vector of integers specifying the indexes of each folds.")  
	}
	
	y_levels = levels(y)
	if (inherits(y, "numeric") || inherits(y, "integer")){ #if y is numeric, then it's a regression problem
		pred_type = "regression"
	} else if (inherits(y, "factor") & length(y_levels) == 2){ #if y is a factor and and binary, then it's a classification problem
		pred_type = "classification"
	} else { #otherwise throw an error
		stop("Your response must be either numeric, an integer or a factor with two levels.\n")
	}
	
	if (pred_type == "classification"){
		if (!is.null(nu_q_cvs)){
			stop("For classification, \"nu_q_cvs\" must be set to NULL (the default).")
		}
		nu_q_cvs = list(c(3, 0.9)) #ensure we only do this once, the 3 and the 0.9 don't actually matter, they just need to be valid numbers for the hyperparameters
		if (is.null(k_cvs)){ #for classification, k below the default 2 often lowers the Brier score and larger k rarely helps
			k_cvs = c(0.5, 1, 2)
		}
	} else { #i.e. regression...
		if (is.null(k_cvs)){
			k_cvs = c(2, 3, 5)
		}
		if (is.null(nu_q_cvs)){ #set it equal to a good default if user didn't specify
			nu_q_cvs = list(c(3, 0.9), c(3, 0.99), c(10, 0.75))
		}
	}
	
	min_rmse_num_tree = NULL
	min_rmse_k = NULL
	min_rmse_nu_q = NULL
	min_rmse_alpha = NULL
	min_oos_error = Inf
	
	#alpha is the last column so that the columns before it keep their positions from before alpha_cvs existed
	cv_stats = matrix(NA, nrow = length(alpha_cvs) * length(k_cvs) * length(nu_q_cvs) * length(num_tree_cvs), ncol = 7)
	colnames(cv_stats) = c("k", "nu", "q", "num_trees", "oos_error", "% diff with lowest", "alpha")
	#the progress messages name alpha only when it is cross-validated, so they read as before for one alpha
	alpha_msg = function(alpha){if (length(alpha_cvs) > 1) paste(" alpha:", alpha) else ""}
	
	#set up k folds
	if (is.null(folds_vec)){ ##if folds were not pre-set:
		n = nrow(X)
	    if (k_folds == Inf){ #leave-one-out
			k_folds = n
	    }
	  
	    if (k_folds <= 1 || k_folds > n){
			stop("The number of folds must be at least 2 and less than or equal to n, use \"Inf\" for leave one out")
	    }
	  
	    temp = rnorm(n)
	  
	    folds_vec = cut(temp, breaks = quantile(temp, seq(0, 1, length.out = k_folds + 1)), 
			  include.lowest= T, labels = FALSE)
	  } else {
		  k_folds = length(unique(folds_vec)) ##otherwise we know the folds, so just get k
	  }
  
    #cross-validate
	run_counter = 1
	#alpha is the outermost loop: a tie in the out-of-fold error goes to the earlier alpha in alpha_cvs
	for (alpha in alpha_cvs){
	for (k in k_cvs){
		for (nu_q in nu_q_cvs){
			for (num_trees in num_tree_cvs){
				
				if (verbose){
					if (pred_type == "regression"){
						cat(paste0(paste("  bartMachine CV try: k:", k, "nu, q:", paste(as.numeric(nu_q), collapse = ", "), "m:", num_trees), alpha_msg(alpha), " \n"))	
					} else {
						cat(paste0(paste("  bartMachine CV try: k:", k, "m:", num_trees), alpha_msg(alpha), " \n"))
					}					
				}
				
				k_fold_results = do.call(k_fold_cv, c(list(X, y, 
          			k_folds = k_folds,
					folds_vec = folds_vec, ##will hold the cv folds constant 
					num_trees = num_trees,
					k = k,
					nu = nu_q[1],
					q = nu_q[2], 
					alpha = alpha,
					verbose = verbose,
					use_xoshiro = use_xoshiro, #the fold models use the final model's generator
					num_chains = num_chains,
					dispersed_starts = dispersed_starts,
					thin = thin),
					dots))

				#out-of-fold error: RMSE for regression, the chosen loss_function for classification
				oos_error = if (pred_type == "regression"){
					k_fold_results$rmse
				} else {
					switch(loss_function,
						Brier = k_fold_results$brier_score,
						Log = k_fold_results$log_loss,
						misclassification = k_fold_results$misclassification_error)
				}
				if (oos_error < min_oos_error){
					min_oos_error = oos_error
					min_rmse_k = k
					min_rmse_nu_q = nu_q
					min_rmse_num_tree = num_trees
					min_rmse_alpha = alpha
				}
				
				cv_stats[run_counter, c(1 : 5, 7)] = c(k, nu_q[1], nu_q[2], num_trees, oos_error, alpha)
				run_counter = run_counter + 1
			}
		}
	}
	}
	if (verbose){
		if (pred_type == "regression"){
			cat(paste0(paste("  bartMachine CV win: k:", min_rmse_k, "nu, q:", paste(as.numeric(min_rmse_nu_q), collapse = ", "), "m:", min_rmse_num_tree), alpha_msg(min_rmse_alpha), " \n"))
		} else {
			cat(paste0(paste("  bartMachine CV win: k:", min_rmse_k, "m:", min_rmse_num_tree), alpha_msg(min_rmse_alpha), " \n"))
		}
	}
	#now that we've found the best settings, return that bart machine. It would be faster to have kept this around, but doing it this way saves RAM for speed.
	bart_machine_cv = do.call(build_bart_machine, c(list(X, y,
			num_trees = min_rmse_num_tree,
			k = min_rmse_k,
			nu = min_rmse_nu_q[1],
			q = min_rmse_nu_q[2], 
			alpha = min_rmse_alpha,
			verbose = verbose,
			use_xoshiro = use_xoshiro,
			num_chains = num_chains,
			dispersed_starts = dispersed_starts,
			thin = thin),
			dots))
	
	#give the user some cv_stats ordered by the best (ie lowest) oosrmse
	cv_stats = cv_stats[order(cv_stats[, "oos_error"]), , drop = FALSE] #drop = FALSE keeps a one-row grid a matrix
	cv_stats[, 6] = (cv_stats[, 5] - cv_stats[1, 5]) / cv_stats[1, 5] * 100
	bart_machine_cv$cv_stats = cv_stats
	bart_machine_cv$cv_loss_function = if (pred_type == "regression") "rmse" else loss_function
  bart_machine_cv$folds = folds_vec
	bart_machine_cv
}

##private function for filling in missing data with averages for cont. vars and modes for cat. vars
##private: the data-based estimate of sigma^2 that sets the prior on the error variance (hyper_lambda) of a regression model,
##on the scale of the transformed response y_trans = (y - min(y)) / (max(y) - min(y)) - 0.5 that the Java engine fits.
##X_for_lm is the model matrix the model trains on (without the response). It is the MSE of the OLS regression of
##y_trans on X_for_lm if s_sq_y is "mse" and the sample variance of y_trans if s_sq_y is "var"; a given sig_sq_est (on the
##scale of y) is used as is. build_bart_machine calls this on its training data and k_fold_cv on each fold's training
##rows, so a fold model's prior is computed exactly as that of a model built on those rows. Returns the estimate on
##the transformed scale (sample_var_y) and on the scale of y (sig_sq_est).
estimate_sample_var_y = function(X_for_lm, y, s_sq_y, sig_sq_est = NULL, impute_missingness_with_x_j_bar_for_lm = FALSE){
	y_range = max(y) - min(y)
	if (!is.null(sig_sq_est)){
		return(list(sample_var_y = sig_sq_est / y_range^2, sig_sq_est = sig_sq_est))
	}
	#the MSE of a linear model cannot be used if p >= n (build_bart_machine sets s_sq_y = "var" then, with a warning)
	if (ncol(X_for_lm) >= nrow(X_for_lm)){
		s_sq_y = "var"
	}
	y_trans = (y - min(y)) / y_range - 0.5
	if (s_sq_y == "mse"){
		X_for_lm = as.data.frame(X_for_lm)
		if (impute_missingness_with_x_j_bar_for_lm){
			X_for_lm = imputeMatrixByXbarjContinuousOrModalForBinary(X_for_lm, X_for_lm)
		}
		else if (nrow(na.omit(X_for_lm)) == 0){
			stop("The data does not have enough full records to estimate a naive prediction error. Please rerun with \"impute_missingness_with_x_j_bar_for_lm\" set to true.")
		}
		mod = lm(y_trans ~ ., X_for_lm)
		sample_var_y = as.numeric(var(mod$residuals))
	} else if (s_sq_y == "var"){
		sample_var_y = as.numeric(var(y_trans))
	} else { #if it's not a valid flag, throw an error
		stop("s_sq_y must be \"mse\" or \"var\"", call. = FALSE)
	}
	list(sample_var_y = sample_var_y, sig_sq_est = sample_var_y * y_range^2)
}

imputeMatrixByXbarjContinuousOrModalForBinary = function(X_with_missing, X_for_calculating_avgs){
	replacements = vector("list", ncol(X_with_missing))
	for (j in seq_len(ncol(X_with_missing))){
		#mode for factors, otherwise average
		if (inherits(X_with_missing[, j], "factor")){
			replacements[[j]] = names(which.max(table(X_for_calculating_avgs[, j])))
		} else {
			replacements[[j]] = mean(X_for_calculating_avgs[, j], na.rm = TRUE)
		}
	}
	for (j in seq_len(ncol(X_with_missing))){
		missing_idx = is.na(X_with_missing[, j])
		if (any(missing_idx)){
			X_with_missing[missing_idx, j] = replacements[[j]]
		}
	}
	#now we have to go through and drop columns that are all NaN's if need be
	bad_cols = vapply(X_with_missing, function(col){
		if (!is.numeric(col)){
			return(FALSE)
		}
		sum(is.nan(col)) == nrow(X_with_missing)
	}, logical(1))
	if (any(bad_cols)){
		X_with_missing = X_with_missing[, !bad_cols, drop = FALSE]
	}
	X_with_missing
}

##R's gc() releases the Java objects of bartMachine objects R no longer references (their jobjRef finalizers
##drop the Java references) so that Java's garbage collector can reclaim them. A full R gc() takes ~0.1s (more
##with a large R heap), so build_bart_machine only does it when the Java heap is at least
##getOption("bartMachine.gc_java_heap_fraction", 0.5) full (set the option to 0 to collect before every build).
##"Used" here counts garbage Java has not collected yet, so it overstates the live heap and errs towards
##collecting. After R's gc() we also ask Java to collect so that the next check sees the freed memory and does
##not trigger again right away.
free_unused_java_objects_if_heap_filling = function(){
	threshold = getOption("bartMachine.gc_java_heap_fraction", 0.5)
	heap_filling = tryCatch({
		runtime = .jcall("java/lang/Runtime", "Ljava/lang/Runtime;", "getRuntime")
		used = .jcall(runtime, "J", "totalMemory") - .jcall(runtime, "J", "freeMemory")
		used >= threshold * .jcall(runtime, "J", "maxMemory")
	}, error = function(e){TRUE}) #if we cannot tell, play it safe
	if (heap_filling){
		gc()
		tryCatch(.jcall("java/lang/System", "V", "gc"), error = function(e){NULL})
	}
	invisible(heap_filling)
}

##private: num_rand_samps_in_library is deprecated since 1.4.5 (the normal and chi-squared draws are made directly in Java
##instead of from tables drawn in R) and will be removed in bartMachine >= 2.0
warn_num_rand_samps_in_library_deprecated = function(){
	warning("\"num_rand_samps_in_library\" is deprecated and ignored: since bartMachine 1.4.5 the random draws are made directly ",
		"instead of from tables of pre-drawn values. It will be removed in bartMachine >= 2.0.", call. = FALSE)
}

##private: drops num_rand_samps_in_library from a list of arguments to be passed on, with the deprecation warning if it is there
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

drop_num_rand_samps_in_library = function(args){
	if ("num_rand_samps_in_library" %in% names(args)){
		warn_num_rand_samps_in_library_deprecated()
		args$num_rand_samps_in_library = NULL
	}
	args
}

##private: the settings that bartMachine >= 2.0 (the C++ engine) will ignore because they only mean something to the
##Java engine, with their defaults. Setting one to another value warns (see warn_settings_ignored_from_2_0_0). An
##argument of build_bart_machine is listed by its name, an R option by its name with option = TRUE.
##Not listed, because bartMachine >= 2.0 still does what they ask for (see "Preparing users for 2.0.0" in FINISHED.md):
##mem_cache_for_speed (the C++ sampler keeps the same per-node cache), flush_indices_to_save_RAM (bartMachine >= 2.0 keeps the
##training rows of each node nowhere, and node_prediction_training_data_indices / get_projection_weights find them from
##the training data instead, so they work for every model) and serialize (bartMachine >= 2.0 keeps saved models loadable).
##To warn about one of them too, add it here, e.g. flush_indices_to_save_RAM = list(default = TRUE, reason = "...").
##An entry with removed = TRUE is an argument bartMachine >= 2.0 drops instead of ignoring: its warning says it is deprecated.
SETTINGS_IGNORED_FROM_2_0_0 = list(
	use_xoshiro = list(default = FALSE,
		reason = "its C++ engine has a single random number generator"),
	replace_missing_data_with_x_j_bar = list(default = FALSE, removed = TRUE,
		reason = "the native missing-data method (use_missing_data = TRUE) uses the missingness instead of replacing it"),
	impute_missingness_with_rf_impute = list(default = FALSE, removed = TRUE,
		reason = "the native missing-data method (use_missing_data = TRUE) handles missing values on its own"),
	bartMachine.use_gpu = list(default = TRUE, option = TRUE,
		reason = "that version has no GPU support and always runs on the CPU (GPU support is planned to return as a CUDA backend)")
)

##private: warns, once per session for each setting, when one of SETTINGS_IGNORED_FROM_2_0_0 is set to a value other
##than its default. "args" is a named list of the arguments of a build (other names are ignored); the R options in the
##list are read with getOption. The settings still work in 1.4.5, so the warning is advance notice: once per session
##is enough, and a loop of builds (or bartMachineCV, k_fold_cv) does not repeat it. num_rand_samps_in_library, which is
##already ignored, warns at every call instead. Models the package builds internally (as_internal_build) do not warn:
##their settings come from a call or a model of the user's that was already checked.
warn_settings_ignored_from_2_0_0 = function(args){
	if (isTRUE(get0("INTERNAL_BUILD", envir = bartMachine_globals, inherits = FALSE))){
		return(invisible(character(0)))
	}
	warned = get0("WARNED_IGNORED_FROM_2_0_0", envir = bartMachine_globals, inherits = FALSE, ifnotfound = character(0))
	newly_warned = character(0)
	for (setting in names(SETTINGS_IGNORED_FROM_2_0_0)){
		spec = SETTINGS_IGNORED_FROM_2_0_0[[setting]]
		value = if (isTRUE(spec$option)) getOption(setting) else args[[setting]]
		if (is.null(value) || identical(value, spec$default) || setting %in% warned){
			next
		}
		newly_warned = c(newly_warned, setting)
		described = if (isTRUE(spec$option)){
			paste0("The option \"", setting, "\"")
		} else {
			paste0("\"", setting, " = ", deparse(value), "\"")
		}
		if (isTRUE(spec$removed)){
			warning(described, " is deprecated and will be removed in bartMachine >= 2.0, as ", spec$reason, ". ",
				"It still works in this version. This warning is shown once per session.", call. = FALSE)
		} else {
			warning(described, " will be ignored by bartMachine >= 2.0, as ", spec$reason, ". It still works in this version. ",
				"This warning is shown once per session.", call. = FALSE)
		}
	}
	if (length(newly_warned) > 0){
		assign("WARNED_IGNORED_FROM_2_0_0", c(warned, newly_warned), envir = bartMachine_globals)
	}
	invisible(newly_warned)
}

##private: evaluates code that builds models the user did not ask for directly (duplicates of a model, the fold models
##of k_fold_cv, ...) without the warnings of warn_settings_ignored_from_2_0_0, as the user's call or model they copy
##was checked already. Nested calls are fine.
as_internal_build = function(code){
	internal_before = get0("INTERNAL_BUILD", envir = bartMachine_globals, inherits = FALSE, ifnotfound = FALSE)
	assign("INTERNAL_BUILD", TRUE, envir = bartMachine_globals)
	on.exit(assign("INTERNAL_BUILD", internal_before, envir = bartMachine_globals))
	code
}
