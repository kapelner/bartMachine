##color array 
COLORS = array(NA, 500)
for (i in 1 : 500){
	COLORS[i] = rgb(runif(1, 0, 0.7), runif(1, 0, 0.7), runif(1, 0, 0.7))
}

##set number of cores in use
#' Set the Number of Cores for BART
#'
#' @description
#' Sets the number of cores to be used for all parallelized BART functions.
#' @param num_cores Number of cores to use. With a \code{seed} (see \code{\link{bartMachine}}), model construction is reproducible for
#'   a given number of cores, but by default the results differ between numbers of cores, as each core runs its own Gibbs chain.
#'   Set \code{num_chains} in \code{\link{bartMachine}} to get the same results whatever the number of cores.
#' @param verbose If TRUE, prints the updated core count.
#'
#' @return
#' None.
#'
#' @seealso
#' \code{\link{bart_machine_num_cores}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
#'
#' @examples
#' \dontrun{
#' #set all parallelized functions to use 4 cores
#' set_bart_machine_num_cores(4)
#' }
#' @export
set_bart_machine_num_cores = function(num_cores, verbose = TRUE){
  assert_int(num_cores, lower = 1)
  assert_flag(verbose)

	assign("BART_NUM_CORES", num_cores, bartMachine_globals)
	if (verbose){
		cat("bartMachine now using", num_cores, "cores.\n")
	}
}

##get number of cores in use
DEFAULT_BART_NUM_CORES = 1
#' Get Number of Cores Used by BART
#'
#' @description
#' Returns number of cores used by BART
#'
#' @details
#' Returns the number of cores currently being used by parallelized BART functions
#'
#' @return
#' %%  ~Describe the value returned
#' %%  If it is a LIST, use
#' Number of cores currently being used by parallelized BART functions.
#' %%  \item{comp2 }{Description of 'comp2'}
#' %% ...
#'
#' @seealso
#' \code{\link{set_bart_machine_num_cores}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
#'
#' @examples
#' \dontrun{
#' bart_machine_num_cores()
#' }
#' @export
bart_machine_num_cores = function(){
	if (exists("BART_NUM_CORES", envir = bartMachine_globals)){
		get("BART_NUM_CORES", bartMachine_globals)
	} else {
		DEFAULT_BART_NUM_CORES
	}
}

##get variable counts
#' Get the Variable Inclusion Counts
#'
#' @description
#' Computes the variable inclusion counts for a BART model.
#' @param bart_machine An object of class ``bartMachine''.
#' @param type If ``splits'', then the number of times each variable is chosen for a splitting rule is computed. If ``trees'', then the number of times each variable appears in a tree is computed.
#'
#' @return
#' Returns a matrix of counts of each predictor across all trees by Gibbs sample. Thus, the dimension is \code{num_iterations_after_burn_in}
#' by \code{p} (where \code{p} is the number of predictors after dummifying factors and adding missingness dummies if specified by \code{use_missing_data_dummies_as_covars}).
#'
#' @seealso
#' \code{\link{get_var_props_over_chain}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
#'
#' @examples
#' \dontrun{
#' 
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 10
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y, num_trees = 20)
#' 
#' #get variable inclusion counts
#' var_counts = get_var_counts_over_chain(bart_machine)
#' print(var_counts)
#' }
#' @export
get_var_counts_over_chain = function(bart_machine, type = "splits"){
  assert_class(bart_machine, "bartMachine")
  assert_choice(type, c("splits", "trees"))

	bart_machine = check_serialization(bart_machine) #ensure the Java object exists (converting a model saved by an older release) and fire an error if not

	if (!(type %in% c("trees", "splits"))){
		stop("type must be \"trees\" or \"splits\"")
	}
	C = bart_java_matrix(.jcall(bart_machine$java_bart_machine, "[I", "getCountsForAllAttributeColumnMajor", type), ncol = bart_machine$p)
	colnames(C) = colnames(bart_machine$model_matrix_training_data)[1 : bart_machine$p]
	C
}

#get variable inclusion proportions
#' Get the Variable Inclusion Proportions
#'
#' @description
#' Computes the variable inclusion proportions for a BART model.
#' @param bart_machine An object of class ``bartMachine''.
#' @param type If ``splits'', then the proportion of times each variable is chosen for a splitting rule versus all splitting rules is computed. If ``trees'', then the proportion of times each variable appears in a tree versus all appearances of variables in trees is computed.
#'
#' @return
#' Returns a vector of the variable inclusion proportions.
#'
#' @seealso
#' \code{\link{get_var_counts_over_chain}}
#'
#' @author
#' Adam Kapelner and Justin Bleich
#'
#' @examples
#' \dontrun{
#' #generate Friedman data
#' set.seed(11)
#' n  = 200
#' p = 10
#' X = data.frame(matrix(runif(n * p), ncol = p))
#' y = 10 * sin(pi* X[ ,1] * X[,2]) +20 * (X[,3] -.5)^2 + 10 * X[ ,4] + 5 * X[,5] + rnorm(n)
#' 
#' ##build BART regression model
#' bart_machine = bartMachine(X, y, num_trees = 20)
#' 
#' #Get variable inclusion proportions
#' var_props = get_var_props_over_chain(bart_machine)
#' print(var_props)
#' }
#' @export
get_var_props_over_chain = function(bart_machine, type = "splits"){
  assert_class(bart_machine, "bartMachine")
  assert_choice(type, c("splits", "trees"))

	bart_machine = check_serialization(bart_machine) #ensure the Java object exists (converting a model saved by an older release) and fire an error if not
	
	if (!(type %in% c("trees", "splits"))){
		stop("type must be \"trees\" or \"splits\"")
	}	
	attribute_props = .jcall(bart_machine$java_bart_machine, "[D", "getAttributeProps", type)
	names(attribute_props) = colnames(bart_machine$model_matrix_training_data)[1 : bart_machine$p]
	attribute_props
}

##private function called in summary() 
sigsq_est = function(bart_machine){
	bart_machine = check_serialization(bart_machine) #ensure the Java object exists (converting a model saved by an older release) and fire an error if not
	sigsqs = .jcall(bart_machine$java_bart_machine, "[D", "getGibbsSamplesSigsqs")	
	sigsqs_after_burnin = sigsqs[(length(sigsqs) - bart_machine$num_iterations_after_burn_in) : length(sigsqs)]	
	mean(sigsqs_after_burnin)
}

#There's no standard R function for this.
sample_mode = function(data){
	as.numeric(names(sort(-table(data)))[1])
}

#models saved by bartMachine releases before 1.4.4 that were converted this session, by fingerprint of their saved bytes:
#each entry is list(model = the converted Java model, bytes = size of the saved bytes, last_used = a use counter).
#The cache spares converting a model again at every call (the R object the user holds keeps its unusable reference),
#but every entry holds a whole model, so it keeps only the most recently used ones within the limits below; a model
#evicted from it is simply converted again (with the same result) when it is next used.
.bartMachine_legacy_models <- new.env(parent = emptyenv())
.bartMachine_legacy_cache_state <- new.env(parent = emptyenv())
.bartMachine_legacy_cache_state$max_models = 10 #at most this many converted models
.bartMachine_legacy_cache_state$max_bytes = 512 * 2^20 #and at most this many saved bytes in all (the most recent model is always kept)
.bartMachine_legacy_cache_state$clock = 0

legacy_cache_get = function(key){
	if (!exists(key, envir = .bartMachine_legacy_models, inherits = FALSE)){
		return(NULL)
	}
	entry = get(key, envir = .bartMachine_legacy_models)
	.bartMachine_legacy_cache_state$clock = .bartMachine_legacy_cache_state$clock + 1
	entry$last_used = .bartMachine_legacy_cache_state$clock
	assign(key, entry, envir = .bartMachine_legacy_models)
	entry$model
}

legacy_cache_put = function(key, model, bytes){
	.bartMachine_legacy_cache_state$clock = .bartMachine_legacy_cache_state$clock + 1
	assign(key, list(model = model, bytes = bytes, last_used = .bartMachine_legacy_cache_state$clock), envir = .bartMachine_legacy_models)
	#evict the least recently used models while over a limit
	repeat {
		keys = ls(.bartMachine_legacy_models, all.names = TRUE)
		if (length(keys) <= 1){
			break
		}
		entries = mget(keys, envir = .bartMachine_legacy_models)
		total_bytes = sum(vapply(entries, function(e) as.numeric(e$bytes), numeric(1)))
		if (length(keys) <= .bartMachine_legacy_cache_state$max_models && total_bytes <= .bartMachine_legacy_cache_state$max_bytes){
			break
		}
		oldest = keys[which.min(vapply(entries, function(e) e$last_used, numeric(1)))]
		rm(list = oldest, envir = .bartMachine_legacy_models)
	}
	invisible(NULL)
}

#Returns bart_machine with a live Java object, so callers must use the result: bart_machine = check_serialization(bart_machine).
#Stops with an explanation if there is no Java object to use.
check_serialization = function(bart_machine){
	if (!is.jnull(bart_machine$java_bart_machine)){
		return(invisible(bart_machine))
	}
	#a model saved with serialize = TRUE is restored on first use: if that fails (e.g. it was saved by a bartMachine
	#release whose Java classes cannot be read by this one) rJava leaves a null reference; calling it surfaces Java's reason
	restore_error = tryCatch({.jcall(bart_machine$java_bart_machine, "I", "hashCode"); NULL}, error = function(e) conditionMessage(e))
	if (is.null(restore_error)){ #restored after all
		return(invisible(bart_machine))
	}
	if (grepl("java\\.io\\.InvalidClassException", restore_error)){
		#saved by a release before 1.4.4, whose classes had other serialVersionUIDs: read the saved fields leniently
		legacy = restore_legacy_java_bart_machine(bart_machine)
		if (!is.null(legacy$java_bart_machine)){
			bart_machine$java_bart_machine = legacy$java_bart_machine
			#R-side settings added since 1.3.4 that functions rebuilding the model (e.g. investigate_var_importance) read
			if (is.null(bart_machine$use_xoshiro)){
				bart_machine$use_xoshiro = FALSE #releases before 1.4 used the Mersenne Twister only
			}
			return(invisible(bart_machine))
		}
		if (isTRUE(legacy$refused)){ #the real reason first: the saved model reads fine but is wrong
			stop("This classification model was built by bartMachine 1.4 or 1.4.1, whose classification models were fit incorrectly\n",
				"  (fixed in 1.4.1.1), so it cannot be used. Please rebuild it with this version.\n", call. = FALSE)
		}
		stop("This bartMachine object was saved with serialize = TRUE by a bartMachine version before 1.4.4, and converting it\n",
			"  to this version failed: ", legacy$error, "\n  Please rebuild it.\n  Java's reason for not loading it directly: ", restore_error, "\n", call. = FALSE)
	}
	if (grepl("java\\.io\\.", restore_error)){
		stop("This bartMachine object was saved with serialize = TRUE but could not be restored, most likely because it was\n  saved by a bartMachine version whose saved models this version cannot read. Please rebuild it.\n  Java reported: ", restore_error, "\n")
	}
	stop("This bartMachine object was loaded from an R image but was not serialized.\n  Please build bartMachine using the option \"serialize = TRUE\" next time.\n")
}

#Reads the Java model that rJava keeps (as Java-serialized bytes) inside an R object saved with serialize = TRUE by a
#bartMachine release before 1.4.4, using LenientDeserializer. Returns list(java_bart_machine =, error =, refused =), where
#refused is TRUE if the model was read but is known to be wrong (a classification model built by 1.4 or 1.4.1).
restore_legacy_java_bart_machine = function(bart_machine){
	java_ref = bart_machine$java_bart_machine
	saved_bytes = .jcache(java_ref, update = FALSE) #with update = FALSE, rJava returns the cached serialized bytes
	if (!is.raw(saved_bytes) || length(saved_bytes) == 0){
		return(list(java_bart_machine = NULL, error = "the R object holds no saved Java model"))
	}
	java_bytes = .jarray(saved_bytes)
	key = .jcall("bartMachine/LenientDeserializer", "Ljava/lang/String;", "fingerprint", java_bytes)
	cached = legacy_cache_get(key)
	if (!is.null(cached)){
		return(list(java_bart_machine = cached, error = NULL))
	}
	restored = tryCatch(
		.jcall("bartMachine/LenientDeserializer", "Ljava/lang/Object;", "deserializeLegacyModel", java_bytes),
		error = function(e) e
	)
	if (inherits(restored, "error")){
		error = sub("^.*java\\.io\\.InvalidClassException: ", "", conditionMessage(restored))
		#LenientDeserializer.refuseKnownBadReleases
		return(list(java_bart_machine = NULL, error = error, refused = grepl("built by bartMachine 1.4 or 1.4.1", error, fixed = TRUE)))
	}
	restored = .jcast(restored, java_ref@jclass) #the class the model was saved as
	#the saved fields can be read, but do they still mean the same? The release that built the model also saved its fit
	#of the training data: the converted model must reproduce it, else it is refused rather than silently wrong
	saved_fit = if (bart_machine$pred_type == "regression") bart_machine$y_hat_train else bart_machine$p_hat_train
	if (!is.null(saved_fit)){
		X_train = bart_machine$model_matrix_training_data[, 1 : bart_machine$p, drop = FALSE]
		fit_now = tryCatch(.jcall(restored, "[D", "getPosteriorMeanForPrediction", .jarray(X_train, dispatch = TRUE),
			as.integer(bart_machine_num_cores()), simplify = TRUE), error = function(e) NULL)
		scale = if (bart_machine$pred_type == "regression") max(1, abs(saved_fit)) else 1
		if (is.null(fit_now) || length(fit_now) != length(saved_fit) || max(abs(fit_now - saved_fit)) > 1e-6 * scale){
			return(list(java_bart_machine = NULL, error = paste0("the converted model does not reproduce its saved fit of the training data",
				if (!is.null(fit_now) && length(fit_now) == length(saved_fit)) paste0(" (largest difference ", signif(max(abs(fit_now - saved_fit)), 3), ")"))))
		}
	}
	legacy_cache_put(key, restored, length(saved_bytes))
	message("This bartMachine model was saved by a bartMachine version before 1.4.4; it was converted for this session.\n",
		"  Its predictions are those of the saved model. To load it directly next time, save it again in the current format:\n",
		"    bart_machine = bart_machine_upgrade(bart_machine); saveRDS(bart_machine, ...)\n",
		"  or rebuild it with this version.")
	list(java_bart_machine = restored, error = NULL)
}

#' Upgrade a Saved bartMachine Model to the Current Format
#'
#' @description
#' Returns the model with its Java object saved again in the format of the installed bartMachine, so that, saved with
#' \code{saveRDS} or \code{save}, it loads directly in later sessions.
#'
#' @details
#' A model built with \code{serialize = TRUE} carries its Java object as saved bytes. Models saved by bartMachine
#' releases before 1.4.4 cannot be read directly by later releases: they are converted when first used in each session
#' (with a message), and kept converted for the session in a cache of limited size. \code{bart_machine_upgrade} converts
#' such a model once and stores the converted Java object in the current format in the returned model; after saving the
#' returned model, it loads without the conversion, and its predictions are those of the original model. The converted
#' model must reproduce the fit of the training data that the original release saved; models that cannot be converted
#' (e.g. classification models built by bartMachine 1.4 or 1.4.1, which those releases fit incorrectly) give an error and
#' must be rebuilt.
#'
#' The function can also be used on a model built in this session with \code{serialize = FALSE}, to make it saveable;
#' on a model already in the current format it only saves the Java object again. A model built with
#' \code{serialize = FALSE} and then loaded from disk has no Java object, so it cannot be upgraded and must be rebuilt.
#'
#' @param bart_machine An object of class ``bartMachine''.
#'
#' @return
#' The same model, with its Java object saved in the current format and \code{serialize} set to \code{TRUE}. Use the
#' returned object: the model passed in is left as it was.
#'
#' @seealso
#' \code{\link{bartMachine}} (argument \code{serialize})
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #a model saved with serialize = TRUE by an older bartMachine release
#' bart_machine = readRDS("old_model.rds")
#' bart_machine = bart_machine_upgrade(bart_machine) #converts it (once)
#' saveRDS(bart_machine, "old_model.rds") #loads directly from now on
#' }
#' @export
bart_machine_upgrade = function(bart_machine){
	assert_class(bart_machine, "bartMachine")

	bart_machine = check_serialization(bart_machine) #converts a model saved by an older release, or fires an error if there is no Java object
	.jcache(bart_machine$java_bart_machine) #saves the Java object again (update = TRUE), in this release's format
	bart_machine$serialize = TRUE
	bart_machine
}
