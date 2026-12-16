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

#models saved by bartMachine releases before 1.4.4 that were converted this session, by fingerprint of their saved bytes
.bartMachine_legacy_models <- new.env(parent = emptyenv())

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
		restore_error = paste0(restore_error, "\n  Reading it leniently also failed: ", legacy$error)
	}
	if (grepl("java\\.io\\.", restore_error)){
		stop("This bartMachine object was saved with serialize = TRUE but could not be restored, most likely because it was\n  saved by a bartMachine version whose saved models this version cannot read. Please rebuild it.\n  Java reported: ", restore_error, "\n")
	}
	stop("This bartMachine object was loaded from an R image but was not serialized.\n  Please build bartMachine using the option \"serialize = TRUE\" next time.\n")
}

#Reads the Java model that rJava keeps (as Java-serialized bytes) inside an R object saved with serialize = TRUE by a
#bartMachine release before 1.4.4, using LenientDeserializer. Returns list(java_bart_machine =, error =).
restore_legacy_java_bart_machine = function(bart_machine){
	java_ref = bart_machine$java_bart_machine
	saved_bytes = .jcache(java_ref, update = FALSE) #with update = FALSE, rJava returns the cached serialized bytes
	if (!is.raw(saved_bytes) || length(saved_bytes) == 0){
		return(list(java_bart_machine = NULL, error = "the R object holds no saved Java model"))
	}
	java_bytes = .jarray(saved_bytes)
	key = .jcall("bartMachine/LenientDeserializer", "Ljava/lang/String;", "fingerprint", java_bytes)
	if (exists(key, envir = .bartMachine_legacy_models, inherits = FALSE)){
		return(list(java_bart_machine = get(key, envir = .bartMachine_legacy_models), error = NULL))
	}
	restored = tryCatch(
		.jcall("bartMachine/LenientDeserializer", "Ljava/lang/Object;", "deserializeLegacyModel", java_bytes),
		error = function(e) e
	)
	if (inherits(restored, "error")){
		return(list(java_bart_machine = NULL, error = conditionMessage(restored)))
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
	assign(key, restored, envir = .bartMachine_legacy_models)
	message("This bartMachine model was saved by a bartMachine version before 1.4.4; it was converted for this session.\n",
		"  Its predictions are those of the saved model, but consider rebuilding it with this version.")
	list(java_bart_machine = restored, error = NULL)
}
