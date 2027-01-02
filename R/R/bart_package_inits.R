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
#'   A package that was compiled without OpenMP, as on macOS without extra steps, uses one core whatever is set (see \code{\link{bart_machine_build_info}}); the default number of chains still follows this setting.
#'   In the processes of \code{parallel::mclapply} every function uses one core whatever is set here. In workers that start R anew (\code{parallel::makeCluster}, the multisession plan of the package
#'   future) one core is the default; if you set more there, the workers together use as many as their number times this one.
#' @param verbose If TRUE, prints the updated core count. The default is \code{getOption("bartMachine.verbose", TRUE)}, so \code{options(bartMachine.verbose = FALSE)} silences it for the session (see Quiet mode in \code{\link{bartMachine}}).
#'
#' @return
#' None.
#'
#' @seealso
#' \code{\link{bart_machine_num_cores}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' #set all parallelized functions to use 4 cores
#' set_bart_machine_num_cores(4)
#' }
#' @export
set_bart_machine_num_cores = function(num_cores, verbose = getOption("bartMachine.verbose", TRUE)){
  assert_int(num_cores, lower = 1)
  assert_flag(verbose)

	assign("BART_NUM_CORES", num_cores, bartMachine_globals)
	if (verbose){
		if (cores_in_use(num_cores) == num_cores){
			cat("bartMachine now using", num_cores, "cores.\n")
		} else {
			cat("bartMachine was compiled without OpenMP and uses one core. By default a model has", num_cores, "chains now.\n")
		}
	}
}

##private: the number of cores that the engine works on when num_cores are set: one if it was compiled without OpenMP. For what tells the user only
cores_in_use = function(num_cores){
	if (bart_machine_build_info()$openmp) num_cores else 1L
}

#' Predict on a GPU
#'
#' @description
#' Chooses whether predictions, posterior draws and credible intervals are computed on a graphics processor by NVIDIA, AMD, Intel or Apple, for all models of
#' the session. The CPU does the work whenever that is not possible. Models are always built on the CPU.
#'
#' @details
#' The GPU needs a library that is not part of this package: the folder \code{gpu} of its repository has the sources and instructions. The environment variable
#' \code{BARTMACHINE_GPU_LIBRARY} is its path. Without it, without such a GPU, for small data or if the GPU fails, the CPU is used, and
#' \code{\link{bart_machine_gpu_status}} says why. The environment variable \code{BARTMACHINE_GPU} makes the same choice before R starts.
#'
#' Results of a GPU with double precision agree with the CPU's to about 1e-15 (posterior draws: bit for bit), those of others to about 1e-6 of the range of
#' the response.
#'
#' @param gpu \code{"auto"} for the best GPU there is (but not one that is part of an Intel processor, which is slower than its cores), \code{"nvidia"},
#'   \code{"amd"}, \code{"intel"} or \code{"apple"} for the best one of a vendor, or \code{"off"} for the CPU, which is what a session starts with.
#' @param verbose If TRUE, prints what will be used. The default is \code{getOption("bartMachine.verbose", TRUE)}.
#'
#' @return
#' None.
#'
#' @seealso
#' \code{\link{bart_machine_gpu_status}}, \code{\link{bart_machine_gpu_devices}}
#'
#' @examples
#' set_bart_machine_gpu("off")
#' \dontrun{
#' set_bart_machine_gpu("auto")
#' }
#' @export
set_bart_machine_gpu = function(gpu = "auto", verbose = getOption("bartMachine.verbose", TRUE)){
	assert_choice(gpu, c("auto", "off", "nvidia", "amd", "intel", "apple"))
	assert_flag(verbose)

	bart_set_gpu_cpp(gpu)
	if (verbose){
		cat("bartMachine predicts on: ", bart_gpu_status_cpp(), "\n", sep = "")
	}
}

#' The GPU That Predictions Use
#'
#' @description
#' Says which GPU computed the last prediction, or that the CPU did and why; before the first prediction, what would be used.
#'
#' @return
#' A line of text, such as \code{"Quadro T2000 (nvidia, cuda, double precision)"} or \code{"CPU (no GPU was asked for)"}.
#'
#' @seealso
#' \code{\link{set_bart_machine_gpu}}
#'
#' @examples
#' bart_machine_gpu_status()
#' @export
bart_machine_gpu_status = function(){
	bart_gpu_status_cpp()
}

#' The GPUs of This Computer
#'
#' @description
#' Lists the GPUs that bartMachine can predict on, the best first.
#'
#' @return
#' A data frame with a row per GPU, and none without the GPU library (see \code{\link{set_bart_machine_gpu}}): \code{name}; \code{vendor}
#' (\code{"nvidia"}, \code{"amd"}, \code{"intel"}, \code{"apple"} or \code{"other"}); \code{backend}, the interface that it is used through;
#' \code{precision}, \code{"double"} or \code{"single"}; \code{integrated}, whether it is part of the processor, which \code{"auto"} leaves out; and
#' \code{memory} in bytes.
#'
#' @seealso
#' \code{\link{set_bart_machine_gpu}}
#'
#' @examples
#' bart_machine_gpu_devices()
#' @export
bart_machine_gpu_devices = function(){
	as.data.frame(bart_gpu_devices_cpp(), stringsAsFactors = FALSE)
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
#' Adam Kapelner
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
#' @param type If ``splits'', then the number of times each variable is chosen for a splitting rule is computed. If ``trees'', then the number of trees that use each variable in at least one splitting rule is computed.
#'
#' @return
#' Returns a matrix of counts of each predictor across all trees by Gibbs sample. Thus, the dimension is \code{num_samples}
#' by \code{p} (where \code{p} is the number of predictors after dummifying factors and adding missingness dummies if specified by \code{missing_indicators}).
#'
#' @seealso
#' \code{\link{get_var_props_over_chain}}
#'
#' @author
#' Adam Kapelner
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

	check_model(bart_machine)

	if (!(type %in% c("trees", "splits"))){
		stop("type must be \"trees\" or \"splits\"")
	}
	C = bart_count_splits_cpp(bart_machine$fit$forest, type == "trees")
	colnames(C) = bart_machine$training_data_features_with_missing_features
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
#' Adam Kapelner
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

	check_model(bart_machine)
	
	if (!(type %in% c("trees", "splits"))){
		stop("type must be \"trees\" or \"splits\"")
	}	
	attribute_props = bart_inclusion_shares_cpp(bart_machine$fit$forest, type == "trees")
	names(attribute_props) = bart_machine$training_data_features_with_missing_features
	attribute_props
}

##private: sums and means by the engine (bart_reduce_cpp, reduce_matrix in src/bart_summaries.h): plain double sums in index order, the same
##bits on every platform, unlike R's sum, mean, rowMeans, colMeans, rowSums and colSums, which add in long double. The names of the rows or
##columns are kept, as R's functions keep them.
engine_reduce = function(x, of_rows, mean, na_rm){
	names_kept = if (is.null(dim(x))) NULL else if (of_rows) rownames(x) else colnames(x)
	if (is.null(dim(x))){
		x = matrix(as.double(x), ncol = 1)
	} else {
		x = as.matrix(x)
		storage.mode(x) = "double"
	}
	out = bart_reduce_cpp(x, of_rows, mean, na_rm)
	names(out) = names_kept
	out
}
engine_row_means = function(x, na_rm = FALSE) engine_reduce(x, TRUE, TRUE, na_rm)
engine_col_means = function(x, na_rm = FALSE) engine_reduce(x, FALSE, TRUE, na_rm)
engine_col_sums = function(x, na_rm = FALSE) engine_reduce(x, FALSE, FALSE, na_rm)
engine_mean = function(x, na_rm = FALSE) engine_reduce(x, FALSE, TRUE, na_rm)
engine_sum = function(x, na_rm = FALSE) engine_reduce(x, FALSE, FALSE, na_rm)

##private: stops for a model without in-sample predictions
need_in_sample_fit = function(bart_machine, what){
	if (!isTRUE(bart_machine$run_in_sample)){
		stop(what, " needs the in-sample predictions: build the model with run_in_sample = TRUE.", call. = FALSE)
	}
}

##private function called in summary() 
sigsq_est = function(bart_machine){
	check_model(bart_machine, soft_ok = TRUE)
	engine_mean(get_sigsqs_after_burn_in(bart_machine)) #the draws that go with the kept trees
}

#There's no standard R function for this.
sample_mode = function(data){
	as.numeric(names(sort(-table(data)))[1])
}

##private: stops if there is no fitted model in the object: one saved by bartMachine 1.x, whose trees were Java objects, or
##one that was set up without Gibbs sampling
##private: the forest of a model with its arrays (tree_start, split_attribute, value, left_child, missing_right) besides its
##settings (num_trees, p, y_min, ...): models built since 2.3.0 keep their trees as the bytes of the model file, those built by
##2.0 to 2.2 and imported ones as the arrays themselves
forest_arrays = function(bart_machine){
	forest = bart_machine$fit$forest
	if (is.null(forest$bytes)) forest else c(forest[setdiff(names(forest), "bytes")], bart_forest_arrays_cpp(forest))
}

##private: the number of kept samples of a forest, whichever way it keeps its trees
forest_num_samples = function(forest){
	if (!is.null(forest$num_samples)) forest$num_samples else (length(forest$tree_start) - 1L) %/% forest$num_trees
}

check_model = function(bart_machine, multiclass_ok = FALSE, soft_ok = FALSE){
	if (!soft_ok && is_soft(bart_machine)){
		stop("This function does not support models with soft_splits = TRUE, a prototype: predict(), bart_machine_get_posterior(), calc_credible_intervals(), ",
			"calc_prediction_intervals(), bart_predict_for_test_data(), get_sigsqs() and summary() do.", call. = FALSE)
	}
	if (!multiclass_ok && identical(bart_machine$pred_type, "multiclass")){
		stop_multiclass(sys.call(-1))
	}
	if (!is.null(bart_machine$fit)){
		return(invisible(bart_machine))
	}
	if (!is.null(bart_machine$java_bart_machine)){
		stop("This model was built by bartMachine 1.x, whose trees are Java objects that bartMachine >= 2.0 cannot read.\n",
			"  To keep it, write it to a file with bart_machine_export() in an R library that has bartMachine 1.4.5, and read that\n",
			"  file here with bart_machine_import(). Otherwise rebuild the model.", call. = FALSE)
	}
	stop("This bartMachine object holds no fitted trees.", call. = FALSE)
}

##private: stops if the model was read by bart_machine_import, which has no training data, for the functions that need it
need_training_data = function(bart_machine, what){
	if (isTRUE(bart_machine$imported)){
		stop(what, " needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model.", call. = FALSE)
	}
	invisible(bart_machine)
}

##private: the predictors the model was trained on, as the engine saw them
training_predictors = function(bart_machine){
	unname(bart_machine$model_matrix_training_data[, seq_len(bart_machine$p), drop = FALSE])
}

#' Upgrade a Saved bartMachine Model to the Current Format
#'
#' @description
#' Kept so that scripts written for bartMachine 1.x run. Models built by bartMachine >= 2.0 can always be saved and
#' loaded, so there is nothing to upgrade and the model is returned as it is. Models saved by 1.x cannot be read: see
#' \code{\link{bart_machine_import}}.
#'
#' @param bart_machine An object of class ``bartMachine''.
#'
#' @return
#' The model.
#'
#' @seealso
#' \code{\link{bart_machine_export}}, \code{\link{bart_machine_import}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' X = data.frame(x1 = runif(100), x2 = runif(100))
#' y = 3 * X$x1 + rnorm(100)
#' bart_machine = bartMachine(X, y, num_trees = 10, verbose = FALSE)
#' file = tempfile(fileext = ".rds")
#' saveRDS(bart_machine, file)
#' bart_machine = bart_machine_upgrade(readRDS(file))
#' head(predict(bart_machine, X))
#' }
#' @export
bart_machine_upgrade = function(bart_machine){
	assert_class(bart_machine, "bartMachine")
	check_model(bart_machine)
	bart_machine
}

#' How the Installed Package Was Compiled
#'
#' @description
#' Reports the compiler, the flags and the \code{BARTMACHINE_*} settings that the installed C++ engine was built with. Please
#' include it in bug reports and benchmarks.
#'
#' @details
#' The settings are environment variables read when the package is installed from source: \code{BARTMACHINE_PORTABLE}
#' (default 1; 0 builds for this machine only, with \code{-march=native -O3}), \code{BARTMACHINE_NATIVE_SPEED},
#' \code{BARTMACHINE_NATIVE_LTO}, \code{BARTMACHINE_DEBUG_SYMBOLS} (refinements of the tuned build),
#' \code{BARTMACHINE_DISABLE_VECTORIZATION}, \code{BARTMACHINE_PGO} and \code{BARTMACHINE_UNITY}. Models are the same for a given
#' seed in all of these builds. The inner loops are chosen for the processor when the package is loaded (component
#' \code{kernels}: \code{"avx512"}, \code{"avx2"}, \code{"vector"} or \code{"scalar"}), and all versions give the same results too.
#' \code{"avx512"} is for processors from Ice Lake (Intel) and Zen 4 (AMD) on. Builds by GCC on 64-bit
#' Windows (Rtools) have neither \code{"avx512"} nor \code{"avx2"}: that compiler cannot keep the stack 32-byte aligned there for the AVX registers it spills (GCC bug
#' 54412), and the AVX2 versions crashed the first fit, so these builds use \code{"vector"}.
#'
#' @seealso
#' \code{\link{bart_machine_gpu_status}} for the GPU that predictions use.
#'
#' @return
#' A named list.
#'
#' @examples
#' bart_machine_build_info()$compiler
#' @export
bart_machine_build_info = function(){
	bart_build_info_cpp()
}
