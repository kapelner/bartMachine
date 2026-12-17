##the version of the format bart_machine_export writes; see inst/export_format.md. Bump it for any change that a reader of
##version 1 would misread (a renamed or removed component, a changed meaning); new components a reader can ignore do not
##need a bump.
BART_EXPORT_FORMAT_VERSION = 1L

#' Export a Model to a Portable File (for bartMachine >= 2.0)
#'
#' @description
#' Writes everything needed to predict with a bartMachine model and to summarise it, without refitting, to a file in a
#' documented format that does not use Java serialization. bartMachine >= 2.0 replaces the Java engine with a C++ engine
#' and cannot read the Java objects that models built with \code{serialize = TRUE} carry; it is planned to read this
#' file instead (\code{bart_machine_import}). Export the models you want to keep before upgrading to bartMachine >= 2.0.
#'
#' @details
#' The file is an \code{.rds} file (see \code{\link{saveRDS}}) holding a list of plain R objects only (vectors, lists,
#' data frames, no Java references), so any R session can read it with \code{readRDS()}, with or without bartMachine.
#' It holds:
#' \itemize{
#'   \item the trees of every posterior sample kept after burn-in, as flat arrays: per node the split attribute, split
#'     value, the direction of missing data, the positions of the two children and the leaf value;
#'   \item the draws of \eqn{\sigma^2} that go with the kept trees (regression), and the chain of each kept sample;
#'   \item the response transformation (the range of \code{y} that the trees' leaves are scaled to, for regression; the
#'     levels of \code{y} and \code{prob_rule_class}, for classification);
#'   \item the columns of the training data (names, classes, factor levels) and how each column of the model matrix the
#'     trees split on is made from them (numeric columns, the dummy variables of factors, the missingness dummies);
#'   \item the missing-data settings (and, for \code{replace_missing_data_with_x_j_bar}, the values that replace missing
#'     entries);
#'   \item the in-sample statistics of the fit (if \code{run_in_sample} was \code{TRUE}) and the other settings of the model.
#' }
#' The training data themselves (\code{X}, \code{y}) are not written.
#'
#' The format has a version number (component \code{format_version}, now 1); the full schema is in the section
#' ``File format'' below and, with the rules for evaluating the trees, in the file \code{export_format.md} installed
#' with the package (\code{system.file("export_format.md", package = "bartMachine")}). A reference implementation in
#' plain R that predicts from the file alone is installed as
#' \code{system.file("export", "reference_predictor.R", package = "bartMachine")}; it reproduces
#' \code{\link{predict.bartMachine}} and \code{\link{bart_machine_get_posterior}} exactly.
#'
#' What can be computed from the file: predictions and the posterior draws (so \code{predict},
#' \code{bart_machine_get_posterior} and \code{calc_credible_intervals}), the prediction intervals of
#' \code{calc_prediction_intervals} (from the draws and the \eqn{\sigma^2} draws), \code{get_sigsqs} after burn-in,
#' \code{summary} and \code{print}, the variable inclusion counts and proportions (\code{get_var_counts_over_chain},
#' \code{get_var_props_over_chain}), the interaction counts of \code{interaction_investigator}, the tree depths and
#' node counts of \code{plot_tree_depths} and \code{plot_tree_num_nodes}, \code{extract_raw_node_data} (split and
#' leaf values), and the parts of \code{bart_machine_convergence_diagnostics} on \eqn{\sigma^2} and the number of
#' leaves (by chain, from the kept samples; when \code{num_iterations_after_burn_in} is not a multiple of
#' \code{num_chains}, the last chain's draws beyond the kept ones are not written).
#'
#' What cannot, and needs the original model or a refit:
#' \itemize{
#'   \item \code{node_prediction_training_data_indices} and \code{get_projection_weights}, which need the training rows
#'     that fall in each node (the file has neither the per-node rows nor the training data), and the number of
#'     training rows in each node of \code{extract_raw_node_data};
#'   \item everything that refits the model or needs the training data: \code{k_fold_cv}, \code{bartMachineCV},
#'     \code{var_selection_by_permute}, \code{var_selection_by_permute_cv}, \code{cov_importance_test},
#'     \code{investigate_var_importance}, \code{rmse_by_num_trees}, \code{bartMachineArr}, \code{pd_plot},
#'     \code{plot_y_vs_yhat} and \code{check_bart_error_assumptions} (both plot against the training data);
#'   \item what uses the draws during burn-in or the Metropolis-Hastings acceptances: \code{plot_convergence_diagnostics},
#'     and \code{get_sigsqs(after_burn_in = FALSE)} (only the kept \eqn{\sigma^2} draws are written); and the part of
#'     \code{bart_machine_convergence_diagnostics} on \eqn{f(x)} at training rows (it can be computed at any rows given);
#'   \item reproducing the random draws of \code{calc_prediction_intervals} exactly (they come from the Java generator);
#'   \item for a model built with \code{impute_missingness_with_rf_impute = TRUE}, predictions on new data, which need the
#'     training data to impute with missForest. The file is still written, with a warning.
#' }
#'
#' @section File format:
#' The file is a list with these components (format version 1; indices are 0-based, as in the Java and C++ engines):
#' \describe{
#'   \item{\code{format}}{The string \code{"bartMachine_export"}.}
#'   \item{\code{format_version}}{The integer 1.}
#'   \item{\code{written_by}}{A list: \code{package}, \code{version} (of bartMachine), \code{R_version}, \code{date}.}
#'   \item{\code{model}}{A list: \code{pred_type} (\code{"regression"} or \code{"classification"}), \code{n} and \code{p}
#'     (rows and model-matrix columns of the training data), \code{num_trees}, \code{num_samples} (the kept posterior
#'     samples, normally \code{num_iterations_after_burn_in}), \code{num_chains}, \code{chains_follow_cores},
#'     \code{num_burn_in}, \code{num_iterations_after_burn_in}.}
#'   \item{\code{response}}{A list: \code{y_min} and \code{y_max} (regression: the range of the training \code{y} as the
#'     engine holds it; \code{NA} for classification),
#'     \code{y_levels} (classification: the levels of \code{y}, the first being the level whose probability is predicted;
#'     \code{NULL} for regression), \code{prob_rule_class}.}
#'   \item{\code{features}}{A list: \code{model_matrix} (a data frame with one row per column of the model matrix, in its
#'     order: \code{name}, \code{kind} one of \code{"numeric"}, \code{"dummy"}, \code{"missing_dummy"},
#'     \code{"rf_imputation"}, \code{source} (the training column, or for a missingness dummy the model-matrix column it
#'     indicates) and \code{level} (the factor level of a dummy, else \code{NA})); \code{training_columns} (a data frame:
#'     \code{name}, \code{class}, \code{is_factor}, \code{is_character}); \code{factor_levels} (a named list with the
#'     levels of each factor or character training column, which give its dummies).}
#'   \item{\code{missing_data}}{A list: \code{use_missing_data}, \code{use_missing_data_dummies_as_covars},
#'     \code{replace_missing_data_with_x_j_bar}, \code{x_j_bar} (a named list, by training column, of the value that
#'     replaces a missing entry: the mean, or the most frequent level of a factor; \code{NULL} if not used),
#'     \code{impute_missingness_with_rf_impute}, \code{impute_missingness_with_x_j_bar_for_lm}.}
#'   \item{\code{trees}}{A list: \code{tree_start} (integer, length \code{num_samples * num_trees + 1}: tree
#'     \code{k = g * num_trees + m}, tree \code{m} of kept sample \code{g}, has its nodes in rows \code{tree_start[k + 1] + 1}
#'     to \code{tree_start[k + 2]} of \code{nodes}, counting R's rows from 1), and \code{nodes}, a data frame with one row
#'     per node: \code{split_attribute} (integer, 0-based model-matrix column, -1 for a leaf), \code{split_value}
#'     (a value at most this goes left), \code{missing_right} (logical: a missing value goes right; \code{NA} for a leaf),
#'     \code{left_child} and \code{right_child} (integer, 0-based position counted from the tree's root, -1 for a leaf)
#'     and \code{leaf_value} (on the scale the trees are fitted on; \code{NA} for a split node). Nodes are in breadth-first
#'     order, the root first.}
#'   \item{\code{samples}}{A data frame with one row per kept sample, in the order of the trees: \code{chain} and
#'     \code{sigsq} (the \eqn{\sigma^2} draw that goes with the sample's trees, on the scale of \code{y}; \code{NA} for
#'     classification).}
#'   \item{\code{in_sample}}{\code{NULL}, or a list of the in-sample statistics of the model (\code{y_hat_train},
#'     \code{residuals}, \code{L1_err_train}, \code{L2_err_train}, \code{PseudoRsq}, \code{rmse_train}; or
#'     \code{p_hat_train}, \code{y_hat_train}, \code{confusion_matrix}, \code{misclassification_error}).}
#'   \item{\code{settings}}{A list of the model's other settings (\code{alpha}, \code{beta}, \code{k}, \code{q}, \code{nu},
#'     \code{mh_prob_steps}, \code{s_sq_y}, \code{sig_sq_est}, \code{cov_prior_vec}, \code{interaction_constraints},
#'     \code{seed}, \code{use_xoshiro}, \code{dispersed_starts}, \code{num_cuts}, ...).}
#' }
#' The posterior draw of sample \code{g} at a row \code{x} of the model matrix is the sum, over the trees of the sample
#' (\code{m = 0, ..., num_trees - 1}, added in that order starting from 0), of the leaf value that \code{x} reaches: from
#' the root, go to the left child if \code{x[split_attribute]} is missing (\code{NA}/\code{NaN}) and \code{missing_right}
#' is \code{FALSE} or if it is at most \code{split_value}, and to the right child otherwise. For regression the draw is
#' then \code{(sum + 0.5) * (y_max - y_min) + y_min}; for classification it is \code{pnorm(sum)}, kept within
#' [1e-14, 1 - 1e-14].
#'
#' @param bart_machine	An object of class ``bartMachine''. A model saved by an earlier release is converted first, as
#'   for prediction (see \code{\link{bart_machine_upgrade}}).
#' @param file			The file to write (by convention ending in \code{.rds}).
#'
#' @return
#' The exported list (invisibly), as written to \code{file}.
#'
#' @seealso
#' \code{\link{bart_machine_upgrade}}, \code{\link{saveRDS}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
#' options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector"))
#' library(bartMachine)
#' X = data.frame(x1 = runif(100), x2 = runif(100))
#' y = 3 * X$x1 + rnorm(100)
#' bart_machine = bartMachine(X, y)
#' file = tempfile(fileext = ".rds")
#' bart_machine_export(bart_machine, file)
#' exported = readRDS(file)
#' str(exported$trees$nodes)
#'
#' #predict from the file alone with the reference implementation
#' ref = new.env()
#' sys.source(system.file("export", "reference_predictor.R", package = "bartMachine"), envir = ref)
#' all.equal(ref$bart_export_predict(exported, X), predict(bart_machine, X))
#' }
#' @export
bart_machine_export = function(bart_machine, file){
	assert_class(bart_machine, "bartMachine")
	assert_string(file)

	bart_machine = check_serialization(bart_machine) #converts a model saved by an older release, and stops if there is no Java object
	java_bart_machine = bart_machine$java_bart_machine
	if (isTRUE(bart_machine$impute_missingness_with_rf_impute)){
		warning("This model was built with impute_missingness_with_rf_impute = TRUE: its predictions on new data impute them ",
			"with missForest together with the training data, which the exported file does not hold, so the file cannot ",
			"be used to predict on new data. Everything else in the file can be used.", call. = FALSE)
	}

	#the kept trees, flattened in Java (one array each, as doubles; the integers are exact)
	flat = lapply(.jcall(java_bart_machine, "[[D", "getKeptTreesFlat", simplify = FALSE), .jevalArray)
	tree_start = as.integer(flat[[1]])
	num_trees = bart_machine$num_trees
	num_samples = (length(tree_start) - 1L) %/% num_trees
	split_attribute = as.integer(flat[[2]])
	is_leaf = split_attribute < 0L
	nodes = data.frame(
		split_attribute = split_attribute,
		split_value = ifelse(is_leaf, NA_real_, flat[[3]]),
		missing_right = ifelse(is_leaf, NA, flat[[4]] == 1),
		left_child = as.integer(flat[[5]]),
		right_child = as.integer(flat[[6]]),
		leaf_value = ifelse(is_leaf, flat[[7]], NA_real_)
	)

	#each kept sample's chain and sigma^2 draw (the draw of the same Gibbs iteration as its trees)
	num_chains = bart_machine_get_num_chains(bart_machine)
	samples_per_chain = ceiling(num_samples / num_chains)
	samples = data.frame(
		chain = as.integer((seq_len(num_samples) - 1) %/% samples_per_chain + 1),
		sigsq = if (bart_machine$pred_type == "regression"){
			.jcall(java_bart_machine, "[D", "getGibbsSamplesSigsqsAfterBurnIn")
		} else {
			rep(NA_real_, num_samples)
		}
	)

	#the range the engine scales the regression trees to, read from Java: models saved by old releases (which sent the
	#data to Java as text) can hold a range that differs in the last digits from that of the y the R object keeps
	y_range = if (bart_machine$pred_type == "regression") .jcall(java_bart_machine, "[D", "getResponseRange") else c(NA_real_, NA_real_)
	response = list(
		y_min = y_range[1],
		y_max = y_range[2],
		y_levels = bart_machine$y_levels,
		prob_rule_class = bart_machine$prob_rule_class
	)

	in_sample_names = if (bart_machine$pred_type == "regression"){
		c("y_hat_train", "residuals", "L1_err_train", "L2_err_train", "PseudoRsq", "rmse_train")
	} else {
		c("p_hat_train", "y_hat_train", "confusion_matrix", "misclassification_error")
	}
	in_sample = if (isTRUE(bart_machine$run_in_sample)) bart_machine[intersect(in_sample_names, names(bart_machine))] else NULL

	setting_names = c("alpha", "beta", "k", "q", "nu", "mh_prob_steps", "s_sq_y", "sig_sq_est", "sig_sq_est_given",
		"cov_prior_vec", "interaction_constraints", "seed", "use_xoshiro", "dispersed_starts", "thin", "num_cuts", "mem_cache_for_speed",
		"flush_indices_to_save_RAM", "serialize", "run_in_sample", "debug_log", "verbose", "num_cores", "covariates_to_permute")
	settings = bart_machine[intersect(setting_names, names(bart_machine))]
	settings$time_to_build_secs = as.numeric(bart_machine$time_to_build, units = "secs")

	export = list(
		format = "bartMachine_export",
		format_version = BART_EXPORT_FORMAT_VERSION,
		written_by = list(
			package = "bartMachine",
			version = as.character(utils::packageVersion("bartMachine")),
			R_version = R.version.string,
			date = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC", usetz = TRUE)
		),
		model = list(
			pred_type = bart_machine$pred_type,
			n = bart_machine$n,
			p = bart_machine$p,
			num_trees = num_trees,
			num_samples = num_samples,
			num_chains = num_chains,
			chains_follow_cores = !isFALSE(bart_machine$chains_follow_cores), #models built before num_chains existed had one chain per core
			num_burn_in = bart_machine$num_burn_in,
			num_iterations_after_burn_in = bart_machine$num_iterations_after_burn_in
		),
		response = response,
		features = export_feature_map(bart_machine),
		missing_data = list(
			use_missing_data = bart_machine$use_missing_data,
			use_missing_data_dummies_as_covars = bart_machine$use_missing_data_dummies_as_covars,
			replace_missing_data_with_x_j_bar = bart_machine$replace_missing_data_with_x_j_bar,
			x_j_bar = if (isTRUE(bart_machine$replace_missing_data_with_x_j_bar)) export_x_j_bar(bart_machine$X) else NULL,
			impute_missingness_with_rf_impute = bart_machine$impute_missingness_with_rf_impute,
			impute_missingness_with_x_j_bar_for_lm = bart_machine$impute_missingness_with_x_j_bar_for_lm
		),
		trees = list(tree_start = tree_start, nodes = nodes),
		samples = samples,
		in_sample = in_sample,
		settings = settings
	)
	saveRDS(export, file, version = 3)
	invisible(export)
}

##private: how each column of the model matrix the trees split on is made from the training data (X), rebuilt the way
##pre_process_training_data builds it: the columns that are not factors (in the order of X), then the dummies of each
##factor or character column (named column_level, in level order), then the rfImpute columns (named column_imp) and the
##missingness dummies (named M_column). Stops if the names do not match the model's, which would be a bug.
export_feature_map = function(bart_machine){
	X = bart_machine$X
	is_character = vapply(X, is.character, logical(1))
	is_factor = vapply(X, is.factor, logical(1))
	categorical = names(X)[is_character | is_factor]
	factor_levels = lapply(categorical, function(column) levels(as.factor(X[[column]])))
	names(factor_levels) = categorical

	non_categorical = setdiff(names(X), categorical)
	map = data.frame(name = non_categorical, kind = rep("numeric", length(non_categorical)), source = non_categorical,
		level = rep(NA_character_, length(non_categorical)), stringsAsFactors = FALSE)
	for (column in categorical){
		levs = factor_levels[[column]]
		map = rbind(map, data.frame(name = paste(column, levs, sep = "_"), kind = "dummy", source = column, level = levs,
			stringsAsFactors = FALSE))
	}
	features = bart_machine$training_data_features_with_missing_features
	if (is.null(features)){
		features = colnames(bart_machine$model_matrix_training_data)[seq_len(bart_machine$p)]
	}
	for (feature in features[-seq_len(nrow(map))]){
		if (startsWith(feature, "M_") && substring(feature, 3) %in% map$name){
			map = rbind(map, data.frame(name = feature, kind = "missing_dummy", source = substring(feature, 3), level = NA_character_,
				stringsAsFactors = FALSE))
		} else if (endsWith(feature, "_imp")){
			map = rbind(map, data.frame(name = feature, kind = "rf_imputation", source = sub("_imp$", "", feature), level = NA_character_,
				stringsAsFactors = FALSE))
		} else {
			stop("Cannot export: the model-matrix column \"", feature, "\" is not made from the training data in a known way.")
		}
	}
	if (!identical(map$name, as.character(features))){
		stop("Cannot export: the columns of the model matrix do not match the training data.")
	}
	rownames(map) = NULL
	list(
		model_matrix = map,
		training_columns = data.frame(name = names(X), class = vapply(X, function(x) class(x)[1], character(1)),
			is_factor = is_factor, is_character = is_character, row.names = NULL, stringsAsFactors = FALSE),
		factor_levels = factor_levels
	)
}

##private: the values that replace missing entries of new data for replace_missing_data_with_x_j_bar, by training column,
##computed as imputeMatrixByXbarjContinuousOrModalForBinary computes them from the training data: the most frequent
##level of a factor, else the mean
export_x_j_bar = function(X){
	replacements = lapply(X, function(x){
		if (is.factor(x)){
			names(which.max(table(x)))
		} else if (is.numeric(x) || is.logical(x)){
			mean(x, na.rm = TRUE)
		} else {
			NA
		}
	})
	names(replacements) = names(X)
	replacements
}
