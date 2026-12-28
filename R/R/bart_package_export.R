##the version of the format bart_machine_export writes; see inst/export_format.md. Bump it for any change that a reader of
##version 1 would misread (a renamed or removed component, a changed meaning); new components a reader can ignore do not
##need a bump.
BART_EXPORT_FORMAT_VERSION = 1L

#' Export a Model to a Portable File
#'
#' @description
#' Writes everything needed to predict with a bartMachine model and to summarise it, without refitting, to a file in a
#' documented format that does not depend on the version of bartMachine. \code{\link{bart_machine_import}} reads it. Models
#' built by bartMachine >= 2.0 can also simply be saved with \code{\link{saveRDS}}, which keeps everything; the file
#' written here holds no training data (unless asked for), so it is smaller and can be given away, and other software can read it. bartMachine
#' 1.4.5 writes the same format, which is the way to bring models built by bartMachine 1.x to this version.
#'
#' @details
#' The file is an \code{.rds} file (see \code{\link{saveRDS}}) holding a list of plain R objects only (vectors, lists,
#' data frames), so any R session can read it with \code{readRDS()}, with or without bartMachine.
#' It holds:
#' \itemize{
#'   \item the trees of every posterior sample kept after burn-in, as flat arrays: per node the split attribute, split
#'     value, the direction of missing data, the positions of the two children and the leaf value;
#'   \item the draws of \eqn{\sigma^2} that go with the kept trees (regression), and the chain of each kept sample;
#'   \item the response transformation (the range of \code{y} that the trees' leaves are scaled to, for regression; the
#'     levels of \code{y} and \code{prob_rule_class}, for classification);
#'   \item the columns of the training data (names, classes, factor levels) and how each column of the model matrix the
#'     trees split on is made from them (numeric columns, the dummy variables of factors, the missingness dummies);
#'   \item the missing-data settings (and, for models of 1.x that replaced missing entries by means, these);
#'   \item the in-sample statistics of the fit (if \code{run_in_sample} was \code{TRUE}) and the other settings of the model.
#' }
#' The training data themselves (\code{X}, \code{y}) are written only with \code{include_training_data = TRUE}. The model read from such a file can
#' take in new data with \code{\link{bart_machine_update}}. \strong{Such a file holds the raw data of every training row}: do not give it to anyone who
#' may not see them.
#'
#' The format has a version number (component \code{format_version}: 1, or 2, which is version 1 with one optional component: \code{additions} for a model with additions to the sampler such as a linear part, or \code{multiclass} for a multiclass model, see \code{\link{bartMachine_multiclass}}; or 3, which is version 2 of a quantile model); the full schema is in the section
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
#'     \code{plot_y_vs_yhat}, \code{check_assumption_error_normality} and \code{check_assumption_homoskedasticity} (they need the training data);
#'   \item what uses the draws during burn-in or the Metropolis-Hastings acceptances: \code{plot_convergence_diagnostics},
#'     and \code{get_sigsqs(after_burn_in = FALSE)} (only the kept \eqn{\sigma^2} draws are written); and the part of
#'     \code{bart_machine_convergence_diagnostics} on \eqn{f(x)} at training rows (it can be computed at any rows given);
#' }
#'
#' @section File format:
#' The file is a list with these components (format version 1; indices are 0-based, as in the C++ engine):
#' \describe{
#'   \item{\code{format}}{The string \code{"bartMachine_export"}.}
#'   \item{\code{format_version}}{The integer 1, or 2 for a model with additions to the sampler (component \code{additions}) or a multiclass model (component \code{multiclass}), or 3 for a quantile model (as 2, with \code{additions$description$quantile}).}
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
#'     order: \code{name}, \code{kind} one of \code{"numeric"}, \code{"dummy"}, \code{"order"} (with \code{factor_orders}), \code{"missing_dummy"},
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
#'   \item{\code{training_data}}{Only with \code{include_training_data = TRUE}: a list of \code{X} and \code{y} and of what else \code{\link{bart_machine_update}}
#'     needs. Readers can ignore it.}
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
#' @param bart_machine	An object of class ``bartMachine''.
#' @param file			The file to write (by convention ending in \code{.rds}).
#' @param include_training_data	If \code{TRUE}, the file also holds the training data (\code{X} and \code{y}), so that the imported model can be
#'   updated by \code{\link{bart_machine_update}}. For regression and binary classification models without additions to the sampler. The default is \code{FALSE}.
#'
#' @return
#' The exported list (invisibly), as written to \code{file}.
#'
#' @seealso
#' \code{\link{bart_machine_import}}, \code{\link{bart_machine_update}}, \code{\link{saveRDS}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' \dontrun{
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
#' @section Leaves' average responses:
#' A model built with \code{keep_leaf_y_avg = TRUE} (or by bartMachine 2.0 to 2.2) has the average response of every leaf; the export keeps
#' them (\code{trees$leaf_y_avg}, optional, which readers may ignore) and \code{bart_machine_import} restores them, unlike the engine's model
#' file of \code{\link{bart_machine_save}}.
#' @export
bart_machine_export = function(bart_machine, file, include_training_data = FALSE){
	assert_multi_class(bart_machine, c("bartMachine", "bartMachineBCF"))
	assert_string(file)
	assert_flag(include_training_data)
	training = if (include_training_data) training_data_to_update(bart_machine, "bart_machine_export(include_training_data = TRUE)") else NULL

	if (inherits(bart_machine, "bartMachineBCF")){
		export = export_list_bcf(bart_machine)
		saveRDS(export, file, version = 3)
		return(invisible(export))
	}
	check_model(bart_machine, multiclass_ok = TRUE)
	if (models_log_response(bart_machine)){
		bart_machine = with_additions(bart_machine)
	}
	export = if (identical(bart_machine$pred_type, "multiclass")) export_list_multiclass(bart_machine) else export_list(bart_machine)
	export$training_data = training #absent if NULL
	saveRDS(export, file, version = 3)
	invisible(export)
}

##private: the nodes of a forest as the export format lists them
export_nodes = function(forest){
	is_leaf = forest$split_attribute < 0L
	data.frame(
		split_attribute = forest$split_attribute,
		split_value = ifelse(is_leaf, NA_real_, forest$value),
		missing_right = ifelse(is_leaf, NA, forest$missing_right == 1),
		left_child = forest$left_child,
		right_child = ifelse(is_leaf, -1L, forest$left_child + 1L),
		leaf_value = ifelse(is_leaf, forest$value, NA_real_)
	)
}

##private: a forest (compact, as models since 2.3.0 keep it) from the nodes of the export format
import_forest = function(trees, num_trees, p, classification, y_min, y_max){
	nodes = trees$nodes
	is_leaf = nodes$split_attribute < 0L
	if (any(nodes$right_child[!is_leaf] != nodes$left_child[!is_leaf] + 1L)){
		stop("The file is damaged: the two children of a node must be next to each other.", call. = FALSE)
	}
	bart_compact_forest_cpp(list(num_trees = as.integer(num_trees), p = as.integer(p), classification = classification, y_min = y_min, y_max = y_max,
		tree_start = as.integer(trees$tree_start), split_attribute = as.integer(nodes$split_attribute),
		value = ifelse(is_leaf, nodes$leaf_value, nodes$split_value), left_child = as.integer(nodes$left_child),
		missing_right = as.raw(!is_leaf & nodes$missing_right %in% TRUE)))
}

##private: the list that bart_machine_export writes for a regression or classification model (with additions: version 2)
export_list = function(bart_machine){
	check_model(bart_machine)
	forest = forest_arrays(bart_machine)
	num_trees = bart_machine$num_trees
	num_samples = (length(forest$tree_start) - 1L) %/% num_trees
	is_leaf = forest$split_attribute < 0L
	nodes = data.frame(
		split_attribute = forest$split_attribute,
		split_value = ifelse(is_leaf, NA_real_, forest$value),
		missing_right = ifelse(is_leaf, NA, forest$missing_right == 1),
		left_child = forest$left_child,
		right_child = ifelse(is_leaf, -1L, forest$left_child + 1L),
		leaf_value = ifelse(is_leaf, forest$value, NA_real_)
	)

	#each kept sample's chain and sigma^2 draw (the draw of the same Gibbs iteration as its trees)
	num_chains = bart_machine_get_num_chains(bart_machine)
	samples_per_chain = ceiling(num_samples / num_chains)
	regression = bart_machine$pred_type == "regression"
	samples = data.frame(
		chain = as.integer((seq_len(num_samples) - 1) %/% samples_per_chain + 1),
		sigsq = if (regression) bart_machine$fit$kept_sigsqs else rep(NA_real_, num_samples)
	)

	#the range the trees are scaled to
	y_range = if (regression) c(forest$y_min, forest$y_max) else c(NA_real_, NA_real_)
	response = list(
		y_min = y_range[1],
		y_max = y_range[2],
		y_levels = bart_machine$y_levels,
		prob_rule_class = bart_machine$prob_rule_class
	)

	in_sample_names = if (bart_machine$pred_type == "regression"){
		c("y_hat_train", "residuals", "L1_err_train", "L2_err_train", "PseudoRsq", "rmse_train", "check_loss_train", "PseudoR1", "share_below_train")
	} else {
		c("p_hat_train", "y_hat_train", "confusion_matrix", "misclassification_error")
	}
	in_sample = if (isTRUE(bart_machine$run_in_sample)) bart_machine[intersect(in_sample_names, names(bart_machine))] else NULL

	setting_names = c("alpha", "beta", "k", "q", "nu", "mh_prob_steps", "s_sq_y", "sig_sq_est", "sig_sq_est_given",
		"cov_prior_vec", "interaction_constraints", "seed", "dispersed_starts", "thin", "num_cuts", "change_any_node", "sample_k", "num_warm_start", "sparse", "factor_orders", "mem_cache_for_speed",
		"flush_indices_to_save_RAM", "serialize", "run_in_sample", "verbose", "num_cores")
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
		features = if (isTRUE(bart_machine$imported)) bart_machine$exported_features else export_feature_map(bart_machine),
		missing_data = list(
			use_missing_data = bart_machine$use_missing_data,
			use_missing_data_dummies_as_covars = bart_machine$use_missing_data_dummies_as_covars,
			replace_missing_data_with_x_j_bar = !is.null(bart_machine$x_j_bar), #only models imported from 1.x
			x_j_bar = bart_machine$x_j_bar,
			impute_missingness_with_rf_impute = FALSE,
			impute_missingness_with_x_j_bar_for_lm = bart_machine$impute_missingness_with_x_j_bar_for_lm
		),
		#leaf_y_avg (optional, models built with keep_leaf_y_avg = TRUE or by 2.0 to 2.2): the leaves' average responses, which readers may ignore
		trees = c(list(tree_start = forest$tree_start, nodes = nodes), if (length(forest$leaf_y_avg) == sum(is_leaf) && sum(is_leaf) > 0 && #same bits: a count of logicals
			!all(is.na(forest$leaf_y_avg))) list(leaf_y_avg = as.numeric(forest$leaf_y_avg))),
		samples = samples,
		in_sample = in_sample,
		settings = settings
	)
	if (!is.null(bart_machine$additions)){ #version 2: a model with additions to the sampler (2.3.0), see export_format.md
		export$format_version = 2L
		export$additions = list(
			description = c(bart_machine$additions[intersect(c("ordinal", "ordinal_link", "heteroskedastic", "num_variance_trees", "linear", "group", "quantile", "nonparametric_errors"), names(bart_machine$additions))],
				list(censored = !is.null(bart_machine$additions$upper) || isTRUE(bart_machine$additions$censored)),
				if (models_log_response(bart_machine)) list(response_transform = "log")),
			fit = bart_machine$fit$augmented
		)
		if (!is.null(model_quantile(bart_machine))){
			export$format_version = 3L #see quantile_export_as_version_2
		}
		second = bart_machine$fit$second_forest
		if (!is.null(second)){
			leaf = second$split_attribute < 0L
			export$additions$second_trees = list(num_trees = as.integer(second$num_trees), tree_start = second$tree_start, nodes = data.frame(
				split_attribute = second$split_attribute, split_value = ifelse(leaf, NA_real_, second$value), missing_right = ifelse(leaf, NA, second$missing_right == 1),
				left_child = second$left_child, right_child = ifelse(leaf, -1L, second$left_child + 1L), leaf_value = ifelse(leaf, second$value, NA_real_)))
		}
	}
	export
}

##private: the list that bart_machine_export writes for a multiclass model: version 2 with the component "multiclass" (export_format.md).
##The components of version 1 describe the model matrix that all forests split on; "trees" holds the first forest
export_list_multiclass = function(bart_machine){
	fit = bart_machine$fit
	y_levels = bart_machine$y_levels
	binary = export_list(c(bart_machine[setdiff(names(bart_machine), c("fit", "pred_type", "run_in_sample", "additions"))],
		list(fit = list(forest = fit$forests[[1]], kept_sigsqs = NULL), pred_type = "classification", run_in_sample = FALSE)))
	binary$format_version = 2L
	binary$model$pred_type = "multiclass"
	binary$response = list(y_min = NA_real_, y_max = NA_real_, y_levels = y_levels, prob_rule_class = NA_real_)
	in_sample_names = c("p_hat_train", "y_hat_train", "confusion_matrix", "misclassification_error")
	binary$in_sample = if (isTRUE(bart_machine$run_in_sample)) bart_machine[intersect(in_sample_names, names(bart_machine))] else NULL
	binary$settings$run_in_sample = bart_machine$run_in_sample
	forests = lapply(fit$forests, function(f){
		arrays = if (is.null(f$bytes)) f else bart_forest_arrays_cpp(f)
		list(tree_start = arrays$tree_start, nodes = export_nodes(arrays))
	})
	binary$multiclass = list(
		method = bart_machine$multiclass_method,
		class_labels = y_levels,
		forest_class = y_levels[fit$forest_class + 1L],
		last_class = if (fit$last_class >= 0) y_levels[fit$last_class + 1L] else NULL,
		class_order = bart_machine$class_order,
		reference_class = bart_machine$reference_class,
		probit_num_mc = bart_machine$probit_num_mc,
		forests = forests,
		covariances = fit$covariances
	)
	binary
}

##private: how each column of the model matrix the trees split on is made from the training data (X), rebuilt the way
##pre_process_training_data builds it: the columns that are not factors (in the order of X), then the dummies of each
##factor or character column (named column_level, in level order), then the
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
	features = bart_machine$training_data_features_with_missing_features
	if (is.null(features)){
		features = colnames(bart_machine$model_matrix_training_data)[seq_len(bart_machine$p)]
	}
	level_places = list()
	for (column in categorical){
		levs = factor_levels[[column]]
		orders = paste(column, "order", seq_len(max(0L, bart_machine$factor_orders)), sep = "_")
		if (length(orders) > 0 && orders[1] %in% features){
			map = rbind(map, data.frame(name = orders, kind = "order", source = column, level = as.character(seq_along(orders)), stringsAsFactors = FALSE))
			one_of_each = setNames(data.frame(factor(levs, levels = levs)), column)
			level_places[[column]] = matrix(data_to_model_matrix(one_of_each, FALSE, orders)$data, length(levs), dimnames = list(levs, orders))
			next
		}
		map = rbind(map, data.frame(name = paste(column, levs, sep = "_"), kind = "dummy", source = column, level = levs,
			stringsAsFactors = FALSE))
	}
	for (feature in features[-seq_len(nrow(map))]){
		if (startsWith(feature, "M_") && substring(feature, 3) %in% map$name){
			map = rbind(map, data.frame(name = feature, kind = "missing_dummy", source = substring(feature, 3), level = NA_character_,
				stringsAsFactors = FALSE))
		} else {
			stop("Cannot export: the model-matrix column \"", feature, "\" is not made from the training data in a known way.")
		}
	}
	if (!identical(map$name, as.character(features))){
		stop("Cannot export: the columns of the model matrix do not match the training data.")
	}
	rownames(map) = NULL
	c(list(
		model_matrix = map,
		training_columns = data.frame(name = names(X), class = vapply(X, function(x) class(x)[1], character(1)),
			is_factor = is_factor, is_character = is_character, row.names = NULL, stringsAsFactors = FALSE),
		factor_levels = factor_levels
	), if (length(level_places) > 0) list(level_places = level_places))
}

#' Import a Model Written by bart_machine_export
#'
#' @description
#' Reads a file written by \code{\link{bart_machine_export}}, by this version or by bartMachine 1.4.5, into a model that
#' predicts and summarises without refitting. This is how to keep models built by bartMachine 1.x, whose saved Java objects
#' this version cannot read: export them with bartMachine 1.4.5 and import the files here.
#'
#' @details
#' The predictions, posterior draws, credible intervals, variable inclusion counts and \eqn{\sigma^2} draws of the kept
#' samples are those of the exported model. (The posterior means of \code{predict} can differ from those of bartMachine 1.x
#' in the last digits, since 1.x added up the draws in as many parts as it had cores.)
#'
#' The file holds no training data, unless it was written with \code{include_training_data = TRUE}, which is for \code{\link{bart_machine_update}} only. So these need the model to be built again: anything that refits it or uses its training
#' data (\code{\link{k_fold_cv}}, \code{\link{var_selection_by_permute}}, \code{\link{cov_importance_test}},
#' \code{\link{investigate_var_importance}}, \code{\link{interaction_investigator}} with new builds,
#' \code{\link{rmse_by_num_trees}}, \code{\link{bartMachineArr}}, \code{\link{pd_plot}}, \code{\link{plot_y_vs_yhat}} without test
#' data, \code{\link{check_assumption_error_normality}}, \code{\link{node_prediction_training_data_indices}},
#' \code{\link{get_projection_weights}}, the diagnostics of \eqn{f(x)} at training rows) and what concerns the burn-in
#' (\code{\link{plot_convergence_diagnostics}}, \code{get_sigsqs(after_burn_in = FALSE)}).
#' \code{\link{extract_raw_node_data}} gives the trees without the numbers of training records in the nodes.
#'
#' A model that 1.x built with \code{impute_missingness_with_rf_impute = TRUE} can be summarised but cannot predict on new
#' data, as that needs the training data.
#'
#' @param file			The file to read, or the list that \code{\link{readRDS}} gives for it.
#'
#' @return
#' An object of class ``bartMachine''. It can be saved with \code{\link{saveRDS}} and exported again.
#'
#' @seealso
#' \code{\link{bart_machine_export}}
#'
#' @author
#' Adam Kapelner
#'
#' @examples
#' X = data.frame(x1 = runif(100), x2 = runif(100))
#' y = 3 * X$x1 + rnorm(100)
#' bart_machine = bartMachine(X, y, num_trees = 10, verbose = FALSE)
#' file = tempfile(fileext = ".rds")
#' bart_machine_export(bart_machine, file)
#' imported = bart_machine_import(file)
#' all.equal(predict(imported, X), predict(bart_machine, X))
#' @export
bart_machine_import = function(file){
	if (!is.list(file)){
		assert_string(file)
		file = readRDS(file)
	}
	exported = file
	if (!is.list(exported) || !identical(exported$format, "bartMachine_export")){
		stop("This is not a file written by bart_machine_export().", call. = FALSE)
	}
	exported = quantile_export_as_version_2(exported)
	if (!(as.integer(exported$format_version) %in% c(BART_EXPORT_FORMAT_VERSION, 2L))){
		stop("The file has version ", exported$format_version, " of the export format, but this version of bartMachine reads versions ",
			BART_EXPORT_FORMAT_VERSION, ", 2 and 3 only.", call. = FALSE)
	}
	#version 2 is version 1 with optional components: "additions" (additions to the sampler) or "multiclass", not both
	if (identical(as.integer(exported$format_version), 2L)){
		if (!is.null(exported$additions) && !is.null(exported$multiclass)){
			stop("The file has both \"additions\" and \"multiclass\", which this version of bartMachine cannot combine.", call. = FALSE)
		}
		if (is.null(exported$additions) && is.null(exported$multiclass)){
			stop("The file has version 2 of the export format but neither \"additions\" nor \"multiclass\".", call. = FALSE)
		}
		if (!is.null(exported$multiclass)){
			return(import_multiclass(exported))
		}
		if (isTRUE(exported$additions$description$bcf)){
			return(import_bcf(exported))
		}
	}
	for (component in c("model", "response", "features", "missing_data", "trees", "samples", "settings")){
		if (is.null(exported[[component]])){
			stop("The file is incomplete: it has no \"", component, "\".", call. = FALSE)
		}
	}
	model = exported$model
	missing_data = exported$missing_data
	settings = exported$settings
	nodes = exported$trees$nodes
	regression = model$pred_type == "regression"
	is_leaf = nodes$split_attribute < 0L
	if (any(nodes$right_child[!is_leaf] != nodes$left_child[!is_leaf] + 1L)){
		stop("The file is damaged: the two children of a node must be next to each other.", call. = FALSE)
	}
	forest = list(
		num_trees = as.integer(model$num_trees),
		p = as.integer(model$p),
		classification = !regression,
		y_min = if (regression) exported$response$y_min else 0,
		y_max = if (regression) exported$response$y_max else 1,
		tree_start = as.integer(exported$trees$tree_start),
		split_attribute = as.integer(nodes$split_attribute),
		value = ifelse(is_leaf, nodes$leaf_value, nodes$split_value),
		left_child = as.integer(nodes$left_child),
		missing_right = as.raw(!is_leaf & nodes$missing_right %in% TRUE)
	)
	#the leaves' average responses, if the file has them (optional "trees$leaf_y_avg"); else extract_raw_node_data gives y_avg = NA
	if (!is.null(exported$trees$leaf_y_avg)){
		if (length(exported$trees$leaf_y_avg) != sum(is_leaf)){ #same bits: a count of logicals
			stop("The file is damaged: trees$leaf_y_avg must have a number per leaf.", call. = FALSE)
		}
		forest$leaf_y_avg = as.numeric(exported$trees$leaf_y_avg)
	}
	forest = bart_compact_forest_cpp(forest) #stops if the arrays are not trees; keeps them as models built since 2.3.0 do

	map = exported$features$model_matrix
	features = map$name
	#a data frame without rows stands in for the training data: new data are made into the model matrix by its columns
	training = exported$features$training_columns
	X = lapply(seq_len(nrow(training)), function(j){
		if (training$is_factor[j]){
			factor(character(0), levels = exported$features$factor_levels[[training$name[j]]])
		} else if (training$is_character[j]){
			character(0)
		} else {
			numeric(0)
		}
	})
	names(X) = training$name
	X = as.data.frame(X, stringsAsFactors = FALSE, optional = TRUE)
	is_missing_dummy = map$kind == "missing_dummy"

	seed = settings$seed
	training_data = exported$training_data
	if (!is.null(training_data) && (!is.data.frame(training_data$X) || length(training_data$y) != nrow(training_data$X) || nrow(training_data$X) != model$n)){
		stop("The file is damaged: its training data do not fit the model.", call. = FALSE)
	}
	bart_machine = c(list(
		fit = list(
			forest = forest,
			sigsqs = NULL,
			num_leaves = NULL,
			kept_sigsqs = if (regression) exported$samples$sigsq else rep(1, model$num_samples),
			mh_record = NULL,
			id = bart_fresh_id_cpp()
		),
		engine_settings = list(k = settings$k, num_trees = as.integer(model$num_trees), seed = if (is.null(seed)) NULL else as.integer(seed)),
		imported = TRUE,
		exported_features = exported$features,
		written_by = exported$written_by,
		training_data_features = if (isTRUE(missing_data$use_missing_data)) features[!is_missing_dummy] else features,
		training_data_features_with_missing_features = features,
		X = X,
		y_levels = exported$response$y_levels,
		prob_rule_class = exported$response$prob_rule_class,
		x_j_bar = if (isTRUE(missing_data$replace_missing_data_with_x_j_bar)) missing_data$x_j_bar else NULL,
		imputed_with_rf = isTRUE(missing_data$impute_missingness_with_rf_impute),
		use_missing_data = missing_data$use_missing_data,
		use_missing_data_dummies_as_covars = missing_data$use_missing_data_dummies_as_covars,
		impute_missingness_with_x_j_bar_for_lm = missing_data$impute_missingness_with_x_j_bar_for_lm,
		num_gibbs = model$num_burn_in + model$num_iterations_after_burn_in,
		time_to_build = as.difftime(if (is.null(settings$time_to_build_secs)) NA_real_ else settings$time_to_build_secs, units = "secs")
	), model[setdiff(names(model), c("num_samples"))], settings[setdiff(names(settings), c("time_to_build_secs", names(model)))], exported$in_sample)
	bart_machine = bart_machine[!duplicated(names(bart_machine))]
	if (is.null(bart_machine$run_in_sample)){
		bart_machine$run_in_sample = !is.null(exported$in_sample)
	}
	if (identical(as.integer(exported$format_version), 2L) && !is.null(exported$additions)){ #a model with additions to the sampler
		if (is.null(exported$additions$fit)){
			stop("The file is incomplete: it has no \"additions\".", call. = FALSE)
		}
		bart_machine$additions = exported$additions$description
		bart_machine$fit$augmented = exported$additions$fit
		if (!is.null(bart_machine$additions$response_transform)){
			if (!identical(bart_machine$additions$response_transform, "log")){
				stop("The model has the response_transform \"", bart_machine$additions$response_transform, "\", which this version of bartMachine does not know.", call. = FALSE)
			}
			bart_machine$response_transform = "log"
			bart_machine$additions$response_transform = NULL
			if (censoring_only(bart_machine$additions)){ #no additions: it predicts from its trees and sigma^2 alone
				bart_machine$additions = NULL
				bart_machine$fit$augmented = NULL
			}
		}
		second = exported$additions$second_trees
		if (!is.null(second)){
			leaf = second$nodes$split_attribute < 0L
			bart_machine$fit$second_forest = list(num_trees = second$num_trees, p = as.integer(model$p), classification = FALSE, y_min = -0.5, y_max = 0.5,
				tree_start = as.integer(second$tree_start), split_attribute = as.integer(second$nodes$split_attribute),
				value = ifelse(leaf, second$nodes$leaf_value, second$nodes$split_value), left_child = as.integer(second$nodes$left_child),
				missing_right = as.raw(!leaf & second$nodes$missing_right %in% TRUE))
			bart_tree_shapes_cpp(bart_machine$fit$second_forest)
		}
	}
	bart_machine$training_data = training_data #only for bart_machine_update(); absent if NULL
	class(bart_machine) = "bartMachine"
	bart_machine
}

##private: a multiclass model from a file of version 2 with the component "multiclass"
import_multiclass = function(exported){
	mc = exported$multiclass
	method = mc$method
	if (!isTRUE(method %in% MULTICLASS_METHODS)){
		stop("The file has an unknown multiclass method \"", method, "\".", call. = FALSE)
	}
	y_levels = mc$class_labels
	#the model matrix and the settings as for a binary model of the first forest
	first = exported
	first$format_version = BART_EXPORT_FORMAT_VERSION
	first$multiclass = NULL
	first$model$pred_type = "classification"
	first$response = list(y_min = NA_real_, y_max = NA_real_, y_levels = y_levels[1 : 2], prob_rule_class = 0.5)
	first$in_sample = NULL
	bart_machine = bart_machine_import(first)
	sequential = method == "sequential"
	forests = lapply(mc$forests, import_forest, num_trees = exported$model$num_trees, p = exported$model$p, classification = sequential,
		y_min = if (sequential) 0 else -0.5, y_max = if (sequential) 1 else 0.5)
	bart_machine$fit = list(method = method, num_classes = length(y_levels), forests = forests,
		forest_class = match(mc$forest_class, y_levels) - 1L,
		last_class = if (is.null(mc$last_class)) -1L else match(mc$last_class, y_levels) - 1L,
		covariances = mc$covariances, id = bart_fresh_id_cpp())
	bart_machine$pred_type = "multiclass"
	bart_machine$multiclass_method = method
	bart_machine$y_levels = y_levels
	bart_machine$class_order = mc$class_order
	bart_machine$reference_class = mc$reference_class
	bart_machine$probit_num_mc = mc$probit_num_mc
	bart_machine$run_in_sample = !is.null(exported$in_sample)
	bart_machine$p_hat_train = NULL
	bart_machine$y_hat_train = NULL
	bart_machine$confusion_matrix = NULL
	bart_machine$misclassification_error = NULL
	bart_machine = c(bart_machine, exported$in_sample)
	class(bart_machine) = "bartMachine"
	bart_machine
}
