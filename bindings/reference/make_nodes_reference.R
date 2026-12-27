# Writes what R gives for the reference models of regression/ and classification/ through the functions of the C interface added in 2.3.0
# (bart_ols_residuals(), bart_model_matrix(), bart_projection_weights(), bart_same_leaf(), bart_node_table(), bart_permutation_test_ex()):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_nodes_reference.R
# The models are those of options.txt with keep_leaf_y_avg = TRUE (which changes no draw), so that the node tables have y_avg and the posterior
# means. nodes/<regression|classification>.txt: one line per result, "<name>" and its numbers (%.17g, "nan" for NA), column-major:
#   ols_residuals             what linearity_test(X = X, y = y) builds its model of (n)
#   model_matrix              dummify_data(X) (n x p)
#   projection_weights        get_projection_weights(model, X[1:9, ]) (9 x n; the first 9 rows have every level of group: R codes a missing
#                             level of new data as missing in the indicators of the levels the new data have only)
#   same_leaf_counts          the sum over the training rows of node_prediction_training_data_indices(model, X[1:9, ]) (9 x samples x trees)
#   same_leaf_samples_1_2     that array for the first two samples (9 x 2 x trees x n)
#   nodes_<g>.<column>        extract_raw_node_data(model, g) for g = 1 and 40, a row per node as bart_node_table() orders and names them
#   permutation.<what>        regression only: cov_importance_test(model, covariates = "x2", num_permutations = 19, stop_alpha = 0.2): stop_after,
#                             fit (the observed pseudo R^2), permuted_fits (as many as were made: all, x2 matters) and p_value
# nodes/linearity.txt: linearity_test(X = <x1, x2, g of wrappers/data.csv>, y = end_time, seed = 11, num_trees = 10, num_burn_in = 50,
# num_samples = 100, num_chains = 2, num_permutations = 19, stop_alpha = 0.2), where end_time does not depend on the covariates, so that the
# test stops early: ols_residuals (80), and as above stop_after, fit, permuted_fits (of the sign-flip null draws, bart_linearity_test()) and
# p_value (permutation.<what>)
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(1)
data_of = function(name) {
	d = read.csv(file.path(here, name, "data.csv"), stringsAsFactors = TRUE, na.strings = "")
	list(X = d[, c("x1", "x2", "group")], y = d$y)
}
line = function(name, values) {
	values = as.numeric(values)
	text = ifelse(is.na(values), "nan", sprintf("%.17g", values))
	paste(c(name, text), collapse = " ")
}
# extract_raw_node_data's nested lists as columns, the nodes of a tree by their position (string_id "tree<m>_node<i>")
node_columns = function(model, g) {
	rows = list()
	walk = function(node, tree) {
		position = as.integer(sub(".*_node", "", node$string_id))
		left = if (node$isLeaf) NA else as.integer(sub(".*_node", "", node$left$string_id))
		rows[[length(rows) + 1]] <<- c(tree = tree - 1, node = position, depth = node$depth, is_leaf = as.numeric(node$isLeaf), left = left,
			split_feature = node$splitAttributeM, split_value = node$splitValue, missing_right = as.numeric(node$sendMissingDataRight),
			leaf_value = node$y_pred, num_records = node$n_eta, y_avg = node$y_avg, posterior_mean = node$posterior_mean,
			posterior_variance = node$posterior_var)
		if (!node$isLeaf) {
			walk(node$left, tree)
			walk(node$right, tree)
		}
	}
	trees = extract_raw_node_data(model, g)
	for (m in seq_along(trees)) {
		walk(trees[[m]], m)
	}
	table = do.call(rbind, rows)
	table[order(table[, "tree"], table[, "node"]), , drop = FALSE]
}
write_reference = function(name, model, X, y, permutation = FALSE) {
	lines = c(
		line("ols_residuals", bartMachine:::bart_ols_residuals_cpp(unname(bartMachine:::pre_process_training_data(X)$data), as.numeric(y))),
		line("model_matrix", as.matrix(dummify_data(X))),
		line("projection_weights", get_projection_weights(model, X[1:9, ])))
	same = node_prediction_training_data_indices(model, X[1:9, ])
	lines = c(lines, line("same_leaf_counts", apply(same, 1:3, sum)), line("same_leaf_samples_1_2", same[, 1:2, , , drop = FALSE]))
	for (g in c(1, 40)) {
		table = node_columns(model, g)
		for (column in colnames(table)) {
			lines = c(lines, line(paste0("nodes_", g, ".", column), table[, column]))
		}
	}
	if (permutation) {
		test = cov_importance_test(model, covariates = "x2", num_permutations = 19, plot = FALSE, verbose = FALSE, stop_alpha = 0.2)
		lines = c(lines, line("permutation.stop_after", floor(0.2 * 20 + 1e-8)), line("permutation.fit", test$observed_error_estimate),
			line("permutation.permuted_fits", test$permutation_samples_of_error), line("permutation.p_value", test$pval))
	}
	dir.create(file.path(here, "nodes"), showWarnings = FALSE)
	writeLines(lines, file.path(here, "nodes", paste0(name, ".txt")), useBytes = TRUE)
}
small = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, keep_leaf_y_avg = TRUE, verbose = FALSE)
r = data_of("regression")
write_reference("regression", do.call(bartMachine, c(list(r$X, r$y, seed = 11), small)), r$X, r$y, permutation = TRUE)
k = data_of("classification")
missing = list(seed = 12, use_missing_data = TRUE, missing_indicators = TRUE)
write_reference("classification", do.call(bartMachine, c(list(k$X, factor(k$y, levels = c(1, 0))), missing, small)), k$X, k$y)
w = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE, na.strings = "")
X = w[, c("x1", "x2", "g")]
test = linearity_test(X = X, y = w$end_time, seed = 11, num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2,
	num_permutations = 19, plot = FALSE, verbose = FALSE, stop_alpha = 0.2)
writeLines(c(line("ols_residuals", bartMachine:::bart_ols_residuals_cpp(unname(bartMachine:::pre_process_training_data(X)$data), w$end_time)),
	line("permutation.stop_after", floor(0.2 * 20 + 1e-8)), line("permutation.fit", test$observed_error_estimate),
	line("permutation.permuted_fits", test$permutation_samples_of_error), line("permutation.p_value", test$pval)),
	file.path(here, "nodes", "linearity.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
