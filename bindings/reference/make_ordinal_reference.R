# Writes what R gives for the functions that build many ordinal models, and for their partial dependence (bart_ordinal_k_fold_cv() and the functions after it in c/bart.h):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_ordinal_reference.R
# The data are wrappers/data.csv, the predictors x1, x2, g and the response y cut at 0.8 and 1.6 into low < mid < high; the options seed 7, 10 trees, 50 burn-in, 100 samples,
# 2 chains, with 2 cores. ordinal/<name>.txt for the models
#   plain    no other options
#   mixed    linear_covariates = "x2", random_intercepts = "g"
#   cloglog  ordinal_link = "cloglog"
# One line per result, "<name>" and its numbers (%.17g, "nan" for NA), column-major:
#   k_fold.<what>         k_fold_cv(X, y, <options>, k_folds = 3); y_hat: the number of the level, from 0
#   cv.<what>             bartMachineCV(X, y, num_trees_cvs = c(5, 10), k_cvs = c(1, 2) (not cloglog), k_folds = 3): the columns of cv_stats, folds, and prediction, the class
#                         probabilities of the chosen model at the first 9 rows
#   cv_more.<what>        the same with alpha_cvs = c(0.95, 0.5), num_cuts_cvs = list(NULL, 20), cv_chain_share = 0.5, loss_function = "Log"
#   <method>.<what>       the same as cv with search = "random", "halving" or "bayesopt" and search_budget = 4: also trial_<column> of cv_trials
#   cv_flags.<what>       the same as cv with sparse_cvs = c(TRUE, FALSE) and, but for cloglog, sample_k_cvs = c(FALSE, TRUE)
#   test_<what>.<...>     cov_importance_test(model, covariates, num_permutations = 5): fit, permuted_fits, p_value; what: x1, all (no covariates), stop (x1 and x2 for plain and
#                         cloglog, x1 for mixed, with num_permutations = 19, stop_alpha = 0.15) and, for mixed, linear (x2) and groups (g)
#   pd.<what>             pd_plot(model, "x1", levs = c(0.1, 0.5, 0.9)): values, averages (values x draws x levels), latent (values x draws);
#                         pd_linear.<what>: of the linear covariate x2 of mixed
#   inclusion, inclusion_trees   the shares of 3 models with 5 trees (investigate_var_importance()), a row per model, by splits and by trees
#   interactions.mean, .sd       interaction_investigator(num_replicates = 3, num_trees = 5)
#   select.<what>         var_selection_by_permute(num_replicates = 2, num_permutations = 19, num_trees = 5): inclusion, chosen (features x 3 rules, 1 or 0)
#   selection.<what>      var_selection_by_permute_cv(k_folds = 3, num_replicates = 2, num_permutations = 19, num_trees = 5, num_trees_final = 10): error_by_method,
#                         best_method (from 0), important_vars_cv (numbers from 0)
# ordinal/messages.txt: the lines of bartMachineCV(verbose = TRUE) about the settings, each text after a line "== <name>"
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(2)
d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
y = cut(d$y, c(-Inf, 0.8, 1.6, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste("==", name), lines)
internal = function(name) get(name, envir = asNamespace("bartMachine"))
study = function(name, ...) {
	given = list(X, y, ..., num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, verbose = FALSE)
	lines = character(0)
	add = function(what, values) lines <<- c(lines, line(what, values))
	r = do.call(k_fold_cv, c(given, list(num_trees = 10, k_folds = 3)))
	add("k_fold.y_hat", as.integer(r$y_hat) - 1)
	for (what in c("phat", "folds", "misclassification_error", "ranked_probability_score", "brier_score", "log_loss")) add(paste0("k_fold.", what), r[[what]])
	add("k_fold.confusion_matrix", as.matrix(r$confusion_matrix))
	cv = function(...) do.call(bartMachineCV, modifyList(c(given, list(num_trees_cvs = c(5, 10), k_folds = 3), if (name != "cloglog") list(k_cvs = c(1, 2))), list(...)))
	cv_lines = function(what, m) {
		s = m$cv_stats
		colnames(s)[colnames(s) == "% diff with lowest"] = "percent_diff"
		for (column in colnames(s)) add(paste0(what, ".", column), s[, column])
		add(paste0(what, ".folds"), m$folds)
		add(paste0(what, ".prediction"), predict(m, X[1:9, ]))
		for (column in names(m$cv_trials)) add(paste0(what, ".trial_", column), m$cv_trials[[column]])
	}
	cv_lines("cv", cv())
	cv_lines("cv_more", cv(alpha_cvs = c(0.95, 0.5), num_cuts_cvs = list(NULL, 20), cv_chain_share = 0.5, loss_function = "Log"))
	for (method in c("random", "halving", "bayesopt")) cv_lines(method, cv(search = method, search_budget = 4))
	flags = if (name == "cloglog") list(sparse_cvs = c(TRUE, FALSE)) else list(sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE))
	cv_lines("cv_flags", do.call(cv, flags))
	said = function(...) grep("^  bartMachine CV", capture.output(cv(verbose = TRUE, ...)), value = TRUE)
	text(paste0(name, ".cv"), said())
	text(paste0(name, ".cv_random"), said(alpha_cvs = c(0.95, 0.5), num_cuts_cvs = list(NULL, 20), search = "random", search_budget = 3))
	text(paste0(name, ".cv_flags"), do.call(said, flags))

	model = do.call(bartMachine, c(given, list(num_trees = 10)))
	features = model$training_data_features_with_missing_features
	test = function(what, covariates, num_permutations = 5, ...) {
		t = cov_importance_test(model, covariates, num_permutations = num_permutations, plot = FALSE, verbose = FALSE, ...)
		add(paste0("test_", what, ".fit"), t$observed_error_estimate)
		add(paste0("test_", what, ".permuted_fits"), t$permutation_samples_of_error)
		add(paste0("test_", what, ".p_value"), t$pval)
	}
	test("x1", "x1")
	test("all", NULL)
	test("stop", if (name == "mixed") "x1" else c("x1", "x2"), 19, stop_alpha = 0.15)
	pd = function(what, j) {
		p = pd_plot(model, j, levs = c(0.1, 0.5, 0.9), verbose = FALSE)
		add(paste0(what, ".values"), p$x_j_quants)
		add(paste0(what, ".averages"), p$bart_avg_predictions_by_quantile_by_gibbs)
		add(paste0(what, ".latent"), internal("bart_ordinal_partial_dependence_cpp")(model$fit$forest, model$fit$augmented, internal("training_predictors")(model),
			internal("additions_design")(model$additions, internal("training_design")(model))$L, internal("additions_design")(model$additions, internal("training_design")(model))$groups,
			if (what == "pd") match(j, features) - 1L else -1L, if (what == "pd") -1L else 0L, integer(0), as.numeric(p$x_j_quants), 1, 0L, 2L)$latent)
	}
	pd("pd", "x1")
	if (name == "mixed") {
		test("linear", "x2")
		test("groups", "g")
		pd("pd_linear", "x2")
	}
	settings = internal("refit_settings")(model, num_trees = 5)
	add("inclusion", internal("replicate_inclusion_ordinal")(model, settings, 3, FALSE, FALSE))
	add("inclusion_trees", internal("replicate_inclusion_ordinal")(model, settings, 3, TRUE, FALSE))
	i = interaction_investigator(model, num_replicates = 3, num_trees = 5, plot = FALSE, verbose = FALSE)
	add("interactions.mean", i$interaction_counts_avg)
	add("interactions.sd", i$interaction_counts_sd)
	s = var_selection_by_permute(model, num_replicates = 2, num_permutations = 19, num_trees = 5, plot = FALSE, verbose = FALSE)
	add("select.inclusion", s$var_true_props_avg[features])
	add("select.chosen", vapply(c("local", "global_max", "global_se"), function(rule) features %in% s[[paste0("important_vars_", rule, "_names")]], features == ""))
	selected = var_selection_by_permute_cv(model, k_folds = 3, num_replicates = 2, num_permutations = 19, num_trees = 5, num_trees_final = 10, verbose = FALSE)
	errors = internal("cross_validate_selection_ordinal")(model, internal("permutation_settings")(model, 5), internal("refit_settings")(model, num_trees = 10),
		internal("check_or_draw_folds")(NULL, 3, nrow(X), model$seed), 3L, 2, 19, 0.05, FALSE)
	add("selection.error_by_method", errors)
	rules = c("important_vars_local_names", "important_vars_global_max_names", "important_vars_global_se_names")
	add("selection.best_method", match(selected$best_method, rules) - 1)
	add("selection.important_vars_cv", match(sort(selected$important_vars_cv, method = "radix"), features) - 1)
	writeLines(lines, file.path(here, "ordinal", paste0(name, ".txt")), useBytes = TRUE)
}
study("plain")
study("mixed", linear_covariates = "x2", random_intercepts = "g")
study("cloglog", ordinal_link = "cloglog")
writeLines(texts, file.path(here, "ordinal", "messages.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
