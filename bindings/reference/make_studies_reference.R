# Writes what R gives for the functions of the C interface added in 2.3.0 for messages, cross-validation, the search for hyperparameters, variable
# selection by cross-validation, tree counts, split probabilities, the scaled projection weights and the diagnostics of multiclass models:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_studies_reference.R
# The data and models are those of regression/, classification/ and multiclass/ (options.txt). studies/<regression|classification|multiclass>.txt: one line
# per result, "<name>" and its numbers (%.17g, "nan" for NA), column-major. studies/messages.txt: texts, each after a line "== <name>".
#   k_fold.<what>         k_fold_cv(X, y, <options>, k_folds = 5); k_fold_one_chain.<what>: without num_chains, where a regression's folds have one chain
#   cv.<what>             bartMachineCV(X, y, num_trees_cvs = c(5, 10), k_cvs = c(2, 3), nu_q_cvs = list(c(3, 0.9), c(10, 0.75)) (regression only),
#                         k_folds = 3): the columns of cv_stats, folds, and prediction, that of the chosen model at the first 9 rows
#   cv_more.<what>        the same with alpha_cvs = c(0.95, 0.5), num_cuts_cvs = list(NULL, 20), cv_chain_share = 0.5 (classification: loss_function = "Log")
#   <method>.<what>       the same as cv with search = "random", "halving" or "bayesopt" and search_budget = 6: also trial_<column> of cv_trials
#   cv_flags.<what>       the same as cv with sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE); flags_random.<what>: with search = "random",
#                         search_budget = 2 too (its text in messages.txt: with num_cuts_cvs = list(NULL, 20) and no budget)
#   regression only: k_fold_density.<what>, k_fold of loss_function = "log_density"; k_fold_hetero.<what>, the same with heteroskedastic = TRUE and
#                         num_variance_trees = 5; cv_density.<what>, cv with loss_function =
#                         "log_density"; density_bayesopt.<what>, that with search = "bayesopt", search_budget = 6; cv_hetero.<what>, cv with
#                         heteroskedastic_cvs = c(FALSE, TRUE), num_variance_trees = 5; hetero_random.<what>, that with search = "random", search_budget = 2 and
#                         loss_function = "rmse"; k_fold_hetero_prior.<what> and cv_hetero_prior.<what>, k_fold_hetero and cv_hetero with variance_prior_sd = 0.5; cv_all_hetero.<what>, cv with heteroskedastic = TRUE, num_variance_trees = 5. The texts of cv_hetero and hetero_random are in messages.txt
#   select.<what>         var_selection_by_permute(model, num_replicates = 2, num_permutations = 39, num_trees = 10): inclusion, chosen (features x 3 rules, 1 or 0),
#                         local_cutoffs, global_max_cutoff, global_se_cutoffs
#   selection.<what>      var_selection_by_permute_cv(model, k_folds = 3, num_replicates = 2, num_permutations = 39, num_trees = 10, num_trees_final = 10):
#                         error_by_method, best_method (from 0), important_vars_cv (numbers from 0)
#   tree_counts, tree_shares, split_shares, split_probs, split_concentrations   of the model (get_var_counts_over_chain(), get_var_props_over_chain(), fit$...)
#   scaled_weights        get_projection_weights(model, X[1:9, ], regression_kludge = TRUE), equal to about 12 digits only
# multiclass: convergence_<method>.<what>, bart_machine_convergence_diagnostics(model, num_rows = 4, verbose = FALSE) (and its print() in messages.txt),
# and cv.<what>, bartMachineCV(X, y, num_trees_cvs = c(5, 10), k_cvs = c(1, 2), k_folds = 3, sample_k = FALSE)
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(2)
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste("==", name), lines)
data_of = function(name) {
	d = read.csv(file.path(here, name, "data.csv"), stringsAsFactors = TRUE, na.strings = "")
	list(X = d[, setdiff(names(d), "y")], y = d$y)
}
cv_lines = function(name, m, X) {
	s = m$cv_stats
	colnames(s)[colnames(s) == "% diff with lowest"] = "percent_diff"
	out = c(vapply(colnames(s), function(column) line(paste0(name, ".", column), s[, column]), ""), line(paste0(name, ".folds"), m$folds),
		line(paste0(name, ".prediction"), predict(m, X[1:9, ])))
	for (column in names(m$cv_trials)) {
		out = c(out, line(paste0(name, ".trial_", column), m$cv_trials[[column]]))
	}
	out
}
fold_lines = function(name, r) {
	r$y_hat = if (is.null(r$phat)) r$y_hat else r$phat
	what = intersect(c("y_hat", "folds", "L1_err", "L2_err", "rmse", "PseudoRsq", "confusion_matrix", "misclassification_error", "brier_score", "log_loss", "log_density",
		"pointwise_log_density"), names(r))
	vapply(what, function(w) line(paste0(name, ".", w), r[[w]]), "")
}
small = list(num_burn_in = 50, num_samples = 100)
study = function(name, X, y, options, regression) {
	call = function(f, ...) do.call(f, c(list(X, y), options, small, list(...)))
	grid = c(list(num_trees_cvs = c(5, 10), k_cvs = c(2, 3), k_folds = 3, num_chains = 2, verbose = FALSE), if (regression) list(nu_q_cvs = list(c(3, 0.9), c(10, 0.75))))
	cv = function(...) do.call(call, c(list(bartMachineCV), grid, list(...)))
	lines = c(fold_lines("k_fold", call(k_fold_cv, num_trees = 10, num_chains = 2, k_folds = 5)),
		fold_lines("k_fold_one_chain", call(k_fold_cv, num_trees = 10, k_folds = 5)), cv_lines("cv", cv(), X))
	more = list(alpha_cvs = c(0.95, 0.5), num_cuts_cvs = list(NULL, 20), cv_chain_share = 0.5)
	lines = c(lines, cv_lines("cv_more", do.call(cv, c(more, if (!regression) list(loss_function = "Log"))), X))
	for (method in c("random", "halving", "bayesopt")) {
		lines = c(lines, cv_lines(method, cv(search = method, search_budget = 6), X))
	}
	flags = list(sample_k_cvs = c(FALSE, TRUE), sparse_cvs = c(TRUE, FALSE))
	lines = c(lines, cv_lines("cv_flags", do.call(cv, flags), X), cv_lines("flags_random", do.call(cv, c(flags, search = "random", search_budget = 2)), X))
	noise = list(heteroskedastic_cvs = c(FALSE, TRUE), num_variance_trees = 5)
	if (regression) {
		fold_density = function(...) call(k_fold_cv, num_trees = 10, num_chains = 2, k_folds = 5, loss_function = "log_density", ...)
		hetero = list(heteroskedastic = TRUE, num_variance_trees = 5)
		lines = c(lines, fold_lines("k_fold_density", fold_density()), fold_lines("k_fold_hetero", do.call(fold_density, hetero)),
			fold_lines("k_fold_hetero_prior", do.call(fold_density, c(hetero, variance_prior_sd = 0.5))), cv_lines("cv_hetero_prior", do.call(cv, c(noise, variance_prior_sd = 0.5)), X),
			cv_lines("cv_density", cv(loss_function = "log_density"), X),
			cv_lines("density_bayesopt", cv(loss_function = "log_density", search = "bayesopt", search_budget = 6), X), cv_lines("cv_hetero", do.call(cv, noise), X),
			cv_lines("hetero_random", do.call(cv, c(noise, search = "random", search_budget = 2, loss_function = "rmse")), X),
			cv_lines("cv_all_hetero", do.call(cv, hetero), X))
	}
	model = call(bartMachine, num_trees = 10, num_chains = 2, verbose = FALSE)
	features = model$training_data_features_with_missing_features
	props = bartMachine:::bart_permuted_inclusion_cpp(bartMachine:::training_predictors(model), bartMachine:::engine_response(model),
		bartMachine:::permutation_settings(model, 10), bartMachine:::prior_variance_settings(model), 2L, 39L, 2L, FALSE)
	cutoffs = bartMachine:::bart_select_variables_cpp(props, 0.05)
	s = var_selection_by_permute(model, num_replicates = 2, num_permutations = 39, num_trees = 10, plot = FALSE, verbose = FALSE)
	stopifnot(identical(unname(s$var_true_props_avg[features]), props[1, ]))
	chosen = vapply(c("local", "global_max", "global_se"), function(rule) features %in% s[[paste0("important_vars_", rule, "_names")]], features == "")
	lines = c(lines, line("select.inclusion", props[1, ]), line("select.chosen", chosen), line("select.local_cutoffs", cutoffs$local_cutoff),
		line("select.global_max_cutoff", cutoffs$global_max_cutoff),
		line("select.global_se_cutoffs", cutoffs$permuted_mean + cutoffs$global_se_constant * pmax(cutoffs$permuted_se, cutoffs$se_floor)))
	selected = var_selection_by_permute_cv(model, k_folds = 3, num_replicates = 2, num_permutations = 39, num_trees = 10, num_trees_final = 10, verbose = FALSE)
	folds = bartMachine:::check_or_draw_folds(NULL, 3, nrow(X), model$seed)
	errors = bartMachine:::bart_cross_validate_selection_cpp(bartMachine:::training_predictors(model), bartMachine:::engine_response(model),
		bartMachine:::permutation_settings(model, 10), bartMachine:::refit_settings(model, num_trees = 10), bartMachine:::prior_variance_settings(model),
		folds, 3L, 2L, 39L, 0.05, model$prob_rule_class, 2L, FALSE)
	features = model$training_data_features_with_missing_features
	rules = c("important_vars_local_names", "important_vars_global_max_names", "important_vars_global_se_names")
	lines = c(lines, line("selection.error_by_method", errors), line("selection.best_method", match(selected$best_method, rules) - 1),
		line("selection.important_vars_cv", match(sort(selected$important_vars_cv, method = "radix"), features) - 1),
		line("tree_counts", get_var_counts_over_chain(model, "trees")), line("tree_shares", get_var_props_over_chain(model, "trees")),
		line("split_shares", get_var_props_over_chain(model, "splits")), line("split_probs", model$fit$split_probs),
		line("split_concentrations", model$fit$split_concentrations))
	if (regression) {
		lines = c(lines, line("scaled_weights", get_projection_weights(model, X[1:9, ], regression_kludge = TRUE)))
	}
	#the messages: what is printed up to the line "Now building", and the lines of the cross-validation
	said = function(expression) capture.output(expression)
	before = function(x) x[seq_len(grep("^Now building", x)[1])]
	messages = function(what, ...) text(paste0(name, ".", what), before(said(do.call(bartMachine, c(list(X, y), options, small, list(verbose = TRUE), list(...))))))
	messages("fit", num_trees = 10)
	messages("fit_all", num_trees = 7, dispersed_starts = TRUE, thin = 2, num_cuts = 20, sig_sq_est = if (regression) 2 else NULL)
	cv_said = function(...) {
		x = said(do.call(call, c(list(bartMachineCV), modifyList(grid, list(verbose = TRUE)), list(...))))
		grep("^  bartMachine CV", x, value = TRUE)
	}
	text(paste0(name, ".cv"), cv_said())
	text(paste0(name, ".cv_random"), cv_said(alpha_cvs = c(0.95, 0.5), num_cuts_cvs = list(NULL, 20), search = "random", search_budget = 3))
	text(paste0(name, ".cv_flags"), do.call(cv_said, flags))
	text(paste0(name, ".flags_random"), do.call(cv_said, c(flags, list(num_cuts_cvs = list(NULL, 20), search = "random"))))
	if (regression) {
		text(paste0(name, ".cv_hetero"), do.call(cv_said, noise))
		text(paste0(name, ".hetero_random"), do.call(cv_said, c(noise, list(num_cuts_cvs = list(NULL, 20), search = "random", loss_function = "rmse"))))
	}
	writeLines(lines, file.path(here, "studies", paste0(name, ".txt")), useBytes = TRUE)
	#new data with a column and a level that the training data do not have
	new = X[1:3, ]
	new$extra = 1:3
	new$group = factor(c("violet", "blue", "red"))
	text(paste0(name, ".new_data"), strsplit(tryCatch(predict(model, new), warning = conditionMessage), "\n")[[1]])
}
r = data_of("regression")
study("regression", r$X, r$y, list(seed = 11), TRUE)
k = data_of("classification")
study("classification", k$X, factor(k$y, levels = c(1, 0)), list(seed = 12, use_missing_data = TRUE, missing_indicators = TRUE), FALSE)

wide = r$X[1:4, ]
text("few_rows.fit", local({ x = capture.output(bartMachine(wide, r$y[1:4], seed = 1, num_trees = 5, num_burn_in = 5, num_samples = 10, num_chains = 1, verbose = TRUE)); x[seq_len(grep("^Now building", x)[1])] }))
too_few = function(B, alpha) tryCatch(bartMachine:::warn_if_too_few_permutations(B, alpha), warning = conditionMessage)
text("permutations.10_0.05", too_few(10, 0.05))
text("permutations.100_0.001", too_few(100, 0.001))
text("permutations.5_0", too_few(5, 0))

m = data_of("multiclass")
X = m$X
y = m$y
lines = character(0)
for (method in c("sequential", "probit_independent", "probit")) {
	extra = switch(method, sequential = list(class_order = c("lo", "mid", "hi")), probit = list(reference_class = "lo"), list())
	model = do.call(bartMachine, c(list(X, y, multiclass_method = method, num_trees = 10, num_chains = 2, seed = 7, verbose = FALSE), small, extra))
	d = bart_machine_convergence_diagnostics(model, num_rows = 4, verbose = FALSE)
	for (w in c("rhat", "ess_bulk", "ess_tail", "flag", "geweke_z_max", "geweke_flag", "row")) {
		lines = c(lines, line(paste0("convergence_", method, ".", w), d$diagnostics[[w]]))
	}
	lines = c(lines, line(paste0("convergence_", method, ".max_rhat"), d$max_rhat))
	text(paste0("multiclass.convergence_", method), capture.output(print(d)))
}
#sample_k = FALSE, as the model that is built has it: R's default cross-validates models that draw k and then builds one that does not
cv = function(...) bartMachineCV(X, y, num_trees_cvs = c(5, 10), k_cvs = c(1, 2), k_folds = 3, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, sample_k = FALSE, ...)
best = cv(verbose = FALSE)
lines = c(lines, cv_lines("cv", best, X))
text("multiclass.cv", grep("^  bartMachine CV", capture.output(cv(verbose = TRUE)), value = TRUE))
text("multiclass.fit", grep("building a multiclass", capture.output(bartMachine(X, y, num_trees = 5, num_burn_in = 5, num_samples = 10, seed = 7, verbose = TRUE)), value = TRUE)[1])
writeLines(lines, file.path(here, "studies", "multiclass.txt"), useBytes = TRUE)
writeLines(texts, file.path(here, "studies", "messages.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
