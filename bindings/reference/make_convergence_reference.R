# Writes R's convergence diagnostics of the reference models, which bart_convergence_diagnostics() and bart_convergence_text() reproduce:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_convergence_reference.R
# For each of regression/ and classification/: of the model R fits with the options of options.txt (bit for bit the reference model,
# as in make_summary_reference.R) with R's defaults (50 rows: here every row of rows 1-60 that round(seq(1, 60, length.out = 50)) gives),
# convergence_fit.txt (print()) and convergence_fit_values.txt; of model.bart loaded, with num_rows = 0 (a loaded model has no training
# data), convergence_loaded.txt and convergence_loaded_values.txt; regression/ also convergence_rows.txt and convergence_rows_values.txt,
# of the rows 5, 1, 60, 22, 37 with rhat_threshold 1.05, geweke_frac1 0.2, geweke_frac2 0.4, geweke_z_threshold 1 and print(max_rows_shown = 1),
# and convergence_uneven.txt, convergence_uneven_values.txt, of the same fit with num_chains = 3 (100 draws: the last chain's 32 cut the
# others' 34 for f(x)), thin = 2 and dispersed_starts = TRUE, at 7 rows.
# extended/convergence.txt and extended/convergence_messages.txt, of the models of make_extended_reference.R (bart_extended_convergence_diagnostics()): with R's
# defaults the models mixed, mixed_class, censored, interval, ordinal, ordinal_cloglog, heteroskedastic, of_log and of_log_mixed, and linear (y, linear_covariates =
# "x2") and intercepts (y, random_intercepts = "g"); mixed_rows, the model mixed at the rows 5, 1, 60, 22, 37 with rhat_threshold 1.05, geweke_frac1 0.2,
# geweke_frac2 0.4, geweke_z_threshold 1 and print(max_rows_shown = 1); mixed_uneven, the same model with num_chains = 3, thin = 2, dispersed_starts = TRUE and sample_k = TRUE, at 7
# rows; and mixed_loaded, ordinal_loaded, of_log_loaded: the .bart files with num_rows = 0. A line of the first is "<model>.<result>" and its numbers, as in a values
# file, with log_response and, as the C interface has them only then, "censored 1" for a censored response, "k_fold_cv 0" for a model that k_fold_cv() refuses and "heteroskedastic 1" for a heteroskedastic one; the second has print() of each after a line "== <model>".
# A values file has one line per result of the C interface, its name and then its numbers (column-major) as %.17g, "nan" for R's NA.
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(1)
data_of = function(name) {
	d = read.csv(file.path(here, name, "data.csv"), stringsAsFactors = TRUE, na.strings = "")
	list(X = d[, c("x1", "x2", "group")], y = d$y)
}
numbers = function(x) ifelse(is.na(x), "nan", sprintf("%.17g", as.numeric(x)))
lines_of = function(d) {
	t = d$diagnostics
	code = c(sigsq = 0, k = 1, num_leaves = 2, tau_sq = 5)[t$quantity]
	code[!is.na(t$row)] = 3
	values = list(quantity = code, row = t$row, rhat = t$rhat, ess_bulk = t$ess_bulk, ess_tail = t$ess_tail, flag = t$flag,
		geweke_z_max = t$geweke_z_max, geweke_flag = t$geweke_flag, geweke_z = d$geweke_z, max_rhat = d$max_rhat, converged = d$converged,
		num_chains = d$num_chains, draws_per_chain = d$draws_per_chain, thin = d$thin, draws_per_chain_f = d$draws_per_chain_f,
		chains_f = d$chains_f, rows = d$rows, rhat_threshold = d$rhat_threshold, geweke_frac = d$geweke_frac,
		geweke_z_threshold = d$geweke_z_threshold, dispersed_starts = d$dispersed_starts, classification = d$pred_type == "classification")
	vapply(names(values), function(n) paste(c(n, numbers(values[[n]])), collapse = " "), "")
}
write_convergence = function(model, name, file, max_rows_shown = 10, ...) {
	d = bart_machine_convergence_diagnostics(model, verbose = FALSE, ...)
	writeLines(capture.output(print(d, max_rows_shown = max_rows_shown)), file.path(here, name, paste0(file, ".txt")), useBytes = TRUE)
	writeLines(lines_of(d), file.path(here, name, paste0(file, "_values.txt")), useBytes = TRUE)
}
small = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, verbose = FALSE)
r = data_of("regression")
fit = do.call(bartMachine, c(list(r$X, r$y, seed = 11), small))
write_convergence(fit, "regression", "convergence_fit")
write_convergence(fit, "regression", "convergence_rows", max_rows_shown = 1, rows = c(5, 1, 60, 22, 37), rhat_threshold = 1.05,
	geweke_frac1 = 0.2, geweke_frac2 = 0.4, geweke_z_threshold = 1)
write_convergence(bart_machine_load(file.path(here, "regression", "model.bart")), "regression", "convergence_loaded", num_rows = 0)
uneven = modifyList(small, list(num_chains = 3, thin = 2, dispersed_starts = TRUE))
write_convergence(do.call(bartMachine, c(list(r$X, r$y, seed = 11), uneven)), "regression", "convergence_uneven", num_rows = 7)
k = data_of("classification")
y = factor(k$y, levels = c(1, 0))
fit = do.call(bartMachine, c(list(k$X, y, seed = 12, use_missing_data = TRUE, missing_indicators = TRUE), small))
write_convergence(fit, "classification", "convergence_fit")
write_convergence(bart_machine_load(file.path(here, "classification", "model.bart")), "classification", "convergence_loaded", num_rows = 0)

# the models whose sampler does more than the trees
set_bart_machine_num_cores(2)
w = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
level = cut(w$y, c(-Inf, 0.8, 1.6, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
of_extended = character(0)
texts = character(0)
add = function(name, model, max_rows_shown = 10, ...) {
	d = bart_machine_convergence_diagnostics(model, verbose = FALSE, ...)
	of_extended <<- c(of_extended, paste0(name, ".", c(lines_of(d), if (d$censored) "censored 1", if (!d$k_fold_cv) "k_fold_cv 0", if (d$heteroskedastic) "heteroskedastic 1",
		paste("log_response", as.integer(d$f_scale == "log response")))))
	texts <<- c(texts, paste("==", name), capture.output(print(d, max_rows_shown = max_rows_shown)))
}
build = function(y, ..., num_chains = 2) bartMachine(w[, c("x1", "x2", "g")], y, ..., num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = num_chains, seed = 7, verbose = FALSE)
mixed = build(w$y, linear_covariates = "x2", random_intercepts = "g")
add("mixed", mixed)
add("mixed_rows", mixed, max_rows_shown = 1, rows = c(5, 1, 60, 22, 37), rhat_threshold = 1.05, geweke_frac1 = 0.2, geweke_frac2 = 0.4, geweke_z_threshold = 1)
add("mixed_uneven", build(w$y, linear_covariates = "x2", random_intercepts = "g", num_chains = 3, thin = 2, dispersed_starts = TRUE, sample_k = TRUE), num_rows = 7)
add("linear", build(w$y, linear_covariates = "x2"))
add("intercepts", build(w$y, random_intercepts = "g"))
add("mixed_class", build(factor(w$event, levels = c(1, 0)), random_intercepts = "g"))
add("censored", build(log(w$time), censored = w$event == 0))
add("interval", build(w$y, y_upper = w$y + ifelse(seq_along(w$y) %% 3 == 1, 0.5, 0), linear_covariates = "x2"))
add("ordinal", build(level, linear_covariates = "x2"))
add("ordinal_cloglog", build(level, ordinal_link = "cloglog"))
add("heteroskedastic", build(w$y, heteroskedastic = TRUE, num_variance_trees = 5))
add("heteroskedastic_prior", build(w$y, heteroskedastic = TRUE, num_variance_trees = 5, variance_prior_sd = 0.5))
add("of_log", build(w$time, response_transform = "log"))
add("of_log_mixed", build(w$time, response_transform = "log", linear_covariates = "x2", random_intercepts = "g", heteroskedastic = TRUE, num_variance_trees = 5))
for (name in c("mixed", "ordinal", "of_log")) add(paste0(name, "_loaded"), bart_machine_load(file.path(here, "extended", paste0(name, ".bart"))), num_rows = 0)
writeLines(of_extended, file.path(here, "extended", "convergence.txt"), useBytes = TRUE)
writeLines(texts, file.path(here, "extended", "convergence_messages.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
