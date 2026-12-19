# Writes R's convergence diagnostics of the reference models, which bart_convergence_diagnostics() and bart_convergence_text() reproduce:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_convergence_reference.R
# For each of regression/ and classification/: of the model R fits with the options of options.txt (bit for bit the reference model,
# as in make_summary_reference.R) with R's defaults (50 rows: here every row of rows 1-60 that round(seq(1, 60, length.out = 50)) gives),
# convergence_fit.txt (print()) and convergence_fit_values.txt; of model.bart loaded, with num_rows = 0 (a loaded model has no training
# data), convergence_loaded.txt and convergence_loaded_values.txt; regression/ also convergence_rows.txt and convergence_rows_values.txt,
# of the rows 5, 1, 60, 22, 37 with rhat_threshold 1.05, geweke_frac1 0.2, geweke_frac2 0.4, geweke_z_threshold 1 and print(max_rows_shown = 1),
# and convergence_uneven.txt, convergence_uneven_values.txt, of the same fit with num_chains = 3 (100 draws: the last chain's 32 cut the
# others' 34 for f(x)), thin = 2 and dispersed_starts = TRUE, at 7 rows.
# A values file has one line per result of the C interface, its name and then its numbers (column-major) as %.17g, "nan" for R's NA.
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(1)
data_of = function(name) {
	d = read.csv(file.path(here, name, "data.csv"), stringsAsFactors = TRUE, na.strings = "")
	list(X = d[, c("x1", "x2", "group")], y = d$y)
}
numbers = function(x) ifelse(is.na(x), "nan", sprintf("%.17g", as.numeric(x)))
write_convergence = function(model, name, file, max_rows_shown = 10, ...) {
	d = bart_machine_convergence_diagnostics(model, verbose = FALSE, ...)
	writeLines(capture.output(print(d, max_rows_shown = max_rows_shown)), file.path(here, name, paste0(file, ".txt")), useBytes = TRUE)
	t = d$diagnostics
	code = c(sigsq = 0, k = 1, num_leaves = 2)[t$quantity]
	code[!is.na(t$row)] = 3
	values = list(quantity = code, row = t$row, rhat = t$rhat, ess_bulk = t$ess_bulk, ess_tail = t$ess_tail, flag = t$flag,
		geweke_z_max = t$geweke_z_max, geweke_flag = t$geweke_flag, geweke_z = d$geweke_z, max_rhat = d$max_rhat, converged = d$converged,
		num_chains = d$num_chains, draws_per_chain = d$draws_per_chain, thin = d$thin, draws_per_chain_f = d$draws_per_chain_f,
		chains_f = d$chains_f, rows = d$rows, rhat_threshold = d$rhat_threshold, geweke_frac = d$geweke_frac,
		geweke_z_threshold = d$geweke_z_threshold, dispersed_starts = d$dispersed_starts, classification = d$pred_type == "classification")
	lines = vapply(names(values), function(n) paste(c(n, numbers(values[[n]])), collapse = " "), "")
	writeLines(lines, file.path(here, name, paste0(file, "_values.txt")), useBytes = TRUE)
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
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
