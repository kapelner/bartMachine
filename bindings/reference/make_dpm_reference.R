# Writes what R gives for models with nonparametric errors (nonparametric_errors of bart_options, bart_extended_error_density() of c/bart.h):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_dpm_reference.R
# The data are wrappers/data.csv, the response y, the predictors x1, x2, g; the options those of options.txt of that folder (seed 7, 10 trees, 50 burn-in, 100
# samples, 2 chains) and nonparametric_errors = TRUE. The models, each in dpm/<name>.bart (bart_machine_save(), kind 38):
#   plain    no other option
#   linear   linear_covariates = "x2", error_prior = list(nu = 5, q = 0.9, mean_scale = 5, concentration = 0.7)
#   missing  x2 is missing in the rows 3, 10, 17, ..., use_missing_data = TRUE, error_prior = list(max_clusters = 20, power = 0)
#   mean     s_sq_y = "var"
# dpm/<name>.txt: one line per result, "<name>" and its numbers (%.17g, "nan" for NA), column-major:
#   at the first 9 rows of the data: mean, lower, upper, draws (bart_machine_get_posterior(), calc_credible_intervals()); prediction_lower, prediction_upper
#     (calc_prediction_intervals()), prediction_80_lower, prediction_80_upper (conf_level = 0.8)
#   sigsqs (get_sigsqs()); beta (get_linear_part(), linear only)
#   density.<what>, get_error_density(model): grid, density, intervals, num_clusters, concentration; density_at.<what>, get_error_density(model, grid =
#     c(-1, -0.5, 0, 0.5, 1), conf_level = 0.8): density, intervals, density_posterior_samples
#   summary.<what>, the numbers of summary(model) but time_to_build and num_cores; errors.<what>, its held-out errors with new_data = X, new_y = rev(y)
#   convergence.<what>, bart_machine_convergence_diagnostics(model): max_rhat, rhat, ess_bulk, ess_tail
# dpm/messages.txt: summary() of every model, fitted (<name>.fit) and loaded (<name>.loaded), and of plain with those held-out errors (plain.held_out), each after a
#   line "== <name>" (the build time is masked); print() of the convergence diagnostics (<name>.convergence)
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
dir.create(file.path(here, "dpm"), showWarnings = FALSE)
set_bart_machine_num_cores(2)
d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
lines_of = function(prefix, results, names) vapply(names, function(w) line(paste0(prefix, ".", w), results[[w]]), "")
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste("==", name), sub("built in [0-9.e-]+ secs", "built in <time> secs", lines))
build = function(name, X, ...) {
	model = bartMachine(X, d$y, ..., nonparametric_errors = TRUE, num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, verbose = FALSE)
	new = X[1:9, ]
	post = bart_machine_get_posterior(model, new)
	credible = calc_credible_intervals(model, new)
	prediction = calc_prediction_intervals(model, new)
	prediction_80 = calc_prediction_intervals(model, new, conf_level = 0.8)
	s = summary(model, verbose = FALSE)
	s = s[setdiff(names(s), c("version", "pred_type", "rhat_of", "time_to_build", "num_cores"))] # num_cores is 1 without OpenMP
	held_out = capture.output(errors <- summary(model, new_data = X, new_y = rev(d$y)))
	convergence = bart_machine_convergence_diagnostics(model, verbose = FALSE)
	writeLines(c(line("mean", post$y_hat), line("lower", credible[, 1]), line("upper", credible[, 2]), line("draws", post$y_hat_posterior_samples),
		line("prediction_lower", prediction[, 1]), line("prediction_upper", prediction[, 2]), line("prediction_80_lower", prediction_80[, 1]),
		line("prediction_80_upper", prediction_80[, 2]), line("sigsqs", get_sigsqs(model)),
		if (!is.null(model$additions$linear)) line("beta", get_linear_part(model)$beta),
		lines_of("density", get_error_density(model), c("grid", "density", "intervals", "num_clusters", "concentration")),
		lines_of("density_at", get_error_density(model, grid = c(-1, -0.5, 0, 0.5, 1), conf_level = 0.8), c("density", "intervals", "density_posterior_samples")),
		lines_of("summary", s, names(s)[lengths(s) > 0]), lines_of("errors", errors, c("held_out_n", "held_out_rmse", "held_out_coverage")),
		line("convergence.max_rhat", convergence$max_rhat), lines_of("convergence", convergence$diagnostics, c("rhat", "ess_bulk", "ess_tail"))),
		file.path(here, "dpm", paste0(name, ".txt")), useBytes = TRUE)
	file = file.path(here, "dpm", paste0(name, ".bart"))
	bart_machine_save(model, file)
	text(paste0(name, ".fit"), capture.output(summary(model)))
	text(paste0(name, ".loaded"), capture.output(summary(bart_machine_load(file))))
	if (name == "plain") text("plain.held_out", held_out)
	text(paste0(name, ".convergence"), capture.output(print(convergence)))
}
build("plain", X)
build("linear", X, linear_covariates = "x2", error_prior = list(nu = 5, q = 0.9, mean_scale = 5, concentration = 0.7))
with_missing = X
with_missing$x2[seq_len(nrow(X)) %% 7 == 3] = NA
build("missing", with_missing, use_missing_data = TRUE, error_prior = list(max_clusters = 20, power = 0))
build("mean", X, s_sq_y = "var")
writeLines(texts, file.path(here, "dpm", "messages.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
