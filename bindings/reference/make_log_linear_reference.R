# Writes the reference models of the log-linear models (Murray 2021; bart_fit_count(), BART_MULTICLASS_LOGIT of c/bart.h), what R gives for them:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_log_linear_reference.R
# log_linear/data.csv: 80 rows, the covariates x1, x2, g of wrappers/data.csv, the exposure and the counts y_poisson and y_nb. The classes are those of multiclass/data.csv.
# Every model: num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7; model files <name>.bart; two threads. <name>.txt: one line per result, "<name>"
# and its numbers (%.17g, "nan" for NA), column-major.
#   poisson            bart_machine_count(X, y_poisson, exposure = exposure)
#   negative_binomial  bart_machine_count(X, y_nb, family = "negative_binomial", exposure = exposure, prior_sd = 0.7, dispersion_prior = c(4, 2), conf_level = 0.9)
#   poisson_missing    bart_machine_count(X with x2 missing in the rows 1, 4, 7, ..., y_poisson, use_missing_data = TRUE, missing_indicators = TRUE, k = 3,
#                      cov_prior_vec = c(1, 2, 1 / 3, 1 / 3, 1 / 3, 2), interaction_constraints = list("x1", c("x2", "g"))): no exposure
#                      R's weights are of the columns of the model matrix, x1, x2, g_a, g_b, g_c and M_x2; the packages' are of the columns of the table, 1, 2, 1: a factor's
#                      columns share its weight, and the indicator of missing values has that of its column
#     expected.<what>  predict() at the first 10 rows with their exposures (poisson_missing: none), the conf_level of the fit and keep_draws = TRUE: mean, sd, lower, upper,
#                      pi_lower, pi_upper, prob_zero, mean_draws
#     rates.<what>     the same without exposure, conf_level = 0.8 and no draws
#     summary.<what>   summary(): base_rate, prior_sd, num_trees, num_samples, n and, negative binomial, dispersion_mean, dispersion_lower, dispersion_upper
#     dispersion_trace, dispersion   negative binomial: kappa in every iteration (iterations + 1 by chains), and of the kept samples
#   logit              bartMachine(X, y, multiclass_method = "logit")
#     probabilities.mean, probabilities.draws, credible_intervals   at the first 10 rows, as in multiclass/
#     fit.p_hat_train, fit.counts, fit.misclassified, fit.brier, fit.log_loss   as in multiclass/
#     importance.by_forest, importance.mean, importance_trees....   the shares of the splits (or trees) by forest (rows) and feature in the order of the model matrix, and their mean
#     test_g.fit, test_g.permuted_fits, test_g.p_value              cov_importance_test(model, covariates = "g", num_permutations = 7)
#     pd.values, pd.draws                                           pd_plot(model, "x1", levs = c(0.1, 0.5, 0.9)): values x samples x classes
#     errors.<what>                                                 the held-out errors of summary(model, new_data = X, new_y = rev(y))
#     convergence.rhat, convergence.ess_bulk, convergence.ess_tail  bart_machine_convergence_diagnostics(model, num_rows = 5)
#     cv.folds, cv.<column>, cv.mean   bartMachineCV(X, y, multiclass_method = "logit", num_trees_cvs = c(5, 10), folds_vec = folds) with the default k_cvs: the settings tried, best
#                                      first, and the class probabilities that the model it builds predicts at the first 10 rows
# messages.txt: texts, each after a line "== <name>": <name>.fit and <name>.loaded, print() of each model and of its file loaded (logit: the build time masked);
#   logit.messages, what R prints when it starts to build it; logit.convergence, print() of the diagnostics; logit.cv, what bartMachineCV() prints of the settings
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
out = file.path(here, "log_linear")
dir.create(out, showWarnings = FALSE)
set_bart_machine_num_cores(2)
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
lines_of = function(prefix, l) vapply(names(l), function(w) line(paste0(prefix, w), l[[w]]), "")
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste0("== ", name), sub("built in [0-9.]+ secs", "built in <time> secs", lines))
settings = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)
finish = function(name, model, lines) {
	file = file.path(out, paste0(name, ".bart"))
	bart_machine_save(model, file)
	text(paste0(name, ".fit"), capture.output(print(model)))
	text(paste0(name, ".loaded"), capture.output(print(bart_machine_load(file))))
	writeLines(lines, file.path(out, paste0(name, ".txt")), useBytes = TRUE)
}

d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
if (!file.exists(file.path(out, "data.csv"))) {
	set.seed(2027)
	exposure = round(runif(nrow(d), 0.5, 4), 2)
	rate = exp(0.3 + 1.5 * d$x1 - 0.8 * (d$g == "b"))
	data = data.frame(x1 = sprintf("%.17g", d$x1), x2 = sprintf("%.17g", d$x2), g = d$g, exposure = sprintf("%.17g", exposure), y_poisson = rpois(nrow(d), exposure * rate),
		y_nb = rnbinom(nrow(d), mu = exposure * rate, size = 1.5))
	write.csv(data, file.path(out, "data.csv"), row.names = FALSE, quote = FALSE)
}
d = read.csv(file.path(out, "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
count = function(name, X, y, exposure, conf_level, ...) {
	model = do.call(bart_machine_count, c(list(X, y, exposure = exposure, conf_level = conf_level, ...), settings))
	at = function(prefix, exposure, conf_level, keep_draws) {
		#predict() does not give the standard deviation, which the engine also computes: from the call that predict() makes
		p = predict(model, X[1:10, ], exposure = exposure, conf_level = conf_level, keep_draws = keep_draws)
		draws = predict(model, X[1:10, ], exposure = exposure, conf_level = conf_level, keep_draws = TRUE)$mean_draws
		s = p$summary
		c(lines_of(prefix, list(mean = s$y_hat, sd = bartMachine:::bart_summarize_rows_cpp(draws, conf_level, 1L)$sd, lower = s$ci_lower, upper = s$ci_upper, pi_lower = s$pi_lower,
			pi_upper = s$pi_upper, prob_zero = s$prob_zero)), if (keep_draws) line(paste0(prefix, "mean_draws"), p$mean_draws))
	}
	s = summary(model, verbose = FALSE)
	finish(name, model, c(at("expected.", exposure[seq_len(min(10, length(exposure)))], conf_level, TRUE), at("rates.", NULL, 0.8, FALSE),
		lines_of("summary.", s[c("base_rate", "prior_sd", "num_trees", "num_samples", "n")]),
		if (!is.null(s$dispersion)) c(lines_of("summary.dispersion_", s$dispersion), line("dispersion_trace", model$dispersion_trace), line("dispersion", model$dispersion))))
}
count("poisson", X, d$y_poisson, d$exposure, 0.95)
count("negative_binomial", X, d$y_nb, d$exposure, 0.9, family = "negative_binomial", prior_sd = 0.7, dispersion_prior = c(4, 2))
X_missing = X
X_missing$x2[seq(1, nrow(X), 3)] = NA
count("poisson_missing", X_missing, d$y_poisson, NULL, 0.95, use_missing_data = TRUE, missing_indicators = TRUE, k = 3, cov_prior_vec = c(1, 2, 1 / 3, 1 / 3, 1 / 3, 2),
	interaction_constraints = list("x1", c("x2", "g")))

m = read.csv(file.path(here, "multiclass", "data.csv"), stringsAsFactors = TRUE)
X = m[, c("x1", "x2", "g")]
said = capture.output(model <- do.call(bartMachine, c(list(X, m$y, multiclass_method = "logit"), settings)))
text("logit.messages", said[grep("building a multiclass model", said)])
post = bart_machine_get_posterior(model, X[1:10, ])
e = bartMachine:::bart_multiclass_errors_cpp(as.integer(m$y) - 1L, unname(model$p_hat_train))
features = model$training_data_features_with_missing_features
importance = function(prefix, type) {
	v = investigate_var_importance(model, type = type, plot = FALSE, verbose = FALSE)
	c(line(paste0(prefix, "by_forest"), v$by_forest[, features]), line(paste0(prefix, "mean"), v$avg_var_props[features]))
}
test = cov_importance_test(model, covariates = "g", num_permutations = 7, plot = FALSE, verbose = FALSE)
grDevices::pdf(NULL)
pd = pd_plot(model, "x1", levs = c(0.1, 0.5, 0.9), verbose = FALSE)
errors = summary(model, verbose = FALSE, new_data = X, new_y = rev(m$y))
diagnostics = bart_machine_convergence_diagnostics(model, num_rows = 5, verbose = FALSE)
text("logit.convergence", capture.output(print(diagnostics)))
folds = rep(1:3, length.out = nrow(X))
said = capture.output(cv <- do.call(bartMachineCV, c(list(X, m$y, multiclass_method = "logit", num_trees_cvs = c(5, 10), folds_vec = folds, verbose = TRUE),
	settings[c("num_burn_in", "num_samples", "num_chains", "seed")])))
text("logit.cv", said[grep("bartMachine CV", said)])
stats = as.data.frame(cv$cv_stats)
names(stats)[names(stats) == "% diff with lowest"] = "percent_diff"
finish("logit", model, c(line("probabilities.mean", post$y_hat), line("probabilities.draws", post$y_hat_posterior_samples),
	line("credible_intervals", calc_credible_intervals(model, X[1:10, ])), line("fit.p_hat_train", model$p_hat_train), line("fit.counts", e$counts),
	line("fit.misclassified", e$misclassified), line("fit.brier", e$brier_score), line("fit.log_loss", e$log_loss),
	importance("importance.", "splits"), importance("importance_trees.", "trees"),
	line("test_g.fit", test$observed_error_estimate), line("test_g.permuted_fits", test$permutation_samples_of_error), line("test_g.p_value", test$pval),
	line("pd.values", pd$x_j_quants), line("pd.draws", pd$bart_avg_predictions_by_quantile_by_gibbs),
	lines_of("errors.", errors[grep("^held_out", names(errors))]), lines_of("convergence.", as.list(diagnostics$diagnostics[c("rhat", "ess_bulk", "ess_tail")])),
	line("cv.folds", folds), lines_of("cv.", stats), line("cv.mean", predict(cv, X[1:10, ]))))
writeLines(texts, file.path(out, "messages.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
