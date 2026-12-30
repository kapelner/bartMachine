# Writes what R gives for the models whose sampler does more than the trees (bart_fit_extended(), bart_fit_ordinal(), bart_fit_bcf() of c/bart.h):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_extended_reference.R
# The file of bcf, 2.4 MB for the model of the propensity, whose size R fixes, is not kept: messages.txt has its MD5 sum after "== bcf.md5".
# The data are wrappers/data.csv, the predictors x1, x2, g; the options those of options.txt of that folder (seed 7, 10 trees, 50 burn-in, 100 samples, 2
# chains), with num_variance_trees and num_effect_trees 5. The models, each in extended/<name>.bart (bart_machine_save()):
#   mixed            y, linear_covariates = "x2", random_intercepts = "g"
#   mixed_class      factor(event, levels = c(1, 0)), random_intercepts = "g"
#   censored         log(time), censored = event == 0
#   interval         y, y_upper = y + 0.5 in every third row (the first is row 1), linear_covariates = "x2"
#   ordinal          y cut at 0.8 and 1.6 into low < mid < high, linear_covariates = "x2"
#   ordinal_cloglog  the same response with ordinal_link = "cloglog" and no linear part
#   heteroskedastic  y, heteroskedastic = TRUE
#   of_log              time, response_transform = "log"
#   of_log_mixed        the same with linear_covariates = "x2", random_intercepts = "g" and heteroskedastic = TRUE
#   bcf, bcf_given   bart_machine_bcf(X, treatment, y); the second with propensity = 0.3 + 0.4 x1
# extended/<name>.txt: one line per result, "<name>" and its numbers (%.17g, "nan" for NA), column-major, at the first 9 rows of the data, the tenth being a new
# row like the first but, where g is a group, with the new group "d":
#   mean, lower, upper, draws; prediction_lower, prediction_upper, sd_mean, sd_draws (regression); class_probs, class (ordinal; from 0)
#   beta, random_intercepts, tau_sq (get_linear_part()); cutpoints (get_cutpoints()); aft.<what> (censored: bart_machine_aft_survival(times = c(0.5, 1, 2)))
#   bcf: ate_draws and cate, cate_draws, lower, upper (bcf_effects() at the 9 rows), and causal.<what> (bart_machine_causal(method = "bcf"))
#   of of_log and of_log_mixed mean, lower, upper, draws and the prediction interval are on the scale of the response, all else on that of its logarithm
# extended/of_log_cv.txt: k_fold_cv() of the model of_log in the folds 1, 2, 3, 1, ... (cv.<what>), and bartMachineCV() with num_trees_cvs = c(5, 10), k_cvs = c(2, 3),
#   nu_q_cvs = list(c(3, 0.9)) in the same folds: tuned.stats (cv_stats without "% diff with lowest", column-major) and tuned.mean, predict() at the 9 rows;
#   cv_hetero.<what>, the same k_fold_cv() with heteroskedastic = TRUE, num_variance_trees = 5 and loss_function = "log_density", and tuned_hetero.<what>, the same
#   bartMachineCV() with heteroskedastic_cvs = c(FALSE, TRUE), num_variance_trees = 5; cv_share.pointwise_log_density, that of cv_hetero with constant_variance_share = 0.5
# extended/censored_response.txt: the response of censored, a line "log_time" and its numbers: the tests read it, as the log() of other platforms and languages
#   can differ from R's here in the last bit, and then the model does too
# extended/messages.txt: summary() or print() of every model, fitted and loaded, each after a line "== <name>.fit" or "== <name>.loaded" (the build time is masked)
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(2)
d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste("==", name), sub("built in [0-9.e-]+ secs", "built in <time> secs", lines))
new_rows = X[c(1:9, 1), ]
rownames(new_rows) = NULL
summary_of = function(m) capture.output(if (inherits(m, "bartMachineBCF")) print(m) else summary(m))
finish = function(name, model, lines) {
	file = file.path(here, "extended", paste0(name, ".bart"))
	bart_machine_save(model, file)
	text(paste0(name, ".fit"), summary_of(model))
	text(paste0(name, ".loaded"), summary_of(bart_machine_load(file)))
	if (name == "bcf"){
		text("bcf.md5", unname(tools::md5sum(file)))
		file.remove(file)
	}
	writeLines(lines, file.path(here, "extended", paste0(name, ".txt")), useBytes = TRUE)
}
build = function(name, y, ...) {
	model = bartMachine(X, y, ..., num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, verbose = FALSE)
	new = new_rows
	if (!is.null(model$additions$group)) new$g = factor(c(as.character(new$g[1:9]), "d"))
	whole = if (name == "of_log") bartMachine:::with_additions(model) else model
	post = bartMachine:::additions_posterior(whole, bartMachine:::prepare_prediction_data(whole, new))
	if (startsWith(name, "of_log")) post[c("mean", "draws")] = bart_machine_get_posterior(model, new)[c("y_hat", "y_hat_posterior_samples")]
	ends = calc_credible_intervals(model, new)
	lines = c(line("mean", post$mean), line("lower", ends[, 1]), line("upper", ends[, 2]), line("draws", post$draws))
	if (model$pred_type == "regression") {
		ends = calc_prediction_intervals(model, new)
		lines = c(lines, line("prediction_lower", ends[, 1]), line("prediction_upper", ends[, 2]), line("sd_mean", post$noise_sd_mean), line("sd_draws", sqrt(post$noise_variance)))
	}
	if (model$pred_type == "ordinal") {
		lines = c(lines, line("class_probs", predict(model, new)), line("class", as.integer(predict(model, new, type = "class")) - 1),
			line("cutpoints", get_cutpoints(model)))
	}
	if (!is.null(model$additions$linear) || !is.null(model$additions$group)) {
		part = get_linear_part(model)
		for (what in names(part)) if (!is.null(part[[what]])) lines = c(lines, line(what, part[[what]]))
	}
	if (name == "censored") {
		s = bart_machine_aft_survival(model, new, times = c(0.5, 1, 2), keep_draws = TRUE)
		lines = c(lines, line("aft.survival_mean", t(s$survival)), line("aft.survival_lower", t(s$survival_lower)), line("aft.survival_upper", t(s$survival_upper)),
			line("aft.median_estimate", s$median_survival$estimate), line("aft.median_lower", s$median_survival$lower), line("aft.median_upper", s$median_survival$upper),
			line("aft.rmst_mean", s$rmst[[1]]), line("aft.average_survival_mean", s$average_survival$estimate), line("aft.average_rmst_mean", s$average_rmst[[1]]),
			line("aft.rmst", s$rmst_draws), line("aft.median", s$median_draws), line("aft.rmst_horizon", s$rmst_horizon))
	}
	finish(name, model, lines)
}
y = d$y
level = cut(y, c(-Inf, 0.8, 1.6, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
print(table(level))
build("mixed", y, linear_covariates = "x2", random_intercepts = "g")
build("mixed_class", factor(d$event, levels = c(1, 0)), random_intercepts = "g")
log_time = log(d$time)
writeLines(line("log_time", log_time), file.path(here, "extended", "censored_response.txt"), useBytes = TRUE)
build("censored", log_time, censored = d$event == 0)
build("interval", y, y_upper = y + ifelse(seq_along(y) %% 3 == 1, 0.5, 0), linear_covariates = "x2")
build("ordinal", level, linear_covariates = "x2")
build("ordinal_cloglog", level, ordinal_link = "cloglog")
build("heteroskedastic", y, heteroskedastic = TRUE, num_variance_trees = 5)
build("of_log", d$time, response_transform = "log")
build("of_log_mixed", d$time, response_transform = "log", linear_covariates = "x2", random_intercepts = "g", heteroskedastic = TRUE, num_variance_trees = 5)
folds = rep(1:3, length.out = nrow(X))
cv_of_log = function(...) k_fold_cv(X, d$time, folds_vec = folds, response_transform = "log", num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, ...)
tuned_of_log = function(...) bartMachineCV(X, d$time, num_trees_cvs = c(5, 10), k_cvs = c(2, 3), nu_q_cvs = list(c(3, 0.9)), folds_vec = folds,
	response_transform = "log", num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, verbose = FALSE, ...)
fold_lines = function(name, cv) unlist(lapply(intersect(c("y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq", "log_density", "pointwise_log_density"), names(cv)),
	function(what) line(paste0(name, ".", what), cv[[what]])))
tuned_lines = function(name, tuned) c(line(paste0(name, ".stats"), tuned$cv_stats[, colnames(tuned$cv_stats) != "% diff with lowest"]),
	line(paste0(name, ".mean"), predict(tuned, X[1:9, ])))
writeLines(c(fold_lines("cv", cv_of_log()), tuned_lines("tuned", tuned_of_log()),
	fold_lines("cv_hetero", cv_of_log(heteroskedastic = TRUE, num_variance_trees = 5, loss_function = "log_density")),
	tuned_lines("tuned_hetero", tuned_of_log(heteroskedastic_cvs = c(FALSE, TRUE), num_variance_trees = 5)),
	line("cv_share.pointwise_log_density", cv_of_log(heteroskedastic = TRUE, num_variance_trees = 5, loss_function = "log_density", constant_variance_share = 0.5)$pointwise_log_density)),
	file.path(here, "extended", "of_log_cv.txt"), useBytes = TRUE)
build_bcf = function(name, propensity, new_propensity) {
	settings = list(num_trees = 10, num_effect_trees = 5, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)
	model = do.call(bart_machine_bcf, c(list(X, d$treatment, y, propensity = propensity, verbose = FALSE), settings))
	e = bcf_effects(model, X[1:9, ], propensity = new_propensity)
	causal = do.call(bart_machine_causal, c(list(X, d$treatment, y, propensity = if (is.null(propensity)) TRUE else propensity, method = "bcf"), settings))
	p = predict(causal, X[1:9, ], new_propensity = new_propensity)
	lines = c(line("ate_draws_training", model$ate_draws), line("propensity", model$propensity), line("ate_draws", e$ate_draws), line("cate_mean", e$cate),
		line("cate_draws", e$cate_draws), line("cate_lower", e$intervals[, 1]), line("cate_upper", e$intervals[, 2]), line("mu_0", p$mu_0), line("mu_1", p$mu_1),
		line("causal.estimates", as.matrix(causal$estimates[, c("estimate", "sd", "lower", "upper")])), line("causal.num_averaged", causal$estimates$n),
		line("causal.num_flagged", causal$num_flagged), line("causal.att_draws", causal$att_draws), line("causal.sd_factual", causal$cate$sd_factual),
		line("causal.sd_counterfactual", causal$cate$sd_counterfactual), line("causal.flagged", causal$cate$flagged))
	finish(name, model, lines)
}
build_bcf("bcf", NULL, NULL)
build_bcf("bcf_given", 0.3 + 0.4 * d$x1, 0.3 + 0.4 * d$x1[1:9])
writeLines(texts, file.path(here, "extended", "messages.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
