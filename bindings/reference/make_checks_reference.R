# Writes what R gives for the functions of the C interface added in 2.3.0 for the assumptions about the noise, the list that summary() returns, tidy() and
# glance(), and the messages of the models with additions to the sampler (bart_check_homoskedasticity(), ..., bart_extended_fit_messages() of c/bart.h):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_checks_reference.R
# checks/regression.txt, classification.txt, multiclass.txt, extended.txt, causal.txt: one line per result, "<name>" and its numbers (%.17g, "nan" for NA),
# column-major; checks/messages.txt: texts, each after a line "== <name>". Two threads. The models are those of options.txt of the folder named.
# regression: the model of regression/
#   homoskedasticity.<what>        check_assumption_homoskedasticity(model, num_permutations = 19, num_trees = 5, seed = 3): test (0 breusch_pagan, 1 white,
#                                  2 bart, ... in the order of the enum of bart.h), statistic, df, p_value, n, residuals
#   homoskedasticity_folds.<what>  the same with residuals = "out_of_fold", k_folds = 4
#   homoskedasticity_chains.<what> the same of the model without num_chains (2 chains, one per thread), whose folds have one chain; tests = "white"
#   homoskedasticity_missing.<what> the first call for the predictors of classification/, which have missing values, with use_missing_data and
#                                  missing_indicators, and the response y_missing
#   independence.<what>            check_assumption_independence(model, order = order, groups = X$group, coordinates = X[, c("x1", "x2")],
#                                  num_permutations = 99, bart_permutations = 19, num_trees = 5, seed = 4), with order = floor((60 : 1) / 2)
#   independence_some.<what>       the same with tests = c("morans_i", "ljung_box"), max_lag = 3, k_neighbors = 4
#   normality.<what>               check_assumption_error_normality(model)
# regression and classification:
#   summary.<what>, summary_loaded.<what>  summary(model, verbose = FALSE), and that of the model saved and loaded: its numbers but time_to_build and num_cores (one in a build without OpenMP)
#   tidy.<what>, tidy_trees.<what>  generics::tidy(model) and type = "trees"; term is the number of the feature from 0
#   glance.<what>                  generics::glance(model)
#   errors.<what>                  the held-out errors of summary(model, new_data = X, new_y = rev(y)): the training data with the response in reverse order, which
#                                  only stand for test data. Also errors_<method>.<what> of multiclass and errors_<name>.<what> of extended (but censored; the predictors
#                                  X with rev of the response, the group and the linear covariate included), and of of_log of
#                                  make_extended_reference.R, whose response is time
# messages.txt: what R prints with verbose = TRUE up to "Now building ..." of those models, of the intervals and ordinal_cloglog of make_extended_reference.R and of
#   mixed_options (random_intercepts = "g", 7 trees, dispersed_starts, thin = 2, num_cuts = 20, sig_sq_est = 2, use_missing_data, missing_indicators and the integer
#   response round(10 y)); and all that bart_machine_bcf(verbose = TRUE) prints. Given propensity scores it prints nothing: bcf_given_message_lines of causal.txt is 0
# extended: also normality_<name>.<what>, check_assumption_error_normality(model) of the regressions
# multiclass: summary_<method>.<what>; importance_<method>.<what>, importance_trees_<method>.<what>, investigate_var_importance(model) and type = "trees": term (the features
#   from 0, by decreasing mean), mean, by_forest (forests x features, the features in that order); test_g_<method>.<what>, test_all_<method>.<what>,
#   cov_importance_test(model, covariates = "g" or NULL, num_permutations = 7): fit, permuted_fits, p_value; pd_<method>.<what>, pd_plot(model, "x1", levs = c(0.1, 0.5, 0.9)): values,
#   draws (values x samples x classes); extended: summary_<name>.<what> for models of make_extended_reference.R
# causal: forest.<what>, forest_80.<what>, tidy() of the causal forest bart_machine_causal(method = "bcf", propensity = 0.3 + 0.4 x1, overlap_cut = 0.1, exclude_flagged = TRUE,
#   num_effect_trees = 5), with units flagged (forest.num_flagged); tidy.<what> and tidy_80.<what>, generics::tidy() of the causal model of wrappers/ (fitted), at its conf_level and at conf.level = 0.8
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
dir.create(file.path(here, "checks"), showWarnings = FALSE)
set_bart_machine_num_cores(2)
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
write_lines = function(lines, name) writeLines(lines, file.path(here, "checks", name), useBytes = TRUE)
data_of = function(name) {
	d = read.csv(file.path(here, name, "data.csv"), stringsAsFactors = TRUE, na.strings = "")
	list(X = d[, setdiff(names(d), "y")], y = d$y)
}
TESTS = c("breusch_pagan", "white", "bart", "ljung_box", "durbin_watson", "bart_order", "groups", "bart_groups", "morans_i", "bart_coordinates",
	"shapiro_wilk", "t_test_mean_zero")
check_lines = function(name, d, residuals = attr(d, "residuals")) {
	c(line(paste0(name, ".test"), match(d$test, TESTS) - 1),
		vapply(intersect(c("statistic", "df", "p_value", "n"), names(d)), function(w) line(paste0(name, ".", w), d[[w]]), ""),
		line(paste0(name, ".residuals"), residuals))
}
summary_lines = function(name, model) {
	s = summary(model, verbose = FALSE)
	s = s[setdiff(names(s), c("version", "pred_type", "rhat_of", "classes", "multiclass_method", "time_to_build", "num_cores"))]
	s = s[!vapply(s, is.null, NA)]
	vapply(names(s), function(w) line(paste0(name, ".", w), if (is.data.frame(s[[w]])) as.matrix(s[[w]]) else s[[w]]), "")
}
error_lines = function(name, model, X, y) {
	s = summary(model, verbose = FALSE, new_data = X, new_y = rev(y))
	s = s[grep("^held_out", names(s))]
	vapply(names(s), function(w) line(paste0(name, ".", w), s[[w]]), "")
}
loaded = function(model) {
	file = tempfile(fileext = ".bart")
	on.exit(unlink(file))
	bart_machine_save(model, file)
	bart_machine_load(file)
}
broom_lines = function(model) {
	features = model$training_data_features_with_missing_features
	of_tidy = function(name, d) c(line(paste0(name, ".term"), match(d$term, features) - 1), line(paste0(name, ".inclusion_proportion"), d$inclusion_proportion),
		line(paste0(name, ".count"), d$count))
	g = generics::glance(model)
	c(of_tidy("tidy", generics::tidy(model)), of_tidy("tidy_trees", generics::tidy(model, type = "trees")),
		vapply(names(g)[-1], function(w) line(paste0("glance.", w), g[[w]]), ""))
}
small = list(num_trees = 10, num_burn_in = 50, num_samples = 100, verbose = FALSE)
fit = function(X, y, ...) do.call(bartMachine, c(list(X, y), small, list(...)))

r = data_of("regression")
k = data_of("classification")
n = nrow(r$X)
model = fit(r$X, r$y, num_chains = 2, seed = 11)
homoskedasticity = function(m, ...) check_assumption_homoskedasticity(m, num_permutations = 19, num_trees = 5, seed = 3, plot = FALSE, ...)
y_missing = ((seq_len(nrow(k$X)) * 37) %% 101) / 10
order = floor((n : 1) / 2)
independence = function(...) check_assumption_independence(model, order = order, groups = r$X$group, coordinates = r$X[, c("x1", "x2")],
	num_permutations = 99, bart_permutations = 19, num_trees = 5, seed = 4, ...)
write_lines(c(check_lines("homoskedasticity", homoskedasticity(model)),
	check_lines("homoskedasticity_folds", homoskedasticity(model, residuals = "out_of_fold", k_folds = 4)),
	check_lines("homoskedasticity_chains", homoskedasticity(fit(r$X, r$y, seed = 11), residuals = "out_of_fold", k_folds = 4, tests = "white")),
	line("y_missing", y_missing),
	check_lines("homoskedasticity_missing", homoskedasticity(fit(k$X, y_missing, num_chains = 2, seed = 12, use_missing_data = TRUE, missing_indicators = TRUE))),
	line("order", order), check_lines("independence", independence()),
	check_lines("independence_some", independence(tests = c("morans_i", "ljung_box"), max_lag = 3, k_neighbors = 4)),
	check_lines("normality", check_assumption_error_normality(model, plot = FALSE), model$residuals),
	summary_lines("summary", model), summary_lines("summary_loaded", loaded(model)), broom_lines(model),
	error_lines("errors", model, r$X, r$y)), "regression.txt")

model = fit(k$X, factor(k$y, levels = c(1, 0)), num_chains = 2, seed = 12, use_missing_data = TRUE, missing_indicators = TRUE)
write_lines(c(summary_lines("summary", model), summary_lines("summary_loaded", loaded(model)), broom_lines(model),
	error_lines("errors", model, k$X, factor(k$y, levels = c(1, 0)))), "classification.txt")

m = data_of("multiclass")
write_lines(unlist(lapply(c("sequential", "probit_independent", "probit"), function(method) {
	extra = switch(method, sequential = list(class_order = c("lo", "mid", "hi")), probit = list(reference_class = "lo"), list())
	model = do.call(fit, c(list(m$X, m$y, multiclass_method = method, num_chains = 2, seed = 7), extra))
	p = model$training_data_features_with_missing_features
	importance = function(name, type) {
		v = investigate_var_importance(model, type = type, plot = FALSE, verbose = FALSE)
		c(line(paste0(name, "_", method, ".term"), match(names(v$avg_var_props), p) - 1), line(paste0(name, "_", method, ".mean"), v$avg_var_props),
			line(paste0(name, "_", method, ".by_forest"), v$by_forest))
	}
	test = function(name, covariates) {
		t = cov_importance_test(model, covariates = covariates, num_permutations = 7, plot = FALSE, verbose = FALSE)
		c(line(paste0(name, "_", method, ".fit"), t$observed_error_estimate), line(paste0(name, "_", method, ".permuted_fits"), t$permutation_samples_of_error),
			line(paste0(name, "_", method, ".p_value"), t$pval))
	}
	grDevices::pdf(NULL)
	pd = pd_plot(model, "x1", levs = c(0.1, 0.5, 0.9), verbose = FALSE)
	grDevices::dev.off()
	c(summary_lines(paste0("summary_", method), model), importance("importance", "splits"), importance("importance_trees", "trees"), test("test_g", "g"),
		test("test_all", NULL), line(paste0("pd_", method, ".values"), pd$x_j_quants), line(paste0("pd_", method, ".draws"), pd$bart_avg_predictions_by_quantile_by_gibbs),
		error_lines(paste0("errors_", method), model, m$X, m$y))
})), "multiclass.txt")

d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
levels_of_y = cut(d$y, c(-Inf, 0.8, 1.6, Inf), labels = c("low", "mid", "high"), ordered_result = TRUE)
texts = character(0)
lines = character(0)
additions = function(name, y, ...) {
	said = capture.output(m <- do.call(bartMachine, c(list(X, y), modifyList(small, list(verbose = TRUE)), list(num_chains = 2, seed = 7, ...))))
	texts <<- c(texts, paste0("== ", name), said[seq_len(grep("^Now building", said)[1])])
	lines <<- c(lines, summary_lines(paste0("summary_", name), m), if (m$pred_type == "regression") check_lines(paste0("normality_", name),
		check_assumption_error_normality(m, plot = FALSE), m$residuals), if (is.null(m$additions$upper)) error_lines(paste0("errors_", name), m, X, y))
}
additions("mixed", d$y, linear_covariates = "x2", random_intercepts = "g")
additions("mixed_class", factor(d$event, levels = c(1, 0)), random_intercepts = "g")
additions("censored", as.numeric(strsplit(readLines(file.path(here, "extended", "censored_response.txt")), " ")[[1]][-1]), censored = d$event == 0)
additions("ordinal", levels_of_y, linear_covariates = "x2")
additions("heteroskedastic", d$y, heteroskedastic = TRUE, num_variance_trees = 5)
lines = c(lines, error_lines("errors_of_log", fit(X, d$time, num_chains = 2, seed = 7, response_transform = "log"), X, d$time))
write_lines(lines, "extended.txt")
#messages only: the other kinds of response, and the options that have a message
said_only = function(name, y, ...) {
	settings = modifyList(small, list(verbose = TRUE, num_burn_in = 5, num_samples = 10, num_chains = 2, seed = 7))
	said = capture.output(do.call(bartMachine, c(list(X, y), modifyList(settings, list(...)))))
	texts <<- c(texts, paste0("== ", name), said[seq_len(grep("^Now building", said)[1])])
}
said_only("interval", d$y, y_upper = d$y + ifelse(seq_along(d$y) %% 3 == 1, 0.5, 0), linear_covariates = "x2")
said_only("ordinal_cloglog", levels_of_y, ordinal_link = "cloglog")
said_only("mixed_options", as.integer(round(10 * d$y)), random_intercepts = "g", num_trees = 7, dispersed_starts = TRUE, thin = 2, num_cuts = 20, sig_sq_est = 2,
	use_missing_data = TRUE, missing_indicators = TRUE)
bcf = function(...) capture.output(invisible(bart_machine_bcf(X, d$treatment, d$y, num_trees = 5, num_effect_trees = 2, num_burn_in = 5, num_samples = 10,
	num_chains = 1, seed = 7, verbose = TRUE, ...)))
texts = c(texts, "== bcf", bcf())
bcf_given_lines = length(bcf(propensity = 0.3 + 0.4 * d$x1))
write_lines(texts, "messages.txt")

causal = do.call(bart_machine_causal, c(list(X, d$treatment, d$y), small[c("num_trees", "num_burn_in", "num_samples")], list(num_chains = 2, seed = 7, sparse = TRUE))) #as wrappers/options.txt
tidy_lines = function(name, t) vapply(c("estimate", "std.error", "conf.low", "conf.high", "n"), function(w) line(paste0(name, ".", w), t[[w]]), "")
#a causal forest that leaves flagged units out of the averages, where the ATE is not the mean effect over all units
forest = do.call(bart_machine_causal, c(list(X, d$treatment, d$y, method = "bcf", propensity = 0.3 + 0.4 * d$x1, overlap_cut = 0.1, exclude_flagged = TRUE),
	small[c("num_trees", "num_burn_in", "num_samples")], list(num_effect_trees = 5, num_chains = 2, seed = 7)))
stopifnot(forest$num_flagged > 0, forest$num_flagged < nrow(X))
flagged_lines = c(line("forest.num_flagged", forest$num_flagged), tidy_lines("forest", generics::tidy(forest)), tidy_lines("forest_80", generics::tidy(forest, conf.level = 0.8)))
write_lines(c(tidy_lines("tidy", generics::tidy(causal)), tidy_lines("tidy_80", generics::tidy(causal, conf.level = 0.8)), line("bcf_given_message_lines", bcf_given_lines),
	flagged_lines), "causal.txt")
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
