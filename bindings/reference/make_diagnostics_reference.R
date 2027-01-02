# Writes what R gives for the checks of models of 2.4.0 (check_calibration(), check_posterior_predictive(), check_survival_predictions(), check_causal_assumptions(),
# check_systematic_error_regions(), check_extrapolation(), log_predictive_density()):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_diagnostics_reference.R
# diagnostics/<name>.txt: one line per result, "<name>" and its numbers (%.17g, "nan" for NA), column-major; diagnostics/texts.txt: texts, each after a line "== <name>".
# Every model has 10 trees, 50 burn-in, 100 samples, 1 chain and the seed 11; every check the seed 3 and k_folds = 3 unless something else is said, conf_level 0.95.
# X: the predictors x1, x2, g of wrappers/data.csv; the columns named are of that file. The new data of a check ("new"): X and the response in reverse order.
#
# calibration.txt: check_calibration(num_bins = 5) of the models below: <model>.statistic, .df, .p_value of the tests in their order (by level for classes), .folds, and
#   regressions, counts, hurdle: .pit, .density, .density_lower, .density_upper, .coverage, .coverage_lower, .coverage_upper (at the levels 0.1, 0.25, 0.5, 0.75, 0.9, 0.95 and 0.99),
#       .group_from, .group_to, .group_n, .group_coverage, .group_lower, .group_upper (coverage_by_prediction)
#   classes: .bin_level (the number of the level from 0), .predicted, .observed, .lower, .upper, .bin_n, .calibration_error, .p_hat (rows x levels)
#   <model>_new.<the same>: with new_data = X, new_y = rev(y) (for the model regression, censored with new_y_upper = rev(upper), and class)
# density.txt: log_predictive_density() of the same: <model>.log_density, .se, .mean, .pointwise
#   regression       y
#   heteroskedastic  y, heteroskedastic = TRUE, num_variance_trees = 5
#   nonparametric    y, nonparametric_errors = TRUE
#   log              time, response_transform = "log"
#   mixed            y, linear_covariates = "x2", random_intercepts = "g"
#   censored         time, censored = event == 0
#   soft             y, soft_splits = TRUE
#   poisson, negative_binomial  bart_machine_count(round(3 y_hurdle)), the second with family = "negative_binomial" and exposure = 1 + x1
#   hurdle           bart_machine_hurdle(y_hurdle)
#   class            factor(event, levels = c(1, 0))
#   ordinal          y cut at 0.8 and 1.6 into low < mid < high
#   multiclass       the same levels without their order
# predictive.txt: check_posterior_predictive(num_draws = 40) of the regressions but censored and soft, of the counts and hurdle: <model>.observed, .mean, .lower, .upper, .p_value
#   and .replicated (draws x statistics) of mean, variance, skewness, min, max, share_zeros (skewness and variance are not of a constant response); <model>_folds.<the same>
#   with predictions = "out_of_fold"
# survival.txt: check_survival_predictions(): discrete (bart_machine_survival(time, event)), grid (the same with num_time_points = 8 and times = c(0.5, 1, 2)), aft (of the model
#   censored of log(time)), new (discrete with new_data = X, new_time = rev(time), new_event = rev(event), num_groups = 2): .estimate, .lower, .upper (summary), .n, .observed,
#   .expected, .statistic, .p_value (risk_groups), .time, .brier, .brier_km, .scaled_brier, .predicted, .km, .km_lower, .km_upper, .at_risk (curves), and .survival of grid; aft.response: log(time), which other platforms' log() can give with
#   another last bit
# causal.txt: check_causal_assumptions() of bart_machine_causal(treatment, y): folds (the default), model (propensity = "model", estimand = "ATT"), given (propensity = 0.3 + 0.4 x1,
#   estimand = "ATC"): .propensity, .weights, and every column of numbers of .overlap, .balance, .sensitivity, .benchmarks as <check>.<table>.<column>
# regions.txt: check_systematic_error_regions(num_sign_flips = 39): regression, class, poisson, hurdle, and deep (regression with new data, max_depth = 3, min_size = 5) and
#   elsewhere (regression, search_in = the columns time and end_time): .n, .mean_error,
#   .lower, .upper, .statistic, .p_value, .share_of_mse, .errors, .region_of_record; their names are in texts.txt
# extrapolation.txt: check_extrapolation() of regression, multiclass and mixed at the first 5 rows of X with x1 = -1, 0.2, 0.5, 3, 0.7 and x2 = 0.5, 0.5, 9, -9, 0.1:
#   .dissimilarity, .flagged, .nearest, .training, .threshold, .weights; outside is in texts.txt, a line per row
#
# For the C interface (cpp_tests/test_model_checks.py), what the files above leave out, by the same models and more, in files of their own:
# more_calibration.txt, more_density.txt: check_calibration(num_bins = 5) and log_predictive_density() as above
#   <model>_new: at X with new_y = the response in reverse order, of all the models above but soft, regression, class and censored; poisson_new and negative_binomial_new have new_exposure = 1 + x2
#   class_parts      factor(event, levels = c(1, 0)), linear_covariates = "x2", random_intercepts = "g"; also _new
#   ordinal_parts    ordinal, linear_covariates = "x2"
#   log_parts        time, response_transform = "log", linear_covariates = "x2", heteroskedastic = TRUE, num_variance_trees = 5; also _new
#   incomplete       y, use_missing_data = TRUE and missing_indicators = TRUE, x1 missing in the rows 3, 13, ..., 73 and g in 5, 25, 45, 65; also _new (at the same X)
#   settings         y with k_folds = Inf (leave-one-out), num_chains = 2, s_sq_y = "var" and num_trees = 5: density only
#   given_folds      regression with folds_vec = rep(c(7, 2, 9, 2), 20)
#   given_groups     regression with num_groups = 3, coverage_level = 0.8: calibration only
#   sequential, probit, logit  multiclass with that multiclass_method (the second with 50 as its member probit_num_mc)
# more_predictive.txt: check_posterior_predictive() with the default statistics (num_draws = 1000, so all 100 draws): log_parts.<the columns> and poisson_default.<the columns> (of poisson); functions: poisson with
#   statistics = list(above = function(y) mean(y > 2), "max", function(y) sum(y^2), max = "min", "max"), num_draws = 40, conf_level = 0.8
# more_survival.txt: check_survival_predictions() of aft (as above) at new data, aft_new; of the model censored of the time itself (log_scale = FALSE), time and time_new, the second with
#   times = c(0.5, 1), num_groups = 1; settings: discrete with conf_level = 0.8, num_groups = 5 and folds_vec as above
# more_causal.txt: check_causal_assumptions() of binary (treatment, event as a factor with event_level = "1"), scores (y, propensity = 0.3 + 0.4 x1 given to the model), bcf (method = "bcf",
#   num_trees = 10, num_effect_trees = 5, num_burn_in = 50, num_samples = 100, num_chains = 1, seed = 11) and none (y, propensity = FALSE, conf_level = 0.9), all with k_folds = 3
# more_regions.txt: check_systematic_error_regions(num_sign_flips = 39): mixed, ordinary settings; negative_binomial_new (new_exposure = 1 + x2), hurdle_new, class_new; censored_new; incomplete
# more_extrapolation.txt: check_extrapolation() of heteroskedastic, class_parts, ordinal, quantile (y, quantile = 0.3) at the rows above, and of incomplete at its own first 5 rows
# printed.txt: what print() writes of some of the results: survival.<name>, causal.<name> (by print.bartMachine_check()), and the data frames calibration.<name>, density.<name>,
#   predictive.<name>, regions.<name>, extrapolation.<name>; <name>.digits5 with digits = 5
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
dir.create(file.path(here, "diagnostics"), showWarnings = FALSE)
set_bart_machine_num_cores(2)
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
columns_of = function(name, d, columns = names(d)[vapply(d, function(v) is.numeric(v) || is.logical(v), NA)], as = columns)
	vapply(seq_along(columns), function(k) line(paste0(name, ".", as[k]), d[[columns[k]]]), "")
write_lines = function(lines, name) writeLines(lines, file.path(here, "diagnostics", name), useBytes = TRUE)
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste("==", name), lines)

d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
small = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 1, seed = 11)
bart = function(y, ...) do.call(bartMachine, c(list(X, y, verbose = FALSE), small, list(...)))
wrapper = function(f, ...) do.call(f, c(list(X, ...), small))
level = cut(d$y, c(-Inf, 0.8, 1.6, Inf), labels = c("low", "mid", "high"))
counts = round(3 * d$y_hurdle)
models = list(
	regression = bart(d$y),
	heteroskedastic = bart(d$y, heteroskedastic = TRUE, num_variance_trees = 5),
	nonparametric = bart(d$y, nonparametric_errors = TRUE),
	log = bart(d$time, response_transform = "log"),
	mixed = bart(d$y, linear_covariates = "x2", random_intercepts = "g"),
	censored = bart(d$time, censored = d$event == 0),
	soft = bart(d$y, soft_splits = TRUE),
	poisson = wrapper(bart_machine_count, counts),
	negative_binomial = wrapper(bart_machine_count, counts, family = "negative_binomial", exposure = 1 + d$x1),
	hurdle = wrapper(bart_machine_hurdle, d$y_hurdle),
	class = bart(factor(d$event, levels = c(1, 0))),
	ordinal = bart(factor(level, ordered = TRUE)),
	multiclass = bart(level))
check = function(f, ...) f(..., seed = 3, plot = FALSE)

calibration_lines = function(name, t) {
	out = c(columns_of(name, t, c("statistic", "df", "p_value")), if (!is.null(attr(t, "folds"))) line(paste0(name, ".folds"), attr(t, "folds")))
	if (!is.null(attr(t, "pit"))) {
		h = attr(t, "histogram")
		some = attr(t, "coverage")[c(10, 25, 50, 75, 90, 95, 99), ]
		return(c(out, line(paste0(name, ".pit"), attr(t, "pit")), line(paste0(name, ".density"), h$density), line(paste0(name, ".density_lower"), h$lower[1]),
			line(paste0(name, ".density_upper"), h$upper[1]),
			columns_of(name, some, c("coverage", "lower", "upper"), c("coverage", "coverage_lower", "coverage_upper")),
			local({ g = attr(t, "coverage_by_prediction"); columns_of(name, g, names(g), paste0("group_", names(g))) })))
	}
	b = attr(t, "bins")
	c(out, line(paste0(name, ".bin_level"), match(b$level, colnames(attr(t, "p_hat"))) - 1), columns_of(name, b, c("predicted", "observed", "lower", "upper", "n"),
		c("predicted", "observed", "lower", "upper", "bin_n")), line(paste0(name, ".calibration_error"), attr(t, "calibration_error")), line(paste0(name, ".p_hat"), attr(t, "p_hat")))
}
reversed = list(regression = list(new_y = rev(d$y)), class = list(new_y = factor(rev(d$event), levels = c(1, 0))),
	censored = list(new_y = rev(d$time), new_y_upper = rev(ifelse(d$event == 0, Inf, d$time))))
calibration = density = character(0)
density_lines = function(name, t) c(columns_of(name, t, c("log_density", "se", "mean")), line(paste0(name, ".pointwise"), attr(t, "pointwise")))
for (name in names(models)) {
	calibration = c(calibration, calibration_lines(name, check(check_calibration, models[[name]], k_folds = 3, num_bins = 5)))
	density = c(density, density_lines(name, log_predictive_density(models[[name]], k_folds = 3, seed = 3)))
	if (name %in% names(reversed)) {
		arguments = c(list(models[[name]], new_data = X), reversed[[name]])
		calibration = c(calibration, calibration_lines(paste0(name, "_new"), do.call(check_calibration, c(arguments, list(num_bins = 5, seed = 3, plot = FALSE)))))
		density = c(density, density_lines(paste0(name, "_new"), do.call(log_predictive_density, c(arguments, list(seed = 3)))))
	}
}
write_lines(calibration, "calibration.txt")
write_lines(density, "density.txt")

statistics = c("mean", "variance", "skewness", "min", "max", "share_zeros")
write_lines(unlist(lapply(setdiff(names(models), c("censored", "soft", "class", "ordinal", "multiclass")), function(name) unlist(lapply(c("in_sample", "out_of_fold"), function(how) {
	t = check(check_posterior_predictive, models[[name]], statistics = statistics, predictions = how, k_folds = 3, num_draws = 40)
	to = if (how == "in_sample") name else paste0(name, "_folds")
	c(columns_of(to, t, c("observed", "mean", "lower", "upper", "p_value")), line(paste0(to, ".replicated"), attr(t, "replicated")))
})))), "predictive.txt")

survival_lines = function(name, e) c(columns_of(name, e$summary, c("estimate", "lower", "upper")), columns_of(name, e$risk_groups, c("n", "observed", "expected", "statistic", "p_value")),
	columns_of(name, e$brier), columns_of(name, e$curves, c("predicted", "observed", "lower", "upper", "at_risk"), c("predicted", "km", "km_lower", "km_upper", "at_risk")),
	if (name == "grid") line(paste0(name, ".survival"), e$survival))
discrete = wrapper(bart_machine_survival, d$time, d$event)
grid = wrapper(bart_machine_survival, d$time, d$event, num_time_points = 8)
write_lines(c(survival_lines("discrete", check(check_survival_predictions, discrete, k_folds = 3)),
	survival_lines("grid", check(check_survival_predictions, grid, k_folds = 3, times = c(0.5, 1, 2))),
	line("aft.response", log(d$time)), survival_lines("aft", check(check_survival_predictions, bart(log(d$time), censored = d$event == 0), k_folds = 3)),
	survival_lines("new", check(check_survival_predictions, discrete, new_data = X, new_time = rev(d$time), new_event = rev(d$event), num_groups = 2))), "survival.txt")

causal_lines = function(name, e) c(line(paste0(name, ".propensity"), e$propensity), line(paste0(name, ".weights"), e$weights),
	unlist(lapply(c("overlap", "balance", "sensitivity", "benchmarks"), function(table) columns_of(paste0(name, ".", table), e[[table]]))))
effect = wrapper(bart_machine_causal, d$treatment, d$y)
write_lines(c(causal_lines("folds", check(check_causal_assumptions, effect, k_folds = 3)), causal_lines("model", check(check_causal_assumptions, effect, propensity = "model", estimand = "ATT")),
	causal_lines("given", check(check_causal_assumptions, effect, propensity = 0.3 + 0.4 * d$x1, estimand = "ATC"))), "causal.txt")

regions = list(regression = list(), class = list(), poisson = list(), hurdle = list(), deep = list(new_data = X, new_y = rev(d$y), max_depth = 3, min_size = 5),
	elsewhere = list(search_in = d[, c("time", "end_time")]))
write_lines(unlist(lapply(names(regions), function(name) {
	t = do.call(check_systematic_error_regions, c(list(models[[if (name %in% c("deep", "elsewhere")) "regression" else name]], num_sign_flips = 39, k_folds = 3, seed = 3, plot = FALSE), regions[[name]]))
	text(paste0("regions.", name), t$region)
	c(columns_of(name, t), line(paste0(name, ".errors"), attr(t, "errors")), line(paste0(name, ".region_of_record"), attr(t, "region_of_record")))
})), "regions.txt")

far = X[1 : 5, ]
far$x1 = c(-1, 0.2, 0.5, 3, 0.7)
far$x2 = c(0.5, 0.5, 9, -9, 0.1)
write_lines(unlist(lapply(c("regression", "multiclass", "mixed"), function(name) {
	t = check_extrapolation(models[[name]], far, plot = FALSE)
	text(paste0("extrapolation.", name), t$outside)
	c(columns_of(name, t), line(paste0(name, ".training"), attr(t, "training")), line(paste0(name, ".threshold"), attr(t, "threshold")), line(paste0(name, ".weights"), attr(t, "weights")))
})), "extrapolation.txt")
write_lines(texts, "texts.txt")

#---- what the C interface is compared with besides ----
texts = character(0)
printed = character(0)
print_of = function(name, value, ...) printed <<- c(printed, paste("==", name), capture.output(print(value, ...)))
options(width = 80)
X_missing = X
X_missing$x1[seq(3, 73, 10)] = NA
X_missing$g[seq(5, 65, 20)] = NA
all_folds = rep(c(7, 2, 9, 2), 20)
event_level = factor(d$event, levels = c(1, 0))
models$class_parts = bart(event_level, linear_covariates = "x2", random_intercepts = "g")
models$ordinal_parts = bart(factor(level, ordered = TRUE), linear_covariates = "x2")
models$log_parts = bart(d$time, response_transform = "log", linear_covariates = "x2", heteroskedastic = TRUE, num_variance_trees = 5)
models$incomplete = do.call(bartMachine, c(list(X_missing, d$y, verbose = FALSE, use_missing_data = TRUE, missing_indicators = TRUE), small))
models$sequential = bart(level, multiclass_method = "sequential")
models$probit = bart(level, multiclass_method = "probit")
models$probit$probit_num_mc = 50L
models$logit = bart(level, multiclass_method = "logit")
models$quantile = bart(d$y, quantile = 0.3)
models$settings = do.call(bartMachine, c(list(X, d$y, verbose = FALSE, s_sq_y = "var"), modifyList(small, list(num_trees = 5, num_chains = 2))))
response = list(heteroskedastic = d$y, nonparametric = d$y, log = d$time, mixed = d$y, poisson = counts, negative_binomial = counts, hurdle = d$y_hurdle, ordinal = level, multiclass = level,
	class_parts = event_level, log_parts = d$time, incomplete = d$y)
new_arguments = function(name) c(list(new_data = if (name == "incomplete") X_missing else X, new_y = rev(response[[name]])), if (name %in% c("poisson", "negative_binomial")) list(new_exposure = 1 + d$x2))
calibration = density = character(0)
for (name in names(response)) {
	arguments = c(list(models[[name]]), new_arguments(name), list(seed = 3))
	calibration = c(calibration, calibration_lines(paste0(name, "_new"), do.call(check_calibration, c(arguments, list(num_bins = 5, plot = FALSE)))))
	density = c(density, density_lines(paste0(name, "_new"), do.call(log_predictive_density, arguments)))
}
for (name in c("class_parts", "ordinal_parts", "log_parts", "incomplete", "sequential", "probit", "logit")) {
	calibration = c(calibration, calibration_lines(name, check(check_calibration, models[[name]], k_folds = 3, num_bins = 5)))
	density = c(density, density_lines(name, log_predictive_density(models[[name]], k_folds = 3, seed = 3)))
}
calibration = c(calibration, calibration_lines("given_folds", check(check_calibration, models$regression, folds_vec = all_folds, num_bins = 5)))
given_groups = check(check_calibration, models$regression, k_folds = 3, num_bins = 5, num_groups = 3, coverage_level = 0.8)
calibration = c(calibration, calibration_lines("given_groups", given_groups))
density = c(density, density_lines("settings", log_predictive_density(models$settings, k_folds = Inf, seed = 3)))
write_lines(calibration, "more_calibration.txt")
write_lines(density, "more_density.txt")
for (name in c("regression", "class", "multiclass", "poisson")) print_of(paste0("calibration.", name), check(check_calibration, models[[name]], k_folds = 3, num_bins = 5))
print_of("calibration.given_groups", given_groups)
print_of("density.regression", log_predictive_density(models$regression, k_folds = 3, seed = 3))

predictive_lines = function(name, t) c(columns_of(name, t, c("observed", "mean", "lower", "upper", "p_value")), line(paste0(name, ".replicated"), attr(t, "replicated")))
own = list(above = function(y) mean(y > 2), "max", function(y) sum(y^2), max = "min", "max")
of_functions = check(check_posterior_predictive, models$poisson, statistics = own, num_draws = 40, conf_level = 0.8)
of_regression = check(check_posterior_predictive, models$log_parts)
of_counts = check(check_posterior_predictive, models$poisson)
text("predictive.functions", of_functions$statistic)
text("predictive.log_parts", of_regression$statistic)
text("predictive.poisson_default", of_counts$statistic)
write_lines(c(predictive_lines("log_parts", of_regression), predictive_lines("poisson_default", of_counts), predictive_lines("functions", of_functions)), "more_predictive.txt")
print_of("predictive.poisson_default", of_counts)
print_of("predictive.functions", of_functions)

of_log_time = bart(log(d$time), censored = d$event == 0)
new_subjects = list(new_data = X, new_time = rev(d$time), new_event = rev(d$event))
checks = list(
	aft_new = do.call(check, c(list(check_survival_predictions, of_log_time), new_subjects)),
	time = check(check_survival_predictions, models$censored, log_scale = FALSE, k_folds = 3),
	time_new = do.call(check, c(list(check_survival_predictions, models$censored, log_scale = FALSE, times = c(0.5, 1), num_groups = 1), new_subjects)),
	settings = check(check_survival_predictions, discrete, conf_level = 0.8, num_groups = 5, folds_vec = all_folds))
write_lines(unlist(lapply(names(checks), function(name) survival_lines(name, checks[[name]]))), "more_survival.txt")
for (name in names(checks)) print_of(paste0("survival.", name), checks[[name]])
print_of("survival.discrete", check(check_survival_predictions, discrete, k_folds = 3))
print_of("survival.settings.digits5", checks$settings, digits = 5)

checks = list(
	binary = check(check_causal_assumptions, wrapper(bart_machine_causal, d$treatment, factor(d$event), event_level = "1"), k_folds = 3),
	scores = check(check_causal_assumptions, wrapper(bart_machine_causal, d$treatment, d$y, propensity = 0.3 + 0.4 * d$x1), k_folds = 3),
	bcf = check(check_causal_assumptions, wrapper(bart_machine_causal, d$treatment, d$y, method = "bcf", num_effect_trees = 5), k_folds = 3),
	none = check(check_causal_assumptions, wrapper(bart_machine_causal, d$treatment, d$y, propensity = FALSE, conf_level = 0.9), k_folds = 3))
write_lines(unlist(lapply(names(checks), function(name) causal_lines(name, checks[[name]]))), "more_causal.txt")
for (name in names(checks)) print_of(paste0("causal.", name), checks[[name]])
print_of("causal.model", check(check_causal_assumptions, effect, propensity = "model", estimand = "ATT"))
print_of("causal.bcf.digits5", checks$bcf, digits = 5)

regions = list(mixed = list(), incomplete = list(), negative_binomial_new = new_arguments("negative_binomial"), hurdle_new = new_arguments("hurdle"),
	class_new = list(new_data = X, new_y = rev(event_level)), censored_new = list(new_data = X, new_y = rev(d$time)))
write_lines(unlist(lapply(names(regions), function(name) {
	t = do.call(check_systematic_error_regions, c(list(models[[sub("_new$", "", name)]], num_sign_flips = 39, k_folds = 3, seed = 3, plot = FALSE), regions[[name]]))
	text(paste0("regions.", name), t$region)
	print_of(paste0("regions.", name), t)
	c(columns_of(name, t), line(paste0(name, ".errors"), attr(t, "errors")), line(paste0(name, ".region_of_record"), attr(t, "region_of_record")))
})), "more_regions.txt")

write_lines(unlist(lapply(c("heteroskedastic", "class_parts", "ordinal", "quantile", "incomplete"), function(name) {
	t = check_extrapolation(models[[name]], if (name == "incomplete") X_missing[1 : 5, ] else far, plot = FALSE)
	text(paste0("extrapolation.", name), t$outside)
	print_of(paste0("extrapolation.", name), t)
	c(columns_of(name, t), line(paste0(name, ".training"), attr(t, "training")), line(paste0(name, ".threshold"), attr(t, "threshold")), line(paste0(name, ".weights"), attr(t, "weights")))
})), "more_extrapolation.txt")
write_lines(texts, "more_texts.txt")
write_lines(printed, "printed.txt")
