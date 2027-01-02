# Writes what R gives with summarize_posterior_via = "mean", "median" and "mode" (bart_predict_via(), bart_extended_predict_via() and bart_k_fold_cv_via() of c/bart.h):
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_posterior_summary_reference.R
# posterior_summary/unreliable.bart: the model of time of wrappers/data.csv (predictors x1, x2, g; options those of options.txt of that folder: seed 7, 10 trees, 50 burn-in, 100 samples,
#   2 chains) with response_transform = "log", heteroskedastic = TRUE, num_variance_trees = 5 and variance_prior_sd = 10, a prior with which a few draws rule the mean at some rows
# posterior_summary/numbers.txt: one line per result, its name and its numbers (%.17g, "nan" for NA). <via> is mean, median or mode:
#   <model>.<via>            predict() at all rows of wrappers/data.csv of quantile/upper.bart (upper), extended/heteroskedastic.bart (heteroskedastic), extended/of_log.bart (of_log) and
#                            unreliable.bart (unreliable), loaded; regression.<via>: of regression/model.bart at the rows of regression/data.csv
#   test.<via>.<what>        bart_predict_for_test_data() of regression/model.bart with the response in reverse order: L1_err, L2_err, rmse
#   test_upper.<via>.<what>  the same of quantile/upper.bart with y of wrappers/data.csv in reverse order: check_loss, PseudoR1, share_below
#   cv.<via>.<what>          k_fold_cv() of y in the folds 1, 2, 3, 1, ... with the options above: y_hat, L1_err, L2_err, rmse, PseudoRsq
#   cv_hetero.<via>.<what>   the same with heteroskedastic = TRUE, num_variance_trees = 5
#   cv_log.<via>.<what>      of time with response_transform = "log"
#   cv_unreliable.<via>.<what>  of time with the settings of unreliable.bart
#   unreliable_means, cv_unreliable_means  the numbers of rows that the two warnings name
# posterior_summary/warnings.txt: the warning of predict() and that of k_fold_cv(), a line each
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(2)
options(bartMachine.verbose = FALSE)
d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
plain = read.csv(file.path(here, "regression", "data.csv"), stringsAsFactors = TRUE, na.strings = "")
folder = file.path(here, "posterior_summary")
dir.create(folder, showWarnings = FALSE)
settings = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)
wild = list(response_transform = "log", heteroskedastic = TRUE, num_variance_trees = 5, variance_prior_sd = 10)
bart_machine_save(do.call(bartMachine, c(list(X, d$time, verbose = FALSE), wild, settings)), file.path(folder, "unreliable.bart"))

lines = warnings = character(0)
add = function(name, values) lines <<- c(lines, paste(c(name, ifelse(is.na(values), "nan", ifelse(is.infinite(values), "inf", sprintf("%.17g", values)))), collapse = " "))
#the value, and its warning, if there is one, to warnings
told = function(expr) withCallingHandlers(expr, warning = function(w){
	warnings <<- c(warnings, conditionMessage(w))
	invokeRestart("muffleWarning")
})
load = function(...) bart_machine_load(file.path(here, ...))
models = list(upper = load("quantile", "upper.bart"), heteroskedastic = load("extended", "heteroskedastic.bart"), of_log = load("extended", "of_log.bart"), unreliable = load("posterior_summary", "unreliable.bart"))
regression = load("regression", "model.bart")
folds = rep(1:3, length.out = nrow(X))
for (via in c("mean", "median", "mode")) {
	add(paste0("regression.", via), predict(regression, plain[names(plain) != "y"], summarize_posterior_via = via))
	for (name in names(models)) add(paste0(name, ".", via), told(predict(models[[name]], X, summarize_posterior_via = via)))
	test = bart_predict_for_test_data(regression, plain[names(plain) != "y"], rev(plain$y), summarize_posterior_via = via)
	for (what in c("L1_err", "L2_err", "rmse")) add(paste("test", via, what, sep = "."), test[[what]])
	test = bart_predict_for_test_data(models$upper, X, rev(d$y), summarize_posterior_via = via)
	for (what in c("check_loss", "PseudoR1", "share_below")) add(paste("test_upper", via, what, sep = "."), test[[what]])
}
stopifnot(length(warnings) == 1) #of unreliable with the mean
for (via in c("mean", "median", "mode")) {
	cv = function(name, y, ...) {
		r = told(do.call(k_fold_cv, c(list(X, y, folds_vec = folds, summarize_posterior_via = via, ...), settings)))
		for (what in c("y_hat", "L1_err", "L2_err", "rmse", "PseudoRsq")) add(paste(name, via, what, sep = "."), r[[what]])
	}
	cv("cv", d$y)
	cv("cv_hetero", d$y, heteroskedastic = TRUE, num_variance_trees = 5)
	cv("cv_log", d$time, response_transform = "log")
	do.call(cv, c(list("cv_unreliable", d$time), wild))
}
stopifnot(length(warnings) == 2)
number = function(text) as.integer(sub("^The predictions of ([0-9]+) of the .*", "\\1", text))
add("unreliable_means", number(warnings[1]))
add("cv_unreliable_means", number(warnings[2]))
writeLines(lines, file.path(folder, "numbers.txt"), useBytes = TRUE)
writeLines(warnings, file.path(folder, "warnings.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
