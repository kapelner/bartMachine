# Writes what R gives for quantile models (bartMachine(quantile = ), bart_fit_extended() with the option quantile of c/bart.h) into quantile/:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_quantile_reference.R
# The data are wrappers/data.csv, the predictors x1, x2, g, the response y; the options those of options.txt of that folder (seed 7, 10 trees, 50 burn-in, 100
# samples, 2 chains). The models, each in quantile/<name>.bart (bart_machine_save(), kind 37):
#   upper            quantile = 0.8, without a k, which is 5 then
#   upper_k2         quantile = 0.8, k = 2
#   mixed            quantile = 0.3, linear_covariates = "x2", random_intercepts = "g"
# quantile/<name>.txt: one line per result, its name and its numbers (%.17g, "nan" for NA), column-major:
#   mean, lower, upper, draws        at the first 9 rows of the data, the tenth being a new row like the first but, for mixed, with the new group "d"
#   beta, random_intercepts, tau_sq  get_linear_part() (mixed)
#   sigsqs                           get_sigsqs()
#   summary.<what>                   the numbers of summary() that say how a quantile model fits: sigsq_mean, sig_sq_est, rhat, quantile, prior_k, check_loss,
#                                    PseudoR1, share_below
#   glance.<what>                    glance(), without the counts: rhat, sigma, rmse, r.squared, quantile, check_loss, pseudo.r1
#   test.<what>                      bart_predict_for_test_data() at all rows, with the response in reverse order: y_hat, check_loss, PseudoR1, share_below, e
# quantile/cv.txt: k_fold_cv() in the folds 1, 2, 3, 1, ... with the settings of upper (upper.<what>) and of upper_k2 (upper_k2.<what>): y_hat, check_loss, PseudoR1,
#   share_below
# quantile/messages.txt: summary() of every model, fitted and loaded, each after a line "== <name>.fit" or "== <name>.loaded" (the build time is masked), and
#   bart_machine_convergence_diagnostics() of the fitted ones after "== <name>.convergence"
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(2)
d = read.csv(file.path(here, "wrappers", "data.csv"), stringsAsFactors = TRUE)
X = d[, c("x1", "x2", "g")]
y = d$y
folder = file.path(here, "quantile")
dir.create(folder, showWarnings = FALSE)
line = function(name, values) {
	values = as.numeric(values)
	paste(c(name, ifelse(is.na(values), "nan", sprintf("%.17g", values))), collapse = " ")
}
lines_of = function(prefix, results, names) vapply(names, function(what) line(paste0(prefix, ".", what), results[[what]]), "")
write_lines = function(lines, name) writeLines(lines, file.path(folder, name), useBytes = TRUE)
texts = character(0)
text = function(name, lines) texts <<- c(texts, paste("==", name), sub("built in [0-9.e-]+ secs", "built in <time> secs", lines))
settings = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)
build = function(name, ...) {
	model = do.call(bartMachine, c(list(X, y, ..., verbose = FALSE), settings))
	new = X[c(1:9, 1), ]
	rownames(new) = NULL
	if (!is.null(model$additions$group)) new$g = factor(c(as.character(new$g[1:9]), "d"))
	post = bart_machine_get_posterior(model, new)
	ends = calc_credible_intervals(model, new)
	lines = c(line("mean", post$y_hat), line("lower", ends[, 1]), line("upper", ends[, 2]), line("draws", post$y_hat_posterior_samples), line("sigsqs", get_sigsqs(model)))
	if (!is.null(model$additions$linear) || !is.null(model$additions$group)) {
		part = get_linear_part(model)
		for (what in names(part)) if (!is.null(part[[what]])) lines = c(lines, line(what, part[[what]]))
	}
	lines = c(lines, lines_of("summary", summary(model, verbose = FALSE), c("sigsq_mean", "sig_sq_est", "rhat", "quantile", "prior_k", "check_loss", "PseudoR1", "share_below")),
		lines_of("glance", generics::glance(model), c("rhat", "sigma", "rmse", "r.squared", "quantile", "check_loss", "pseudo.r1")),
		lines_of("test", bart_predict_for_test_data(model, X, rev(y), verbose = FALSE), c("y_hat", "check_loss", "PseudoR1", "share_below", "e")))
	write_lines(lines, paste0(name, ".txt"))
	file = file.path(folder, paste0(name, ".bart"))
	bart_machine_save(model, file)
	text(paste0(name, ".fit"), capture.output(summary(model)))
	text(paste0(name, ".loaded"), capture.output(summary(bart_machine_load(file))))
	text(paste0(name, ".convergence"), capture.output(print(bart_machine_convergence_diagnostics(model, verbose = FALSE))))
}
build("upper", quantile = 0.8)
build("upper_k2", quantile = 0.8, k = 2)
build("mixed", quantile = 0.3, linear_covariates = "x2", random_intercepts = "g")
folds = rep(1:3, length.out = nrow(X))
cv = function(name, ...) lines_of(name, do.call(k_fold_cv, c(list(X, y, folds_vec = folds, quantile = 0.8, ...), settings)), c("y_hat", "check_loss", "PseudoR1", "share_below"))
write_lines(c(cv("upper"), cv("upper_k2", k = 2)), "cv.txt")
write_lines(texts, "messages.txt")
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
