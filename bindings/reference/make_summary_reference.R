# Writes R's summary() of the reference models, which every binding's summary reproduces line for line:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_summary_reference.R
# summary_fit.txt: of the model R fits with the options of options.txt (bit for bit the reference model); summary_loaded.txt: of
# model.bart loaded; classification/summary_fit_prob_rule_0.7.txt: the same with prob_rule_class = 0.7; summary_held_out.txt: of the first model, with
# new_data = X and new_y = rev(y) (the training data with the response in reverse order, in place of test data). The classification models'
# levels are "1" and "0", the response coded 1 first. The build time ("built in 0 secs") depends on the machine: tests compare that
# line with the number left out.
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(1)
data_of = function(name) {
	d = read.csv(file.path(here, name, "data.csv"), stringsAsFactors = TRUE, na.strings = "")
	list(X = d[, c("x1", "x2", "group")], y = d$y)
}
write_summary = function(model, name, file, ...) {
	writeLines(capture.output(print(model, ...)), file.path(here, name, file), useBytes = TRUE)
}
small = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, verbose = FALSE)
r = data_of("regression")
write_summary(do.call(bartMachine, c(list(r$X, r$y, seed = 11), small)), "regression", "summary_fit.txt")
write_summary(do.call(bartMachine, c(list(r$X, r$y, seed = 11), small)), "regression", "summary_held_out.txt", new_data = r$X, new_y = rev(r$y))
write_summary(bart_machine_load(file.path(here, "regression", "model.bart")), "regression", "summary_loaded.txt")
k = data_of("classification")
y = factor(k$y, levels = c(1, 0))
missing = list(seed = 12, use_missing_data = TRUE, missing_indicators = TRUE)
write_summary(do.call(bartMachine, c(list(k$X, y), missing, small)), "classification", "summary_fit.txt")
write_summary(do.call(bartMachine, c(list(k$X, y), missing, small)), "classification", "summary_held_out.txt", new_data = k$X, new_y = rev(y))
write_summary(do.call(bartMachine, c(list(k$X, y, prob_rule_class = 0.7), missing, small)), "classification", "summary_fit_prob_rule_0.7.txt")
write_summary(bart_machine_load(file.path(here, "classification", "model.bart")), "classification", "summary_loaded.txt")
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
