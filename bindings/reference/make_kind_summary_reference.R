# Writes R's print() of the reference models of wrappers/ and multiclass/, which bart_wrapper_summary_text() and bart_multiclass_summary()
# reproduce line for line:
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_kind_summary_reference.R
# wrappers/summary_<kind>_fit.txt: of the model R fits with data.csv and options.txt (bit for bit <kind>.bart), summary_<kind>_loaded.txt:
# of <kind>.bart loaded; multiclass/summary_<method>_fit.txt and summary_<method>_loaded.txt the same. The build time of a fitted multiclass
# model ("built in 0.05 secs") depends on the machine: tests compare that line with the number left out.
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(1)
write_print = function(model, name, file) {
	writeLines(capture.output(print(model)), file.path(here, name, file), useBytes = TRUE)
}
s = list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7, sparse = TRUE) #options.txt

w = file.path(here, "wrappers")
d = read.csv(file.path(w, "data.csv"), stringsAsFactors = FALSE, colClasses = c(g = "character"))
X = data.frame(x1 = d$x1, x2 = d$x2, g = factor(d$g, levels = c("a", "b", "c")))
h = read.csv(file.path(w, "event_times.csv"))
histories = lapply(seq_len(nrow(d)), function(i) h$time[h$subject == i])
fits = list(
	causal = function() do.call(bart_machine_causal, c(list(X, d$treatment, d$y), s)),
	survival = function() do.call(bart_machine_survival, c(list(X, d$time, d$event, num_time_points = 8), s)),
	competing_risks = function() do.call(bart_machine_competing_risks, c(list(X, d$time, d$cause, num_time_points = 8), s)),
	recurrent = function() do.call(bart_machine_recurrent, c(list(X, histories, d$end_time), s)),
	hurdle = function() do.call(bart_machine_hurdle, c(list(X, d$y_hurdle), s)))
for (kind in names(fits)){
	write_print(fits[[kind]](), "wrappers", paste0("summary_", kind, "_fit.txt"))
	write_print(bart_machine_load(file.path(w, paste0(kind, ".bart"))), "wrappers", paste0("summary_", kind, "_loaded.txt"))
}

m = file.path(here, "multiclass")
d = read.csv(file.path(m, "data.csv"), stringsAsFactors = FALSE)
X = data.frame(x1 = d$x1, x2 = d$x2, g = factor(d$g, levels = c("a", "b", "c")))
y = factor(d$y, levels = c("hi", "lo", "mid"))
for (method in c("sequential", "probit_independent", "probit")){
	extra = switch(method, sequential = list(class_order = c("lo", "mid", "hi")), probit = list(reference_class = "lo"), list())
	model = do.call(bartMachine, c(list(X, y, multiclass_method = method, verbose = FALSE), s, extra))
	write_print(model, "multiclass", paste0("summary_", method, "_fit.txt"))
	write_print(bart_machine_load(file.path(m, paste0(method, ".bart"))), "multiclass", paste0("summary_", method, "_loaded.txt"))
}
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
