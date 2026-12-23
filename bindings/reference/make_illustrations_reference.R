# Writes what R draws with bartMachine(print_tree_illustrations = TRUE), for bart_tree_layout_json(), bart_tree_illustration() and bart_print_tree_illustrations():
#   R_LIBS=<a private library with this checkout's bartMachine> Rscript make_illustrations_reference.R
# illustrations/layouts.txt, fields separated by tabs:
#   size <model> <sample> <width> <height>                             of the PNG file that R writes, read from the file
#   node <model> <sample> <tree> <x> <depth> <left> <label>            a line per node, in the order of bart_node_table(): its place, the position of its left
#                                                                      daughter in its tree (from 0; -1: a leaf) and what R writes there. <x> as %.17g
# The samples and trees count from 1. The models:
#   regression, classification            the files model.bart of these folders (samples 1 and 40)
#   mixed, mixed_class, censored, ordinal, heteroskedastic   the files of extended/ (samples 1 and 40): the trees of f(x)
#   of_log, of_log_mixed   the files of extended/ (samples 1 and 40): the trees of models of log(y), whose leaf values are on that scale
#   and fits to regression/data.csv (y ~ x1 + x2 + group), all samples of each, with seed = 5, num_chains = 1 and the defaults, but
#   small     num_trees = 3, num_burn_in = 50, num_samples = 4: what the tests of the languages' packages fit
#   small_log the same with response_transform = "log", of y - min(y) + 1
#   stump     num_trees = 1, num_burn_in = 0, num_samples = 2, alpha = 1e-6: a tree that never grows
#   deep      num_trees = 2, num_burn_in = 200, num_samples = 2, alpha = 0.99, beta = 0.1, of 1e6 y on x1 and 1e-5 x2: labels in scientific notation
#   many      num_trees = 200, num_burn_in = 50, num_samples = 1: wider than the widest picture
suppressMessages(library(bartMachine))
here = local({ a = commandArgs(FALSE); f = sub("^--file=", "", a[grep("^--file=", a)]); if (length(f)) dirname(normalizePath(f)) else "." })
set_bart_machine_num_cores(1)
lines = character(0)
add = function(name, model, samples = seq_len(model$num_iterations_after_burn_in)){
	folder = tempfile("illustrations")
	dir.create(folder)
	files = bartMachine:::print_tree_illustrations_to_files(model, samples, folder, verbose = FALSE)
	stopifnot(basename(files) == sprintf("BART_sample_%05d.png", samples), file.exists(files))
	for (i in seq_along(samples)){
		size = readBin(readBin(files[i], "raw", 24)[17:24], "integer", 2, size = 4, endian = "big")
		lines <<- c(lines, paste("size", name, samples[i], size[1], size[2], sep = "\t"))
		trees = bartMachine:::tree_layouts(model, samples[i])
		for (m in seq_along(trees)){
			t = trees[[m]]
			lines <<- c(lines, paste("node", name, samples[i], m, sprintf("%.17g", t$x), t$depth, ifelse(t$split, t$left - 1, -1), t$label, sep = "\t"))
		}
	}
	cat(name, ":", sum(file.size(files)), "bytes in", length(files), "files\n")
	unlink(folder, recursive = TRUE)
}
for (name in c("regression", "classification")) add(name, bart_machine_load(file.path(here, name, "model.bart")), c(1, 40))
for (name in c("mixed", "mixed_class", "censored", "ordinal", "heteroskedastic", "of_log", "of_log_mixed")) add(name, bart_machine_load(file.path(here, "extended", paste0(name, ".bart"))), c(1, 40))
d = read.csv(file.path(here, "regression", "data.csv"), stringsAsFactors = TRUE, na.strings = "")
X = d[, c("x1", "x2", "group")]
fit = function(X, y, ...) bartMachine(X, y, ..., num_chains = 1, seed = 5, verbose = FALSE)
add("small", fit(X, d$y, num_trees = 3, num_burn_in = 50, num_samples = 4))
add("small_log", fit(X, d$y - min(d$y) + 1, num_trees = 3, num_burn_in = 50, num_samples = 4, response_transform = "log"))
add("stump", fit(X, d$y, num_trees = 1, num_burn_in = 0, num_samples = 2, alpha = 1e-6))
add("deep", fit(data.frame(x1 = d$x1, x2 = 1e-5 * d$x2), 1e6 * d$y, num_trees = 2, num_burn_in = 200, num_samples = 2, alpha = 0.99, beta = 0.1))
add("many", fit(X, d$y, num_trees = 200, num_burn_in = 50, num_samples = 1))
dir.create(file.path(here, "illustrations"), showWarnings = FALSE)
writeLines(lines, file.path(here, "illustrations", "layouts.txt"), useBytes = TRUE)
cat("written with bartMachine", as.character(packageVersion("bartMachine")), "\n")
