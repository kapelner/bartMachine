# Checks the multiclass reference models of multiclass/ against R: R fits each from data.csv with the settings of options.txt and must save
# the same bytes, and R's predictions on each file must be the numbers of its *_predictions.txt, exactly.
# Rscript check_multiclass_in_r.R (with R_LIBS naming a library where bartMachine of this tree is installed)
suppressMessages(library(bartMachine))
args = commandArgs(FALSE)
here = file.path(dirname(normalizePath(sub("^--file=", "", args[grep("^--file=", args)]))), "multiclass")
d = read.csv(file.path(here, "data.csv"), stringsAsFactors = FALSE)
X = data.frame(x1 = d$x1, x2 = d$x2, g = factor(d$g, levels = c("a", "b", "c")))
y = factor(d$y, levels = c("hi", "lo", "mid"))
expected = function(name){
  l = strsplit(readLines(file.path(here, paste0(name, "_predictions.txt"))), " ")
  setNames(lapply(l, function(v) as.numeric(v[-1])), vapply(l, `[`, "", 1))
}
failures = 0
same = function(label, a, b){
  a = as.numeric(unlist(a)); b = as.numeric(unlist(b))
  ok = identical(a, b)
  if (!ok) failures <<- failures + 1
  cat(sprintf("%-55s %s\n", label, if (ok) "identical" else "DIFFERENT"))
}
bytes = function(file) as.integer(readBin(file, "raw", file.size(file)))
for (method in c("sequential", "probit_independent", "probit")){
  extra = switch(method, sequential = list(class_order = c("lo", "mid", "hi")), probit = list(reference_class = "lo"), list())
  m = do.call(bartMachine, c(list(X, y, num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7,
                                  multiclass_method = method, verbose = FALSE), extra))
  file = tempfile(fileext = ".bart")
  bart_machine_save(m, file)
  same(paste(method, "file of R's fit = reference file"), bytes(file), bytes(file.path(here, paste0(method, ".bart"))))
  e = expected(method)
  same(paste(method, "in-sample probabilities"), m$p_hat_train, e$fit.p_hat_train)
  loaded = bart_machine_load(file.path(here, paste0(method, ".bart")))
  same(paste(method, "class labels of the file"), as.numeric(identical(loaded$y_levels, levels(y))), 1)
  posterior = bart_machine_get_posterior(loaded, X[1:10, ])
  same(paste(method, "probabilities"), posterior$y_hat, e$probabilities.mean)
  same(paste(method, "draws of the probabilities"), posterior$y_hat_posterior_samples, e$probabilities.draws)
  same(paste(method, "credible intervals"), calc_credible_intervals(loaded, X[1:10, ]), e$credible_intervals)
}
cat(if (failures == 0) "RESULT all identical\n" else sprintf("RESULT %d DIFFERENT\n", failures))
quit(status = failures > 0)
