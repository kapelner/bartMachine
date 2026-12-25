# Tests a package of the GPU library from R, end to end: a model is fitted, and its predictions on the GPU are compared with the CPU's.
#   Rscript gpu/test_from_R.R PACKAGE_FOLDER [auto|nvidia|amd|intel|apple]
# PACKAGE_FOLDER is the unpacked package (gpu/README.md). bartMachine must be installed. It ends with a line RESULT ok or RESULT fail.
arguments = commandArgs(TRUE)
if (length(arguments) < 1) stop("usage: Rscript test_from_R.R PACKAGE_FOLDER [auto|nvidia|amd|intel|apple]")
vendor = if (length(arguments) > 1) arguments[2] else "auto"
library_file = list.files(arguments[1], "^(lib)?bartmachine_gpu\\.(dll|so|dylib)$", full.names = TRUE)
if (length(library_file) != 1) stop("there is no GPU library in ", arguments[1])
Sys.setenv(BARTMACHINE_GPU_LIBRARY = normalizePath(library_file)) # before bartMachine first looks for a GPU
if (Sys.getenv("ACPP_DEBUG_LEVEL") == "") Sys.setenv(ACPP_DEBUG_LEVEL = "1")
suppressPackageStartupMessages(library(bartMachine))
options(bartMachine.verbose = FALSE)
cat("bartMachine", format(packageVersion("bartMachine")), "in", R.version.string, "on", R.version$platform, "\n")
set_bart_machine_num_cores(max(1, parallel::detectCores() %/% 2))

print(bart_machine_gpu_devices())
set_bart_machine_gpu(vendor)
if (startsWith(bart_machine_gpu_status(), "CPU")){
  cat(bart_machine_gpu_status(), "\nRESULT fail\n")
  quit(status = 1)
}

set.seed(1)
n = 500
n_new = 20000
draw_X = function(n) data.frame(matrix(runif(5 * n), n, dimnames = list(NULL, paste0("x", 1 : 5))), group = factor(sample(c("a", "b", "c"), n, TRUE)))
friedman = function(X) 10 * sin(pi * X$x1 * X$x2) + 20 * (X$x3 - 0.5)^2 + 10 * X$x4 + 5 * X$x5 + 2 * (X$group == "b")
X = draw_X(n)
y = friedman(X) + rnorm(n)
X_new = draw_X(n_new)
regression = bartMachine(X, y, seed = 1)
classification = bartMachine(X, factor(ifelse(y > median(y), "high", "low"), levels = c("high", "low")), seed = 1)

failed = 0
compare = function(name, scale, f){
  set_bart_machine_gpu("off")
  cpu_time = system.time(cpu <- f())[["elapsed"]]
  set_bart_machine_gpu(vendor)
  invisible(f()) # the first use compiles the kernels
  gpu_time = system.time(gpu <- f())[["elapsed"]]
  used = bart_machine_gpu_status()
  difference = max(abs(as.numeric(unlist(cpu)) - as.numeric(unlist(gpu)))) / scale
  tolerance = if (grepl("single", used)) 1e-5 else 1e-10
  ok = is.finite(difference) && difference <= tolerance && (!startsWith(used, "CPU") || grepl("double precision, which this needs", used))
  if (!ok) failed <<- failed + 1
  cat(sprintf("%-38s %s  largest difference %.1e  CPU %.2f s, second time on the GPU %.2f s  [%s]\n", name, if (ok) "ok  " else "FAIL", difference, cpu_time, gpu_time, used))
}
compare("means", diff(range(y)), function() predict(regression, X_new))
compare("95% credible intervals", diff(range(y)), function() calc_credible_intervals(regression, X_new))
compare("95% prediction intervals", diff(range(y)), function() calc_prediction_intervals(regression, X_new))
compare("probabilities", 1, function() predict(classification, X_new))
compare("credible intervals of probabilities", 1, function() calc_credible_intervals(classification, X_new))
cat(if (failed == 0) "RESULT ok\n" else paste("RESULT fail:", failed, "comparisons\n"))
quit(status = failed > 0)
