# Times fits and predictions with the bartMachine of several libraries, given as name=library; called by
# benchmark_build_modes.sh. name=library#scalar (or #vector, #avx2) uses that version of the kernels instead of the best (#avx2 does not exist in
# builds by GCC on 64-bit Windows, which leave it out because of GCC bug 54412: see bartMachine/src/bart_kernels.cpp). The libraries take turns (A B C C B A ...), so that a drift of the machine's speed hits all alike,
# and the ratios to the first one come with a 95% interval over the rounds. Keep a change only if the upper end is at
# most 0.98 and the results are identical. ROUNDS, CASES (regular expression), CORES: environment.
args <- commandArgs(trailingOnly = TRUE)
libs <- setNames(sub("^[^=]*=", "", args), sub("=.*", "", args))
rounds <- as.integer(Sys.getenv("ROUNDS", "8"))
only <- Sys.getenv("CASES", "")
cores <- as.integer(Sys.getenv("CORES", "1"))
worker <- '
a <- commandArgs(TRUE)
lib <- strsplit(a[1], "#", fixed = TRUE)[[1]]
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(lib[1], .libPaths())))
if (length(lib) > 1) invisible(bartMachine:::bart_kernels_cpp(lib[2]))
set_bart_machine_num_cores(as.integer(a[4]), verbose = FALSE)
data <- function(n, p, ties = FALSE) {
  set.seed(1); X <- matrix(runif(n * p), n); if (ties) X <- round(X * 10)
  list(X = as.data.frame(X), y = 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(n))
}
fit <- function(d, y = d$y, ...) bartMachine(d$X, y, seed = 1, verbose = FALSE, run_in_sample = FALSE, num_chains = 1, ...)
small <- data(200, 10); mid <- data(1000, 10); large <- data(10000, 20); wide <- data(300, 500); ties <- data(1000, 10, TRUE)
predictor <- fit(mid, num_trees = 200)
cases <- list(
  fit_n200 = function() fit(small), fit_n1000 = function() fit(mid), fit_n1000_m200 = function() fit(mid, num_trees = 200),
  fit_n10000 = function() fit(large, num_burn_in = 100, num_samples = 100),
  fit_p500 = function() fit(wide), fit_ties = function() fit(ties), fit_class = function() fit(mid, factor(mid$y > 14)),
  predict_n10000 = function() { bartMachine:::clear_prediction_cache(); list(fit = list(forest = predict(predictor, large$X[1:10]))) })
cases <- cases[grepl(a[2], names(cases))]
out <- lapply(cases, function(f) { gc(FALSE); s <- system.time(r <- f())[["elapsed"]]; t <- tempfile(); saveRDS(r$fit$forest, t, compress = FALSE); list(secs = s, hash = unname(tools::md5sum(t))) })
saveRDS(out, a[3])'
file <- tempfile(fileext = ".R"); writeLines(worker, file)
run <- function(lib) { out <- tempfile(); stopifnot(system2("Rscript", c(file, shQuote(lib), shQuote(only), out, cores)) == 0); readRDS(out) }
# in a build with -march=native or similar, the versions of the kernels are all compiled for the same instructions
if (any(grepl("#", libs))) for (lib in unique(sub("#.*", "", libs))) {
  flags <- system2("Rscript", c("-e", shQuote(sprintf("cat(unlist(loadNamespace('bartMachine', lib.loc = c('%s', .libPaths()))$bart_machine_build_info()))", lib))), stdout = TRUE, stderr = FALSE)
  if (any(grepl("-march|-mavx", flags))) stop(lib, " was built with -march: its versions of the kernels cannot be compared. Use a portable build.")
}
secs <- NULL; hashes <- list()
for (round in seq_len(rounds)) for (name in if (round %% 2) names(libs) else rev(names(libs))) {
  r <- run(libs[[name]])
  secs <- rbind(secs, data.frame(round = round, build = name, case = names(r), secs = vapply(r, `[[`, 0, "secs")))
  hashes[[name]] <- vapply(r, `[[`, "", "hash")
}
for (case in unique(secs$case)) {
  s <- secs[secs$case == case, ]
  base <- s$secs[s$build == names(libs)[1]]
  cat(sprintf("%-16s %s %.3f s", case, names(libs)[1], median(base)))
  for (name in names(libs)[-1]) {
    ratio <- log(s$secs[s$build == name] / base)
    half <- if (rounds > 1) qt(0.975, rounds - 1) * sd(ratio) / sqrt(rounds) else NA
    cat(sprintf("   %s %.2fx [%.2f, %.2f]%s", name, exp(mean(ratio)), exp(mean(ratio) - half), exp(mean(ratio) + half),
      if (identical(hashes[[name]][[case]], hashes[[1]][[case]])) "" else " RESULTS DIFFER"))
  }
  cat("\n")
}
