#!/usr/bin/env Rscript
# bartMachine speed benchmark: one timing pass of one installed copy of the package.
# Run by .github/workflows/speed-benchmark.yaml through scripts/speed/run_ab.sh, which calls this script alternately for the
# base and the head commit (each in a fresh R process, so a fresh JVM) and then scripts/speed/compare.R on the results.
#
# Usage: Rscript scripts/speed/run_bench.R --lib <library holding bartMachine> --label <base|head> --round <r>
#          [--reps 2] [--out timings.csv] [--datasets <dir>] [--quick]
#
# Only R-level API calls are timed (bartMachine(), predict(), calc_credible_intervals()), never Java directly, so the
# script works unchanged on any version of the package, including the planned C++/Rcpp port. Arguments added after
# a version is released (e.g. seed) are passed only when the installed bartMachine() accepts them.
#
# Workloads (n is the training size; 20% of the rows are held out, and predict() and calc_credible_intervals() see
# 500 rows resampled from them):
#   reg-small    datasets/r_boston.csv            regression,     n 405,  p 17
#   reg-large    datasets/r_pole.csv (2500 rows)  regression,     n 2000, p 26
#   reg-highp    datasets/r_treemodel_high_p.csv  regression,     n 400,  p 1000 (500 rows used)
#   class        datasets/c_breastcancer.csv      classification, n 546,  p 9
# Every fit uses bartMachine's defaults (50 trees, 250 burn-in, 1000 kept iterations) with num_cores = 1, a fixed
# seed and serialize = FALSE. --quick shrinks the data and the chains for a smoke test of the script itself.
#
# Before timing, every workload runs once with shorter chains (100 burn-in, 300 kept) and 100 prediction rows so the
# JVM has loaded and JIT-compiled the code paths.
# Each operation is then timed --reps times (elapsed seconds, after gc()). Rows appended to --out:
#   label, round, rep, workload, op, seconds, n_train, p

parse_args <- function(args) {
	opts <- list(reps = "2", out = "speed-timings.csv", quick = FALSE)
	i <- 1
	while (i <= length(args)) {
		key <- sub("^--", "", args[i])
		if (key == "quick") {
			opts$quick <- TRUE
			i <- i + 1
		} else {
			opts[[key]] <- args[i + 1]
			i <- i + 2
		}
	}
	opts
}

script_dir <- function() {
	file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
	if (length(file_arg) == 0) getwd() else dirname(normalizePath(sub("^--file=", "", file_arg[1])))
}

opts <- parse_args(commandArgs(trailingOnly = TRUE))
for (required in c("lib", "label", "round")) {
	if (is.null(opts[[required]])) stop("--", required, " is required")
}
reps <- as.integer(opts$reps)
datasets_dir <- if (is.null(opts$datasets)) file.path(script_dir(), "..", "..", "datasets") else opts$datasets

# For versions before 2.0.0, whose engine is in Java (later ones ignore it). It must be set before bartMachine is loaded.
options(java.parameters = c(paste0("-Xmx", Sys.getenv("BART_SPEED_JAVA_XMX", "2g")), "--add-modules=jdk.incubator.vector"))
.libPaths(c(normalizePath(opts$lib), .libPaths()))
suppressPackageStartupMessages(library(bartMachine, lib.loc = normalizePath(opts$lib)))
set_bart_machine_num_cores(1, verbose = FALSE)
message("bartMachine ", packageVersion("bartMachine"), " from ", find.package("bartMachine"), " (", opts$label, ", round ", opts$round, ")")

source(file.path(script_dir(), "..", "..", "datasets", "download_data.R"))
read_xy <- function(file, header, y_col, max_rows, classification = FALSE) {
	ensure_datasets(sub("[.]csv$", "", file), datasets_dir)
	d <- read.csv(file.path(datasets_dir, file), header = header)
	if (nrow(d) > max_rows) d <- d[seq_len(max_rows), , drop = FALSE]
	y <- d[[y_col]]
	X <- d[, setdiff(names(d), y_col), drop = FALSE]
	if (classification) y <- factor(y)
	set.seed(1)
	test <- sample(nrow(d), round(0.2 * nrow(d)))
	# predict() and calc_credible_intervals() each get N_TEST rows drawn from the held-out ones, so their times are
	# well above the timer's resolution on every workload. They get different draws: the package caches the prepared
	# data and the posterior of the last new_data, and the second call on the same rows would only time the cache.
	list(X = X[-test, , drop = FALSE], y = y[-test],
		X_test = X[sample(test, N_TEST, replace = TRUE), , drop = FALSE],
		X_ci = X[sample(test, N_TEST, replace = TRUE), , drop = FALSE])
}

quick <- isTRUE(opts$quick)
N_TEST <- if (quick) 50 else 500
shrink <- function(n) if (quick) min(n, 200) else n
workloads <- list(
	"reg-small" = read_xy("r_boston.csv", TRUE, "y", shrink(Inf)),
	"reg-large" = read_xy("r_pole.csv", TRUE, "Output", shrink(2500)),
	"reg-highp" = read_xy("r_treemodel_high_p.csv", TRUE, "y", shrink(500)),
	"class"     = read_xy("c_breastcancer.csv", FALSE, "V10", shrink(Inf), classification = TRUE)
)
if (quick) {
	for (w in names(workloads)) workloads[[w]]$X <- workloads[[w]]$X[, seq_len(min(50, ncol(workloads[[w]]$X))), drop = FALSE]
	for (w in names(workloads)) for (s in c("X_test", "X_ci")) workloads[[w]][[s]] <- workloads[[w]][[s]][, names(workloads[[w]]$X), drop = FALSE]
}

has_seed <- "seed" %in% names(formals(bartMachine))
fit <- function(w, num_burn_in, num_iterations_after_burn_in) {
	args <- list(X = w$X, y = w$y, num_burn_in = num_burn_in, num_iterations_after_burn_in = num_iterations_after_burn_in,
		serialize = FALSE, verbose = FALSE)
	if (has_seed) args$seed <- 1L
	do.call(bartMachine, args)
}
chain <- if (quick) c(burn = 50L, iter = 100L) else c(burn = 250L, iter = 1000L)

ops <- list(
	fit = function(w, bm) fit(w, chain[["burn"]], chain[["iter"]]),
	predict = function(w, bm) predict(bm, w$X_test, verbose = FALSE),
	credible_intervals = function(w, bm) calc_credible_intervals(bm, w$X_ci)
)

# Warm-up: every code path once, shorter chains, untimed.
for (w in workloads) {
	bm <- if (quick) fit(w, 20L, 50L) else fit(w, 100L, 300L)
	invisible(predict(bm, head(w$X_test, 100), verbose = FALSE))
	invisible(calc_credible_intervals(bm, head(w$X_ci, 100)))
}
rm(bm)

rows <- list()
for (name in names(workloads)) {
	w <- workloads[[name]]
	bm <- NULL
	for (rep in seq_len(reps)) {
		for (op in names(ops)) {
			invisible(gc(verbose = FALSE))
			t0 <- proc.time()[["elapsed"]]
			result <- ops[[op]](w, bm)
			secs <- proc.time()[["elapsed"]] - t0
			if (op == "fit") bm <- result
			rows[[length(rows) + 1]] <- data.frame(label = opts$label, round = as.integer(opts$round), rep = rep,
				workload = name, op = op, seconds = secs, n_train = nrow(w$X), p = ncol(w$X))
		}
	}
}
rows <- do.call(rbind, rows)
print(rows[, c("workload", "op", "rep", "seconds")], row.names = FALSE)
write.table(rows, opts$out, sep = ",", row.names = FALSE, col.names = !file.exists(opts$out), append = file.exists(opts$out))
