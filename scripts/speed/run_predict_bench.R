#!/usr/bin/env Rscript
# How long predict() takes for 1 to 1,000,000 rows, and the processor time and memory that it needs, for one installed copy of bartMachine.
# Run by scripts/speed/run_ab.sh, alternately for the base and the head commit, each time in fresh R processes; scripts/speed/compare.R reports the results.
#
# Usage: Rscript scripts/speed/run_predict_bench.R --lib <library holding bartMachine> --label <base|head> --round <r>
#          [--measure time|memory] [--reps 2] [--out speed-timings-predict.csv] [--datasets <dir>] [--quick]
#
# The model: datasets/r_pole.csv (2,000 rows, 26 predictors), 50 trees, 1000 kept iterations, sparse = TRUE, the same in both commits. The new rows are drawn from the rows
# that were held out. Every size is measured with one core and with all cores of the machine.
#   --measure time    seconds and processor seconds (user and system, of all threads) of a block of calls, as one call on few rows is too short for the timer.
#                     No call gets the rows of the one before, whose results the package keeps. Everything else that a session keeps between calls is part of the measurement
#   --measure memory  the most memory that one call needed beyond what the process held before it, new_data included in the latter (Linux only: the resident set of the
#                     process, whose peak is reset before the call). Every size has a process of its own, in which another small model has predicted a few times, so that the package's
#                     code is loaded and compiled: in one process for all, R reuses what earlier calls left behind, and the later ones seem to need nothing
# Rows appended to --out: label, round, rep, measure, rows, cores, calls, seconds, cpu_seconds, peak_mb (seconds of the whole block)

args <- commandArgs(trailingOnly = TRUE)
opts <- list(reps = "2", out = "speed-timings-predict.csv", measure = "time", quick = FALSE)
i <- 1
while (i <= length(args)) {
	key <- sub("^--", "", args[i])
	if (key == "quick") { opts$quick <- TRUE; i <- i + 1 } else { opts[[key]] <- args[i + 1]; i <- i + 2 }
}
for (required in c("lib", "label", "round")) if (is.null(opts[[required]])) stop("--", required, " is required")
stopifnot(opts$measure %in% c("time", "memory"))
memory <- opts$measure == "memory"
if (memory && !file.exists("/proc/self/clear_refs")) {
	message("the memory of predict() is measured on Linux only")
	quit(status = 0)
}
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])))
datasets_dir <- if (is.null(opts$datasets)) file.path(here, "..", "..", "datasets") else opts$datasets

# kB of a line of /proc/self/status: VmRSS (now) or VmHWM (the most since the last reset)
resident <- function(name) as.numeric(gsub("[^0-9]", "", grep(paste0("^", name, ":"), readLines("/proc/self/status"), value = TRUE)))

.libPaths(c(normalizePath(opts$lib), .libPaths()))
suppressPackageStartupMessages(library(bartMachine, lib.loc = normalizePath(opts$lib)))
options(bartMachine.verbose = FALSE)

if (!is.null(opts$one_call)) { # the process of one size: a folder with the models and the new rows, which the call below makes
	models <- readRDS(file.path(opts$one_call, "models.rds"))
	new_data <- readRDS(file.path(opts$one_call, "new_data.rds"))
	set_bart_machine_num_cores(as.integer(opts$cores), verbose = FALSE)
	for (i in seq_len(nrow(models$rows))) invisible(predict(models$small, models$rows[i, ])) # R compiles a function when it is called again, which needs memory too
	for (i in 1:3) invisible(gc(verbose = FALSE))
	cat("5", file = "/proc/self/clear_refs")
	before <- resident("VmRSS")
	result <- predict(models$model, new_data)
	peak <- resident("VmHWM") - before
	stopifnot(length(result) == nrow(new_data))
	cat("peak_mb", max(0, peak) / 1024, "\n")
	quit(status = 0)
}
all_cores <- max(1L, parallel::detectCores())
known <- names(formals(bartMachine))
if (!all(c("sparse", "seed") %in% known)) {
	message("this version of bartMachine has no sparse prior or no seed: its predictions are not timed")
	quit(status = 0)
}

source(file.path(here, "..", "..", "datasets", "download_data.R"))
ensure_datasets("r_pole", datasets_dir)
d <- read.csv(file.path(datasets_dir, "r_pole.csv"))[seq_len(2500), ]
X <- d[, setdiff(names(d), "Output")]
set.seed(1)
test <- sample(nrow(d), 500)
held_out <- unique(X[test, ])
set_bart_machine_num_cores(1, verbose = FALSE)
num_draws <- if (opts$quick) 100 else 1000
arguments <- list(X = X[-test, ], y = d$Output[-test], num_burn_in = if (opts$quick) 50 else 250, sparse = TRUE, seed = 1L, serialize = FALSE, verbose = FALSE)
arguments[[if ("num_samples" %in% known) "num_samples" else "num_iterations_after_burn_in"]] <- num_draws
model <- do.call(bartMachine, arguments)

sizes <- data.frame(rows = c(1, 10, 100, 1000, 1e4, 1e5, 1e6), calls = c(200, 100, 40, 10, 2, 1, 1))
if (opts$quick) sizes <- sizes[sizes$rows <= 1e4, ]
if (memory) sizes$calls <- 1
new_rows <- function(n, calls) {
	if (n == 1) return(lapply(sample(nrow(held_out), calls, replace = calls > nrow(held_out)), function(i) held_out[i, ]))
	lapply(seq_len(calls), function(i) { rows <- held_out[sample(nrow(held_out), n, replace = TRUE), ]; row.names(rows) <- NULL; rows })
}
if (memory) {
	folder <- tempfile("predict_memory")
	dir.create(folder)
	arguments[c("num_trees", "num_burn_in")] <- list(5, 10)
	arguments[[if ("num_samples" %in% known) "num_samples" else "num_iterations_after_burn_in"]] <- 10
	saveRDS(list(model = model, small = do.call(bartMachine, arguments), rows = held_out[1:5, ]), file.path(folder, "models.rds"))
}
for (warm_up in new_rows(100, 3)) invisible(predict(model, warm_up))
out <- list()
for (cores in unique(c(1L, all_cores))) {
	set_bart_machine_num_cores(cores, verbose = FALSE)
	for (s in seq_len(nrow(sizes))) for (rep in seq_len(if (memory || sizes$rows[s] >= 1e6) 1 else as.integer(opts$reps))) {
		set.seed(1000 * rep + s)
		data <- new_rows(sizes$rows[s], sizes$calls[s])
		invisible(gc(verbose = FALSE))
		seconds <- cpu <- peak <- NA
		if (memory) {
			saveRDS(data[[1]], file.path(folder, "new_data.rds"), compress = FALSE)
			said <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(here, "run_predict_bench.R")), "--lib", shQuote(opts$lib), "--label", opts$label, "--round", opts$round,
				"--one_call", shQuote(folder), "--cores", cores), stdout = TRUE)
			peak <- as.numeric(sub("^peak_mb ", "", grep("^peak_mb ", said, value = TRUE)))
			if (length(peak) != 1) stop("no memory was measured for ", sizes$rows[s], " rows")
			result <- data[[1]][[1]]
		} else {
			start <- proc.time()
			for (rows in data) result <- predict(model, rows)
			used <- proc.time() - start
			seconds <- used[["elapsed"]]; cpu <- used[["user.self"]] + used[["sys.self"]]
		}
		stopifnot(length(result) == sizes$rows[s])
		out[[length(out) + 1]] <- data.frame(label = opts$label, round = as.integer(opts$round), rep, measure = opts$measure, rows = sizes$rows[s], cores, calls = sizes$calls[s],
			seconds, cpu_seconds = cpu, peak_mb = peak)
		rm(data, result)
	}
}
out <- do.call(rbind, out)
if (memory) unlink(folder, recursive = TRUE)
print(out[, -(1:2)], row.names = FALSE)
write.table(out, opts$out, sep = ",", row.names = FALSE, col.names = !file.exists(opts$out), append = file.exists(opts$out))
