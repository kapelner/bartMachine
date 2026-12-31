#!/usr/bin/env Rscript
# Compares the base and head timings written by scripts/speed/run_ab.sh and flags slowdowns. Base R only.
# Run by .github/workflows/speed-benchmark.yaml; also works locally.
#
# Usage: Rscript scripts/speed/compare.R --in timings.csv [--report speed-report.md] [--base-desc TEXT] [--head-desc TEXT]
#
# For every workload x operation, and for the total of all of them, the change is median(head) / median(base) - 1 over
# all timings of each commit (rounds x reps). A slowdown counts only when it is also significant: a one-sided Wilcoxon
# rank-sum test of head > base at level BART_SPEED_ALPHA (default 0.05), so one noisy timing cannot trigger it.
#   warning  slowdown above BART_SPEED_WARN_PCT percent (default 15): ::warning:: annotation, the run stays green
#   failure  slowdown above BART_SPEED_FAIL_PCT percent (default 30): ::error:: annotation and exit status 1
# The settings "as shipped" (see run_bench.R) are the defaults of each version, so they may be different models: their changes are shown and never flagged.
# Operations whose base median is under BART_SPEED_MIN_SECONDS (default 0.05) are shown but never flagged: at that
# scale the timer and the runner's noise dominate. The report is Markdown, for $GITHUB_STEP_SUMMARY.
# The same table is written as CSV next to it (<report>-table.csv).
#
# If there is a file <timings>-predict.csv (run_predict_bench.R), a second table compares predict() for 1 to 1,000,000 rows (<report>-predict-table.csv): seconds, processor
# seconds and peak memory of one call. Its times are judged by the same rules, on the time of the whole block of calls; memory too, but only if it is at least
# BART_SPEED_MIN_MB (default 16) more. The processor time is shown and not judged.

parse_args <- function(args) {
	opts <- list(report = "speed-report.md", base_desc = "base", head_desc = "head")
	for (i in seq(1, length(args), by = 2)) opts[[gsub("-", "_", sub("^--", "", args[i]))]] <- args[i + 1]
	opts
}
opts <- parse_args(commandArgs(trailingOnly = TRUE))
env_num <- function(name, default) {
	v <- Sys.getenv(name, "")
	if (nzchar(v)) as.numeric(v) else default
}
warn_pct <- env_num("BART_SPEED_WARN_PCT", 15)
fail_pct <- env_num("BART_SPEED_FAIL_PCT", 30)
alpha <- env_num("BART_SPEED_ALPHA", 0.05)
min_seconds <- env_num("BART_SPEED_MIN_SECONDS", 0.05)

timings <- read.csv(opts$`in`, stringsAsFactors = FALSE)
for (label in c("base", "head")) {
	if (!any(timings$label == label)) stop("no ", label, " timings in ", opts$`in`)
}

if (is.null(timings$settings)) timings$settings <- "old defaults" # files written before the settings were a column
SHIPPED <- "as shipped"
in_both <- intersect(timings$settings[timings$label == "base"], timings$settings[timings$label == "head"])
timings <- timings[timings$settings %in% in_both, ]

# Total of every operation in one (process, rep): one number per pass through the whole benchmark.
totals <- aggregate(seconds ~ label + round + rep + settings, data = timings, FUN = sum)
totals$workload <- "all"
totals$op <- "total"
keys <- do.call(rbind, lapply(in_both, function(s) {
	rbind(unique(timings[timings$settings == s, c("settings", "workload", "op")]), data.frame(settings = s, workload = "all", op = "total"))
}))

compare_one <- function(d, judged) {
	b <- d$seconds[d$label == "base"]
	h <- d$seconds[d$label == "head"]
	change <- median(h) / median(b) - 1
	p <- suppressWarnings(wilcox.test(h, b, alternative = "greater")$p.value)
	gated <- median(b) >= min_seconds
	verdict <- if (!judged) {
		"not judged"
	} else if (!gated) {
		"too short to judge"
	} else if (p < alpha && change * 100 > fail_pct) {
		"FAIL: slower"
	} else if (p < alpha && change * 100 > warn_pct) {
		"WARN: slower"
	} else if (suppressWarnings(wilcox.test(h, b, alternative = "less")$p.value) < alpha && change * 100 < -warn_pct) {
		"faster"
	} else {
		"no significant change"
	}
	data.frame(base_median = median(b), head_median = median(h), n_base = length(b), n_head = length(h),
		change_pct = 100 * change, p_slower = p, verdict = verdict)
}

results <- do.call(rbind, lapply(seq_len(nrow(keys)), function(i) {
	k <- keys[i, ]
	d <- if (k$op == "total") totals[totals$settings == k$settings, ] else
		timings[timings$settings == k$settings & timings$workload == k$workload & timings$op == k$op, ]
	cbind(k, compare_one(d, k$settings != SHIPPED))
}))

lines <- c(
	"## Speed benchmark",
	"",
	sprintf("Base: %s  ", opts$base_desc),
	sprintf("Head: %s", opts$head_desc),
	"",
	sprintf(paste0("Median elapsed seconds over %d timings per commit, taken alternately on this runner. ",
		"Flagged only when the slowdown is significant (one-sided Wilcoxon rank-sum, p < %s): ",
		"warning above %s%%, failure above %s%%."), max(results$n_base), format(alpha), format(warn_pct), format(fail_pct)),
	"",
	paste0("\"Old defaults\" and \"new defaults\" are the same settings in both commits. \"As shipped\" are the defaults of each: ",
		"if these differ, so do the models, and the change is not judged."),
	"",
	"| settings | workload | operation | base (s) | head (s) | change | p (slower) | verdict |",
	"|---|---|---|---:|---:|---:|---:|---|"
)
for (i in seq_len(nrow(results))) {
	r <- results[i, ]
	verdict <- if (startsWith(r$verdict, "FAIL") || startsWith(r$verdict, "WARN")) paste0("**", r$verdict, "**") else r$verdict
	lines <- c(lines, sprintf("| %s | %s | %s | %.3f | %.3f | %+.1f%% | %.3f | %s |",
		r$settings, r$workload, r$op, r$base_median, r$head_median, r$change_pct, r$p_slower, verdict))
}

# predict() by the number of rows
predict_file <- sub("\\.csv$", "-predict.csv", opts$`in`)
predicted <- NULL
if (predict_file != opts$`in` && file.exists(predict_file)) {
	min_mb <- env_num("BART_SPEED_MIN_MB", 16)
	m <- read.csv(predict_file, stringsAsFactors = FALSE)
	if (all(c("base", "head") %in% m$label)) {
		cases <- unique(m[, c("rows", "cores")])
		cases <- cases[order(cases$cores, cases$rows), ]
		predicted <- do.call(rbind, lapply(seq_len(nrow(cases)), function(i) {
			d <- m[m$rows == cases$rows[i] & m$cores == cases$cores[i], ]
			t <- d[d$measure == "time", ]
			time <- compare_one(t, TRUE)
			per_call <- function(what, label) median(t[[what]][t$label == label] / t$calls[t$label == label])
			b <- d$peak_mb[d$measure == "memory" & d$label == "base"]
			h <- d$peak_mb[d$measure == "memory" & d$label == "head"]
			memory <- "not measured"
			if (length(b) > 0 && length(h) > 0) {
				more <- median(h) - median(b)
				change <- 100 * more / median(b)
				significant <- suppressWarnings(wilcox.test(h, b, alternative = "greater", exact = FALSE)$p.value) < alpha
				memory <- if (more < min_mb || !significant || change <= warn_pct) {
					if (-more >= min_mb && change < -warn_pct) "less memory" else "no significant change"
				} else if (change > fail_pct) "FAIL: more memory" else "WARN: more memory"
			}
			data.frame(cases[i, ], base_ms = 1000 * per_call("seconds", "base"), head_ms = 1000 * per_call("seconds", "head"), change_pct = time$change_pct, p_slower = time$p_slower,
				base_cpu_ms = 1000 * per_call("cpu_seconds", "base"), head_cpu_ms = 1000 * per_call("cpu_seconds", "head"),
				base_mb = if (length(b)) median(b) else NA, head_mb = if (length(h)) median(h) else NA, verdict = time$verdict, memory_verdict = memory)
		}))
		bold <- function(v) if (grepl("^(FAIL|WARN)", v)) paste0("**", v, "**") else v
		number <- function(x) if (is.na(x)) "" else if (x < 10) sprintf("%.2f", x) else if (x < 100) sprintf("%.1f", x) else format(round(x), big.mark = ",")
		lines <- c(lines, "", "### predict() by the number of rows", "",
			paste0("One call on a model of 2,000 rows, 26 predictors, 50 trees and 1,000 draws, called again and again with other rows. CPU: processor time of all threads. ",
				"RAM: the most that one call needed beyond what the R process held before it, the new data included."), "",
			"| rows | cores | base (ms) | head (ms) | change | CPU base (ms) | CPU head (ms) | RAM base (MB) | RAM head (MB) | time | memory |",
			"|---:|---:|---:|---:|---:|---:|---:|---:|---:|---|---|")
		for (i in seq_len(nrow(predicted))) {
			r <- predicted[i, ]
			lines <- c(lines, sprintf("| %s | %d | %s | %s | %+.1f%% | %s | %s | %s | %s | %s | %s |", format(r$rows, big.mark = ",", scientific = FALSE), r$cores, number(r$base_ms),
				number(r$head_ms), r$change_pct, number(r$base_cpu_ms), number(r$head_cpu_ms), number(r$base_mb), number(r$head_mb), bold(r$verdict), bold(r$memory_verdict)))
		}
	}
}
verdicts <- c(results$verdict, predicted$verdict, predicted$memory_verdict)
n_fail <- sum(startsWith(verdicts, "FAIL"))
n_warn <- sum(startsWith(verdicts, "WARN"))
lines <- c(lines, "", if (n_fail > 0) {
	sprintf("**%d operation(s) above the %s%% failure threshold.**", n_fail, format(fail_pct))
} else if (n_warn > 0) {
	sprintf("**%d operation(s) above the %s%% warning threshold** (below the failure threshold, so the run passes).", n_warn, format(warn_pct))
} else {
	"No significant slowdown."
})
writeLines(lines, opts$report)
writeLines(lines)

for (i in which(startsWith(results$verdict, "FAIL") | startsWith(results$verdict, "WARN"))) {
	r <- results[i, ]
	cat(sprintf("::%s title=Speed regression::%s %s (%s) is %.1f%% slower (%.3f s -> %.3f s, p = %.3f)\n",
		if (startsWith(r$verdict, "FAIL")) "error" else "warning",
		r$workload, r$op, r$settings, r$change_pct, r$base_median, r$head_median, r$p_slower))
}
for (i in seq_len(NROW(predicted))) for (what in c("verdict", "memory_verdict")) {
	r <- predicted[i, ]
	if (grepl("^(FAIL|WARN)", r[[what]])) cat(sprintf("::%s title=Speed regression::predict() of %s rows, %d core(s): %s\n", if (startsWith(r[[what]], "FAIL")) "error" else "warning",
		format(r$rows, scientific = FALSE), r$cores, if (what == "verdict") sprintf("%.1f%% slower (%.2f ms -> %.2f ms)", r$change_pct, r$base_ms, r$head_ms) else
			sprintf("%.0f MB -> %.0f MB", r$base_mb, r$head_mb)))
}
write.csv(results, paste0(sub("\\.md$", "", opts$report), "-table.csv"), row.names = FALSE)
if (!is.null(predicted)) write.csv(predicted, paste0(sub("\\.md$", "", opts$report), "-predict-table.csv"), row.names = FALSE)
quit(status = if (n_fail > 0) 1 else 0)
