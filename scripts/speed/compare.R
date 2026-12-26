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
n_fail <- sum(startsWith(results$verdict, "FAIL"))
n_warn <- sum(startsWith(results$verdict, "WARN"))
lines <- c(lines, "", if (n_fail > 0) {
	sprintf("**%d operation(s) slower than the %s%% failure threshold.**", n_fail, format(fail_pct))
} else if (n_warn > 0) {
	sprintf("**%d operation(s) slower than the %s%% warning threshold** (below the failure threshold, so the run passes).", n_warn, format(warn_pct))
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
write.csv(results, paste0(sub("\\.md$", "", opts$report), "-table.csv"), row.names = FALSE)
quit(status = if (n_fail > 0) 1 else 0)
