#!/usr/bin/env Rscript
# Report of the alpha_cvs study workflow (.github/workflows/cv-alpha-study.yml): pairs the "default" and "variant"
# arms (the config column) of run_study.R's bartMachineCV shards by component, setting, n and replicate / fold.
# Usage: Rscript analyze_ci.R --in <dir with the CSVs, searched recursively> [--report cv-alpha-report.md]
args <- commandArgs(trailingOnly = TRUE)
arg <- function(name, default) { i <- match(paste0("--", name), args); if (is.na(i)) default else args[i + 1] }
files <- list.files(arg("in", "results"), pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
if (!length(files)) stop("no CSVs found")
d <- do.call(rbind, lapply(files, function(f) {
  x <- read.csv(f, stringsAsFactors = FALSE)
  if (!nrow(x) || !"config" %in% names(x)) return(NULL)
  x[, c("component", "setting", "n", "rep", "metric", "value", "config")]
}))
d$metric <- sub("_bartmachinecv$", "", d$metric)
w <- reshape(d, idvar = c("component", "setting", "n", "rep", "metric"), timevar = "config", direction = "wide")
names(w) <- sub("^value\\.", "", names(w))
get <- function(m) w[w$metric == m & !is.na(w$default) & !is.na(w$variant), ]
key <- c("component", "setting", "n")
cell <- function(m, f) {
  x <- get(m)
  if (!nrow(x)) return(NULL)
  do.call(rbind, lapply(split(x, x[, key], drop = TRUE), function(g) cbind(g[1, key], f(g))))
}
ratio <- function(g) { r <- g$variant / g$default
  data.frame(reps = nrow(g), ratio = mean(r), se = sd(r) / sqrt(nrow(g))) }
diffs <- function(g) data.frame(default = mean(g$default), variant = mean(g$variant))
alpha <- w[w$metric == "alpha" & !is.na(w$variant), ]
picks <- if (nrow(alpha)) aggregate(cbind(share_not_0.95 = variant != 0.95) ~ component + setting + n, alpha, mean)
out <- c("# alpha_cvs study: bartMachineCV with alpha_cvs vs the default grid", "",
  "Paired by replicate / fold (same data, folds and seeds). Ratios are variant / default (below 1: the variant is better).", "")
tab <- function(title, x) {
  if (is.null(x) || !nrow(x)) return(character())
  num <- vapply(x, is.numeric, logical(1)); x[num] <- lapply(x[num], function(v) signif(v, 3))
  c(paste0("## ", title), "", paste(names(x), collapse = " | "), paste(rep("---", ncol(x)), collapse = " | "),
    apply(x, 1, paste, collapse = " | "), "")
}
out <- c(out,
  tab("Share of fits where CV chose an alpha other than 0.95", picks),
  tab("RMSE against f (simulations)", cell("rmse_f", ratio)),
  tab("RMSE against y (real data)", cell("rmse", ratio)),
  tab("Credible-interval coverage of f (simulations)", cell("cov_ci_f", diffs)),
  tab("Prediction-interval coverage of y", cell("cov_pi_y", diffs)),
  tab("Brier score (classification)", cell("brier", ratio)),
  tab("Fit time (seconds, ratio)", cell("secs", ratio)))
# pooled summaries
pool <- function(m) { x <- get(m); if (nrow(x)) sprintf("%s: mean ratio %.3f over %d fits (geometric %.3f)", m,
  mean(x$variant / x$default), nrow(x), exp(mean(log(x$variant / x$default)))) }
out <- c(out, "## Pooled", "", unlist(lapply(c("rmse_f", "rmse", "brier", "secs"), pool)), "")
report <- arg("report", "cv-alpha-report.md")
writeLines(out, report)
cat(out, sep = "\n")
