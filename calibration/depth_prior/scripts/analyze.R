#!/usr/bin/env Rscript
# Paired analysis of the depth-prior study. Usage: Rscript analyze.R [raw_dir] > analysis.md
# Only data sets on which all four arms finished are used.
args <- commandArgs(TRUE)
raw <- if (length(args)) args[1] else "/home/kapelner/workspace/bartMachine/.agent_work/depth_prior/results/raw"
files <- list.files(raw, "^task_.*\\.rds$", full.names = TRUE)
d <- do.call(rbind, lapply(files, readRDS))
d$cell <- with(d, ifelse(kind == "sim", paste0(what, " n=", n, ifelse(m == 50, " m=50", "")), what))
arms <- c("exp95_50", "exp95_25", "exp30_30", "cgm30")
w <- reshape(d[, c("cell", "setting", "rep", "metric", "arm", "value")], idvar = c("cell", "setting", "rep", "metric"),
  timevar = "arm", direction = "wide")
names(w) <- sub("^value\\.", "", names(w))
w <- w[complete.cases(w[, c("cgm", arms)]), ]
se <- function(v) sd(v, na.rm = TRUE) / sqrt(sum(!is.na(v)))
hdr <- function(first) cat("| cell | reps | ", first, " | ", paste(arms, collapse = " | "), " |\n|---|---|---|",
  paste(rep("---", length(arms)), collapse = "|"), "|\n", sep = "")

cat("# Depth-decaying tree prior study: paired results\n\n")
cat("Arm result files:", length(files), "; complete paired data sets:", nrow(unique(w[, c("cell", "setting", "rep")])), "\n\n")
cat("Arms: cgm = 0.95 (1 + d)^-2 (default); exp95_50 = 0.95 * 0.5^d; exp95_25 = 0.95 * 0.25^d;",
  "exp30_30 = 0.3^(d + 1) (Jeong & Rockova 2023's simulation setting); cgm30 = 0.3 (1 + d)^-2 (their CGM comparator, same root split probability as exp30_30). 200 trees unless m=50; 250 burn-in, 1000 draws, 1 chain, 1 core.\n\n")
ratio_table <- function(setting_rx, metric, label) {
  x <- w[grepl(setting_rx, w$setting) & w$metric == metric, ]
  if (!nrow(x)) return(invisible())
  cat("## ", label, "\n\nMean of the paired ratio arm / cgm (SE).\n\n", sep = "")
  hdr("cgm mean")
  for (cl in unique(x$cell)) {
    y <- x[x$cell == cl, ]
    cells <- sapply(arms, function(a) { r <- y[[a]] / y$cgm; sprintf("%.3f (%.3f)", mean(r), se(r)) })
    cat("| ", cl, " | ", nrow(y), " | ", sprintf("%.4g", mean(y$cgm)), " | ", paste(cells, collapse = " | "), " |\n", sep = "")
  }
  pooled <- sapply(arms, function(a) sprintf("%.3f", exp(mean(log(tapply(x[[a]] / x$cgm, x$cell, mean))))))
  cat("| geometric mean over cells | | | ", paste(pooled, collapse = " | "), " |\n\n", sep = "")
}
diff_table <- function(setting_rx, metric, label) {
  x <- w[grepl(setting_rx, w$setting) & w$metric == metric, ]
  if (!nrow(x)) return(invisible())
  cat("## ", label, "\n\ncgm mean; paired difference arm - cgm in percentage points (SE).\n\n", sep = "")
  hdr("cgm")
  for (cl in unique(x$cell)) {
    y <- x[x$cell == cl, ]
    cells <- sapply(arms, function(a) { r <- 100 * (y[[a]] - y$cgm); sprintf("%+.1f (%.1f)", mean(r), se(r)) })
    cat("| ", cl, " | ", nrow(y), " | ", sprintf("%.1f%%", 100 * mean(y$cgm)), " | ", paste(cells, collapse = " | "), " |\n", sep = "")
  }
  cat("| mean over cells | | ", sprintf("%.1f%%", 100 * mean(tapply(x$cgm, x$cell, mean))), " | ",
    paste(sapply(arms, function(a) sprintf("%+.1f", 100 * mean(tapply(x[[a]] - x$cgm, x$cell, mean)))), collapse = " | "), " |\n\n", sep = "")
}
mean_table <- function(setting_rx, metric, label) {
  x <- w[grepl(setting_rx, w$setting) & w$metric == metric, ]
  if (!nrow(x)) return(invisible())
  cat("## ", label, "\n\nMean per arm.\n\n", sep = "")
  hdr("cgm")
  for (cl in unique(x$cell)) {
    y <- x[x$cell == cl, ]
    cat("| ", cl, " | ", nrow(y), " | ", paste(sprintf("%.3f", sapply(c("cgm", arms), function(a) mean(y[[a]]))), collapse = " | "), " |\n", sep = "")
  }
  cat("\n")
}
ratio_table("^regression$", "rmse_f", "Simulations: out-of-sample RMSE of f")
diff_table("^regression$", "cov_ci_f", "Simulations: 95% credible-interval coverage of f")
diff_table("^regression$", "cov_pi_y", "Simulations: 95% prediction-interval coverage of y")
ratio_table("^regression$", "width_ci", "Simulations: credible-interval width")
mean_table("^regression$", "sigma_hat", "Simulations: posterior mean of sigma (truth 1, or 0.5 for linear / sparse)")
ratio_table("^classification$", "brier", "Simulated classification: Brier score")
ratio_table("^classification$", "mae_p", "Simulated classification: mean |p_hat - p_true|")
ratio_table("real-regression", "rmse_y", "Real regression data (random 70/30 splits): test RMSE")
diff_table("real-regression", "cov_pi_y", "Real regression data: 95% prediction-interval coverage")
ratio_table("real-classification", "brier", "Real classification data: Brier score")
ratio_table("real-classification", "log_loss", "Real classification data: log loss")
mean_table("regression$", "depth", "Mean tree depth (posterior, all trees)")
mean_table("regression$", "leaves", "Mean leaves per tree")
mean_table("regression$", "stump_frac", "Fraction of stumps")
mean_table("regression$", "mh_accept", "MH acceptance rate after burn-in")
ratio_table(".", "secs", "Fit time (fit + one set of test posterior draws)")
