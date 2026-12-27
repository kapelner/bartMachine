#!/usr/bin/env Rscript
# Summary tables of the sigma^2 drift study from the outputs of run_all.sh: Rscript summarize.R <out dir> [results dir]
args <- commandArgs(trailingOnly = TRUE); d <- args[1]; res <- if (length(args) > 1) args[2] else d
fs <- sub("\\.rds$", "", list.files(d, "\\.rds$"))
out <- do.call(rbind, lapply(fs, function(f) { r <- readRDS(file.path(d, paste0(f, ".rds"))); w <- r$windows
  lv <- if (is.null(r$leaves)) NA else sapply(w$sweeps_to, function(t) mean(r$leaves[(t - 2499):t + 1, ]))
  data.frame(run = f, engine = r$engine, n = r$n, num_trees = r$num_trees,
    options = if (length(r$extra)) paste(names(r$extra), unlist(r$extra), sep = "=", collapse = ";") else "", chains = r$chains, w,
    sigsq_mean = rowMeans(r$sig_win), sigsq_chain_min = apply(r$sig_win, 1, min), sigsq_chain_max = apply(r$sig_win, 1, max), leaves = lv) }))
write.csv(out, file.path(res, "long_chains.csv"), row.names = FALSE)
# per run: the first window against the second half of the chains
for (f in unique(out$run)) { x <- out[out$run == f, ]; h <- x$window > max(x$window) / 2
  cat(sprintf("%-20s first 2500 sweeps: sigma^2 %.2f RMSE %.3f coverage %.3f | second half: sigma^2 %.2f (chains %.2f-%.2f) RMSE %.3f coverage %.3f\n", f,
    x$sigsq_mean[1], x$rmse_f[1], x$cov_pi[1], mean(x$sigsq_mean[h]), min(x$sigsq_chain_min[h]), max(x$sigsq_chain_max[h]), mean(x$rmse_f[h]), mean(x$cov_pi[h]))) }
for (r in list.files(d, "^reps_n[0-9]+\\.csv$", full.names = TRUE)) {
  x <- read.csv(r); cat("\n", basename(r), ":", max(x$rep), "data sets\n")
  w <- reshape(x[, c("rep", "setting", "burn_in", "sigsq", "rmse_f", "cov_pi")], idvar = c("rep", "setting"), timevar = "burn_in", direction = "wide")
  for (s in unique(w$setting)) { y <- w[w$setting == s, ]; lr <- log(y$rmse_f.20000 / y$rmse_f.250); dc <- y$cov_pi.20000 - y$cov_pi.250
    cat(sprintf("  %-9s sigma^2 %.3f -> %.3f; coverage %.3f -> %.3f (difference %+.4f, SE %.4f); RMSE ratio %.3f (SE of log %.3f)\n", s,
      mean(y$sigsq.250), mean(y$sigsq.20000), mean(y$cov_pi.250), mean(y$cov_pi.20000), mean(dc), sd(dc) / sqrt(nrow(y)), exp(mean(lr)), sd(lr) / sqrt(nrow(y)))) }
}
