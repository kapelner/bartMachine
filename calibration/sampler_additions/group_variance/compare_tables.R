#!/usr/bin/env Rscript
# The tables of part 2 of README.md from the raw output of compare.R and real_data.R, and the rule written there. Usage: Rscript compare_tables.R RAW_DIR OUT_DIR
args <- commandArgs(trailingOnly = TRUE); raw <- args[1]; out <- args[2]; options(width = 250)
se <- function(x) sd(x) / sqrt(length(x)); PRIORS <- c("package", "small", "half-cauchy")
save <- function(d, name) { num <- vapply(d, is.numeric, NA); d[num] <- lapply(d[num], signif, 4); print(d, row.names = FALSE); cat("\n"); write.csv(d, file.path(out, name), row.names = FALSE) }
tables <- NULL
for (f in list.files(raw, "^(regression|binary|ordinal)-.*csv$", full.names = TRUE)) {
  long <- grepl("_long", f); s <- strsplit(sub("(_long)?\\.csv$", "", basename(f)), "-")[[1]]; tau2 <- as.numeric(s[4])
  all <- read.csv(f); base <- all[all$prior == "package", ]; base <- base[order(base$r), ]
  for (p in PRIORS) { d <- all[all$prior == p, ]; d <- d[order(d$r), ]; stopifnot(identical(d$r, base$r)); cov <- d$lo <= tau2 & tau2 <= d$hi; x <- d$rmse / mean(base$rmse) - base$rmse / mean(base$rmse); lx <- d$log_loss - base$log_loss
    tables <- rbind(tables, data.frame(kind = s[1], n = as.integer(s[2]), G = as.integer(s[3]), tau2, chains = if (long) "long" else "default", prior = p, reps = nrow(d), coverage = mean(cov), se_coverage = se(cov),
      above = mean(d$lo > tau2), post_median = median(d$tau_median), width = median(d$hi - d$lo), rmse = mean(d$rmse), rmse_change_pct = 100 * mean(x), se_change_pct = 100 * se(x), log_loss_change = mean(lx), se_log_loss = se(lx),
      ci_coverage = mean(d$ci_coverage), ci_width = mean(d$ci_width), pi_coverage = mean(d$pi_coverage), pi_width = mean(d$pi_width), rmse_b = mean(d$rmse_b), b_coverage = mean(d$b_coverage),
      rhat_tau_sq_median = median(d$rhat_tau_sq), rhat_tau_sq_over_1.05 = mean(d$rhat_tau_sq > 1.05), rhat_log_over_1.05 = mean(d$rhat_log > 1.05), ess_bulk = median(d$ess_bulk), ess_tail = median(d$ess_tail), ess_mean_tau = median(d$ess_mean_tau),
      rhat_b_max = median(d$rhat_b_max), rhat_f_median = median(d$rhat_f_median), rhat_f_max = median(d$rhat_f_max), seconds = mean(d$seconds))) }
}
tables <- tables[order(tables$chains, tables$kind != "regression", tables$kind, tables$n, tables$G, tables$tau2), ]
save(tables[, 1 : 23], "compare.csv"); save(tables[, c(1 : 7, 24 : 33)], "compare_mixing.csv")
# chains 20 times as long against the default ones, on the same data
l <- NULL
for (f in list.files(raw, "_long.csv$", full.names = TRUE)) { a <- read.csv(sub("_long", "", f)); b <- read.csv(f); tau2 <- as.numeric(sub(".*-([0-9.]+)_long.csv$", "\\1", f)); m <- merge(a, b, by = c("r", "prior"))
  for (p in PRIORS) { d <- m[m$prior == p, ]; x <- d$rmse.y / d$rmse.x - 1; cx <- (d$lo.x <= tau2 & tau2 <= d$hi.x); cy <- (d$lo.y <= tau2 & tau2 <= d$hi.y)
    l <- rbind(l, data.frame(design = sub("_long.csv", "", basename(f)), prior = p, reps = nrow(d), rmse_change_pct = 100 * mean(x), se_pct = 100 * se(x), ci_coverage = mean(d$ci_coverage.x), ci_coverage_long = mean(d$ci_coverage.y),
      coverage = mean(cx), coverage_long = mean(cy), se_difference = se(cy - cx), log_lo_shift = mean(log(d$lo.y / d$lo.x)), log_median_shift = mean(log(d$tau_median.y / d$tau_median.x)), log_hi_shift = mean(log(d$hi.y / d$hi.x)),
      rhat_tau_sq_over_1.05_long = mean(d$rhat_tau_sq.y > 1.05), ess_bulk_long = median(d$ess_bulk.y))) } }
if (!is.null(l)) save(l, "compare_long.csv")
f <- file.path(raw, "real.csv"); if (file.exists(f)) { d <- read.csv(f); d$id <- paste(d$r, d$k); res <- NULL
  for (name in unique(d$data)) for (p in PRIORS) { x <- d[d$data == name & d$prior == p, ]; b <- d[d$data == name & d$prior == "package", ]; b <- b[match(x$id, b$id), ]; v <- if (all(is.na(x$rmse))) "log_loss" else "rmse"
    change <- tapply((x[[v]] - b[[v]]) / mean(b[[v]]), x$k + 100 * x$r, mean)
    res <- rbind(res, data.frame(data = name, prior = p, folds = nrow(x), metric = v, value = mean(x[[v]]), change_pct = 100 * mean(change), se_pct = 100 * se(change), pi_coverage = mean(x$pi_coverage), pi_width = mean(x$pi_width), brier = mean(x$brier))) }
  save(res, "real_data.csv") }
