#!/usr/bin/env Rscript
# The tables of README.md from the raw output of fits.R and rbart.R. Usage: Rscript analyze.R RAW_DIR OUT_DIR
args <- commandArgs(trailingOnly = TRUE); raw <- args[1]; out <- args[2]
files <- list.files(raw, "^[0-9]+-[0-9]+-[0-9.]+_.*csv$", full.names = TRUE)
covers <- function(lo, hi, truth) as.numeric(lo <= truth & truth <= hi)
line <- function(d, id, prior, lo, hi, mean) { cov <- covers(d[[lo]], d[[hi]], id$tau2)
  data.frame(id, prior, reps = nrow(d), coverage = mean(cov), se = sd(cov) / sqrt(nrow(d)), above = mean(d[[lo]] > id$tau2), below = mean(d[[hi]] < id$tau2),
    coverage_realized = mean(covers(d[[lo]], d[[hi]], d$realized)), post_mean = mean(d[[mean]]), se_mean = sd(d[[mean]]) / sqrt(nrow(d)), median_width = median(d[[hi]] - d[[lo]])) }
tau <- fits <- NULL
for (f in files) {
  d <- read.csv(f); d <- d[order(d$r), ]; p <- strsplit(sub("\\.csv$", "", basename(f)), "_")[[1]]; s <- as.numeric(strsplit(p[1], "-")[[1]])
  id <- data.frame(n = s[1], G = s[2], tau2 = s[3], chains = if ("long" %in% p) "20 times longer" else "study's")
  name <- if (p[2] == "default") "IG(1, s0)" else sprintf("IG(%s s0)", sub(",", ", ", p[2]))
  tau <- rbind(tau, line(d, id, name, "lo", "hi", "tau_mean"), line(d, id, paste(name, "- intercepts known"), "ideal_lo", "ideal_hi", "ideal_mean"))
  if ("hc_lo" %in% names(d)) tau <- rbind(tau, line(d, id, "half-Cauchy (weights)", "hc_lo", "hc_hi", "hc_mean"), line(d, id, "half-t3 (weights)", "ht3_lo", "ht3_hi", "ht3_mean"))
  study <- d[d$r <= 100, ]
  if (p[2] == "default" && s[2] == 20 && s[3] == 1) tau <- rbind(tau, line(study, transform(id, chains = paste(chains, "(replicates 1-100)")), name, "lo", "hi", "tau_mean"),
    if (!("long" %in% p)) line(d[d$r <= 20, ], transform(id, chains = paste(chains, "(replicates 1-20)")), name, "lo", "hi", "tau_mean"))
  m <- function(v) if (v %in% names(d)) mean(d[[v]]) else NA
  e <- function(v) if (v %in% names(d)) sd(d[[v]]) / sqrt(nrow(d)) else NA
  fits <- rbind(fits, data.frame(id, prior = name, reps = nrow(d), s0 = m("s0"), agree_with_known = mean(covers(d$lo, d$hi, s[3]) == covers(d$ideal_lo, d$ideal_hi, s[3])),
    rhat_median = median(d$rhat), rhat_max = max(d$rhat), ess_bulk_median = median(d$ess_bulk), ess_bulk_min = min(d$ess_bulk), ks_p_below_0.05 = mean(d$ks_p < 0.05),
    ks_of_ks = suppressWarnings(ks.test(d$ks_p, "punif")$p.value), excess_b2 = mean(d$sum_b2 / d$realized / s[2] - 1), mean_b_error_sd = sd(d$mean_b_error), rmse_b = m("rmse_b"), se_rmse_b = e("rmse_b"),
    rmse_f = m("rmse_f"), se_rmse_f = e("rmse_f"), ci_coverage = m("ci_coverage"), ci_width = m("ci_width"), pi_coverage = m("pi_coverage"), pi_width = m("pi_width")))
}
paired <- NULL  # the small rate less the default, on the same data
for (f in grep("_default.csv$", files, value = TRUE)) { g <- sub("default", "0.5,0.05", f); if (!file.exists(g)) next
  d <- merge(read.csv(f), read.csv(g), by = "r"); for (v in c("rmse_b", "rmse_f", "ci_coverage", "ci_width", "pi_coverage", "pi_width")) { x <- d[[paste0(v, ".y")]] - d[[paste0(v, ".x")]]
    paired <- rbind(paired, data.frame(design = sub("_.*", "", basename(f)), metric = v, reps = nrow(d), default = mean(d[[paste0(v, ".x")]]), difference = mean(x), se = sd(x) / sqrt(nrow(d)))) } }
save <- function(d, name) { num <- vapply(d, is.numeric, NA); d[num] <- lapply(d[num], signif, 4); print(d, width = 250, row.names = FALSE); cat("\n"); write.csv(d, file.path(out, name), row.names = FALSE) }
options(width = 250)
save(tau, "coverage.csv"); save(fits, "fits.csv"); save(paired, "predictions.csv")
if (file.exists(file.path(raw, "rbart.csv"))) { r <- read.csv(file.path(raw, "rbart.csv")); x <- r$rbart_vi_mean / r$bartMachine_mean
  save(data.frame(reps = nrow(r), coverage_bartMachine = mean(covers(r$bartMachine_lo, r$bartMachine_hi, 1)), coverage_rbart_vi = mean(covers(r$rbart_vi_lo, r$rbart_vi_hi, 1)),
    mean_bartMachine = mean(r$bartMachine_mean), mean_rbart_vi = mean(r$rbart_vi_mean), ratio = mean(x), se_ratio = sd(x) / sqrt(nrow(r))), "rbart_vi.csv") }
