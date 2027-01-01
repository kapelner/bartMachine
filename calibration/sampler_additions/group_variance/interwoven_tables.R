#!/usr/bin/env Rscript
# The tables and the rule of part 3 of README.md: compare.R's rows for "interwoven" beside those of part 2, on the same data sets. Usage: Rscript interwoven_tables.R PART2_DIR PART3_DIR OUT_DIR
args <- commandArgs(trailingOnly = TRUE); part2 <- args[1]; part3 <- args[2]; out <- args[3]; options(width = 250)
se <- function(x) sd(x) / sqrt(length(x)); get <- function(f) if (file.exists(f)) read.csv(f)
save <- function(d, name) { num <- vapply(d, is.numeric, NA); d[num] <- lapply(d[num], signif, 4); print(d, row.names = FALSE); cat("\n"); write.csv(d, file.path(out, name), row.names = FALSE) }
load <- function(name) { all <- rbind(get(file.path(part2, name)), get(file.path(part3, "more", name)), get(file.path(part3, name))); all <- all[all$prior %in% c("package", "half-cauchy", "interwoven"), ]; r <- Reduce(intersect, split(all$r, all$prior)); all[all$r %in% r, ] }
one <- function(all, p) { d <- all[all$prior == p, ]; d[order(d$r), ] }
boot <- function(a, b) { set.seed(1); sd(replicate(2000, { i <- sample(length(a), replace = TRUE); median(a[i]) - median(b[i]) })) }
tables <- NULL
for (f in list.files(part3, "^[a-z]+-[0-9]+-[0-9]+-[0-9.]+\\.csv$")) {
  all <- load(f); s <- strsplit(sub("\\.csv$", "", f), "-")[[1]]; tau2 <- as.numeric(s[4]); P <- one(all, "package"); H <- one(all, "half-cauchy")
  for (p in c("package", "half-cauchy", "interwoven")) { d <- one(all, p); stopifnot(identical(d$r, P$r)); cov <- function(d) as.numeric(d$lo <= tau2 & tau2 <= d$hi); x <- 100 * (d$rmse - P$rmse) / mean(P$rmse); h <- 100 * (d$rmse - H$rmse) / mean(H$rmse)
    tables <- rbind(tables, data.frame(kind = s[1], n = as.integer(s[2]), G = as.integer(s[3]), tau2, prior = p, reps = nrow(d), coverage = mean(cov(d)), se = se(cov(d)), against_H = mean(cov(d) - cov(H)), se_H = se(cov(d) - cov(H)),
      width = median(d$hi - d$lo), rmse_pct_P = mean(x), se_P = se(x), rmse_pct_H = mean(h), se_rmse_H = se(h), ci_coverage = mean(d$ci_coverage), pi_coverage = mean(d$pi_coverage), rhat_over_1.05 = mean(d$rhat_tau_sq > 1.05), rhat = median(d$rhat_tau_sq),
      ess_bulk = median(d$ess_bulk), ess_tail = median(d$ess_tail), rhat_b_max = median(d$rhat_b_max), rhat_f_max = median(d$rhat_f_max), rhat_f_max_less_P = median(d$rhat_f_max) - median(P$rhat_f_max), se_rhat_f = if (anyNA(d$rhat_f_max)) NA else boot(d$rhat_f_max, P$rhat_f_max), lo_against_H = exp(mean(log(d$lo / H$lo))))) }
}
tables <- tables[order(tables$kind != "regression", tables$kind, tables$n, tables$G, tables$tau2), ]
save(tables[, 1 : 17], "interwoven.csv"); save(tables[, c(1 : 6, 18 : 26)], "interwoven_mixing.csv")
l <- NULL
for (f in list.files(part3, "_long.csv$")) { long <- load(f); short <- load(sub("_long", "", f)); tau2 <- as.numeric(sub(".*-([0-9.]+)_long.csv$", "\\1", f)); reference <- one(long, "interwoven")
  for (p in c("package", "half-cauchy", "interwoven")) { b <- one(long, p); a <- one(short, p); a <- a[match(b$r, a$r), ]; x <- 100 * (b$rmse / a$rmse - 1); cx <- a$lo <= tau2 & tau2 <= a$hi; cy <- b$lo <= tau2 & tau2 <= b$hi
    l <- rbind(l, data.frame(design = sub("_long.csv", "", f), prior = p, reps = nrow(b), rmse_change_pct = mean(x), se = se(x), coverage = mean(cx), coverage_long = mean(cy), se_difference = se(cy - cx), lower_end_over_long = exp(mean(log(a$lo / b$lo))), upper_end_over_long = exp(mean(log(a$hi / b$hi))),
      lower_end_over_long_interwoven = if (p == "package") NA else exp(mean(log(a$lo / reference$lo))), rhat_over_1.05_long = mean(b$rhat_tau_sq > 1.05), ess_long = median(b$ess_bulk))) } }
save(l, "interwoven_long.csv")
# not part of the rule: tau^2 all but fixed at its true value (0.01 for 0), so that nothing is left of its mixing. How does R-hat of the predictions compare with P's then?
k <- NULL
for (f in list.files(file.path(part3, "known"), "csv$")) { all <- load(f); P <- one(all, "package"); K <- read.csv(file.path(part3, "known", f)); K <- K[match(P$r, K$r), ]
  for (p in c("package", "half-cauchy", "interwoven", "known")) { d <- if (p == "known") K else one(all, p)
    k <- rbind(k, data.frame(design = sub(".csv", "", f), prior = p, reps = nrow(d), rhat_f_max = median(d$rhat_f_max), less_P = median(d$rhat_f_max) - median(P$rhat_f_max), se_P = boot(d$rhat_f_max, P$rhat_f_max), against_known = median(d$rhat_f_max) - median(K$rhat_f_max),
      se_known = boot(d$rhat_f_max, K$rhat_f_max), rhat_f_median = mean(d$rhat_f_median), rmse_pct_known = 100 * mean(d$rmse - K$rmse) / mean(K$rmse))) } }
if (!is.null(k)) save(k, "interwoven_known.csv")
