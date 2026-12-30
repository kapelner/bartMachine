#!/usr/bin/env Rscript
# The tables from the outputs of analyze_chains.R (no fit). Usage: summarize.R <dir with truth, rule1, rule2 .csv.gz>
a <- commandArgs(trailingOnly = TRUE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "stop_rules.R"))
rd <- function(n) read.csv(file.path(a[1], paste0(n, ".csv.gz"))); truth <- rd("truth"); r1 <- rd("rule1"); r2 <- rd("rule2"); options(width = 200)
if (!all(is.na(r2$loss))) { r2$rmse_train <- r2$loss; r2$cover_train <- r2$cover; cat("RMSE and coverage below are HELD-OUT (RMSE of y or log loss for real data)\n") } else cat("RMSE and coverage below are on the 50 training rows (true f)\n")
TOLS <- c(0.0005, 0.001, 0.002, 0.005); M <- if (is.null(truth$chains)) 64 else truth$chains[1]; key <- c("cell", "set", "C", "group"); looks <- sort(unique(truth$checkpoint)); L <- length(looks)
save <- function(d, n) { num <- vapply(d, is.numeric, NA); d[num] <- lapply(d[num], signif, 4); write.csv(d, file.path(a[1], paste0(n, ".csv")), row.names = FALSE); d }
# standard error of a rate: only disjoint groups count, M / C in each data set; and not below the spread between data sets
rate_se <- function(v, set, C) { m <- tapply(v, set, mean); max(sqrt(mean(v) * (1 - mean(v)) / (length(m) * M / C)), if (length(m) > 1) sd(m) / sqrt(length(m)) else 0) }
cat("TRUTH, mean of the data sets, in thousandths of var(y)\n"); t1 <- truth; for (v in setdiff(names(t1), c("cell", "set", "checkpoint", "var_y", "rmse_all", "noise_share", "chains", "fit_secs", "n", "n_test"))) t1[[v]] <- 1000 * t1[[v]]
tm <- aggregate(t1[setdiff(names(t1), c("cell", "set", "checkpoint"))], t1[c("checkpoint", "cell")], mean); print(save(tm, "truth_mean"), digits = 3)
cat("squared bias by data set\n"); print(xtabs(bias2 ~ paste(cell, set) + checkpoint, t1), digits = 2); print(round(xtabs(bias2_se ~ paste(cell, set) + checkpoint, t1), 2))
r1 <- r1[do.call(order, r1[c("window", key, "checkpoint")]), ]; ti <- match(paste(r1$cell, r1$set, r1$checkpoint), paste(truth$cell, truth$set, truth$checkpoint))
r1$bias2 <- truth$bias2[ti]; r1$true_drift <- ifelse(r1$window == "thirds", truth$drift_thirds[ti], truth$drift_doubled[ti])
stops <- do.call(rbind, lapply(c("t_top", "t_top_corrected", "jackknife", "estimate"), function(l) do.call(rbind, lapply(TOLS, function(tol) {
  ok <- logical(nrow(r1)); for (C in unique(r1$C)) { i <- r1$C == C; ok[i] <- if (l == "estimate") r1$drift[i] <= tol else passes(r1[i, ], C, tol, limit = l) }
  ok <- matrix(ok, L); f <- apply(ok, 2, function(z) which(z)[1]); row <- (seq_len(ncol(ok)) - 1) * L + ifelse(is.na(f), L, f)
  cbind(r1[row, c("window", key, "checkpoint", "bias2", "true_drift")], limit = l, tol = tol, passed = !is.na(f)) }))))
stops$early <- stops$passed & stops$bias2 > 2 * stops$tol; stops$early_drift <- stops$passed & stops$true_drift > stops$tol
s1 <- do.call(rbind, by(stops, stops[c("C", "cell", "tol", "window", "limit")], function(d) data.frame(d[1, c("limit", "window", "tol", "cell", "C")], passed = mean(d$passed), se = rate_se(d$passed, d$set, d$C[1]),
  stop_median = if (any(d$passed)) median(d$checkpoint[d$passed]) else NA, early_of_stops = if (any(d$passed)) sum(d$early) / sum(d$passed) else NA, early_of_runs = mean(d$early), early_se = rate_se(d$early, d$set, d$C[1]), drift_above = mean(d$early_drift), bias2_at_stop = if (any(d$passed)) 1000 * mean(d$bias2[d$passed]) else NA)))
s1 <- save(s1, "rule1_summary"); cat("\nRULE 1, t_top\n"); print(s1[s1$limit == "t_top" & s1$window == "doubled", -c(1, 2)], row.names = FALSE, digits = 2); cat("\nother limits and windows, tolerance 0.001\n"); print(s1[s1$tol == 0.001 & !(s1$limit == "t_top" & s1$window == "doubled"), ], row.names = FALSE, digits = 2)
cat("\nmedian noise of the drift estimate, thousandths\n"); print(round(1000 * tapply(r1$noise[r1$window == "doubled"], r1[r1$window == "doubled", c("checkpoint", "C", "cell")], median), 2))
# RULE 2 from a given start: at doubling numbers of draws, two in a row at or below the tolerance, never before 1,000 draws
r2 <- r2[do.call(order, r2[c(key, "start", "draws")]), ]
rule2 <- function(start_of, tol, label) { d <- r2; d$want <- start_of(d); d <- d[!is.na(d$want) & d$start == d$want, ]
  id <- do.call(paste, d[key]); ok <- d$gap <= tol; before <- c(FALSE, head(ok, -1)) & c(FALSE, head(id, -1) == id[-1])      # d is ordered by group and draws
  hit <- which(ok & before & d$draws >= 1000); u <- unique(id); k <- hit[match(u, id[hit])]; end <- length(id) + 1L - match(u, rev(id)); at <- which(d$draws == 1000); b <- at[match(u, id[at])]
  cbind(d[ifelse(is.na(k), end, k), ], tol = tol, label = label, enough = !is.na(k), rmse_1000 = d$rmse_train[b], cover_1000 = d$cover_train[b], err_1000 = d$err_pool[b], gap_1000 = d$gap[b]) }
tab2 <- function(d) { out <- do.call(rbind, by(d, d[c("C", "cell", "tol", "label")], function(g) { C <- g$C[1]; e <- g$enough; ms <- aggregate(cbind(rmse_train, rmse_1000, cover_train, cover_1000) ~ set, g, mean, na.action = na.pass); lr <- log(ms$rmse_train / ms$rmse_1000)
  sh <- function(v) if (any(e)) mean(v[e]) else NA; data.frame(g[1, c("label", "tol", "cell", "C")], enough = mean(e), se = rate_se(e, g$set, C), draws_median = median(g$draws), draws_mean = mean(g$draws),
    early_pool = sh(g$err_pool > 2 * g$tol), early_pool_se = if (any(e)) rate_se(e & g$err_pool > 2 * g$tol, g$set, C) else NA, early_ref = sh(g$err_ref > 2 * g$tol), early_ref_se = if (any(e)) rate_se(e & g$err_ref > 2 * g$tol, g$set, C) else NA,
    gap = 1000 * mean(g$gap), err_pool = 1000 * mean(g$err_pool), err_ref = 1000 * mean(g$err_ref), rmse_ratio = exp(mean(lr)), ratio_se = sd(lr) / sqrt(length(lr)), cover_1000 = mean(ms$cover_1000), cover = mean(ms$cover_train)) })); rownames(out) <- NULL; out }
fixed <- tab2(do.call(rbind, lapply(TOLS, function(t) rule2(function(d) 250, t, "after 250"))))
st <- stops[stops$limit == "t_top" & stops$window == "doubled" & stops$passed, ]; after <- function(tol) { s <- st[st$tol == tol, ]; function(d) s$checkpoint[match(do.call(paste, d[key]), do.call(paste, s[key]))] }
both <- lapply(TOLS, function(t) if (any(st$tol == t)) rule2(after(t), t, "after rule 1")); both <- tab2(do.call(rbind, both))
s2 <- save(rbind(fixed, both), "rule2_summary"); cat("\nRULE 2\n"); print(s2, row.names = FALSE, digits = 3)
cal <- r2[r2$start == 250, ]; cal <- aggregate(cbind(gap, err_pool, err_ref, rmse_train, cover_train) ~ draws + C + cell, cal, mean, na.action = na.pass); cal$gap_over_error <- cal$gap / cal$err_pool; cat("\nestimated gap against the true sampling error after a burn-in of 250, by number of draws (thousandths)\n"); cal[c("gap", "err_pool", "err_ref")] <- 1000 * cal[c("gap", "err_pool", "err_ref")]; print(save(cal, "gap_check"), digits = 3)
