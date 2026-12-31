#!/usr/bin/env Rscript
# The tables of REPORT.md from results/*.csv (seconds, no fit). Usage: summarize.R [results dir]
a <- commandArgs(trailingOnly = TRUE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
dir <- if (length(a)) a[1] else file.path(here, "results"); rd <- function(n) { f <- file.path(dir, paste0(n, ".csv")); read.csv(if (file.exists(f)) f else paste0(f, ".gz")) }
g <- rd("groups"); truth <- rd("truth"); dist <- rd("distance"); ck <- sort(unique(g$checkpoint)); CAP <- max(ck)
key <- c("cell", "set", "C", "group")
g <- g[do.call(order, g[c(key, "checkpoint")]), ]; k <- length(ck); n <- nrow(g) / k
rules <- c(lapply(c(thirds = "thirds", late = "late", doubled = "doubled", half = "thirds_half", q90 = "thirds_90"), function(v) list(v = v, cut = c(0.1, 0.25, 0.5))), list(rhat = list(v = "rhat", cut = c(1.01, 1.05, 1.1))))
stops <- do.call(rbind, lapply(names(rules), function(r) do.call(rbind, lapply(rules[[r]]$cut, function(ct) {
  ok <- matrix(g[[rules[[r]]$v]] < ct, k); first <- apply(ok, 2, function(z) which(z)[1]); at <- ifelse(is.na(first), k, first); row <- (seq_len(n) - 1) * k
  d <- g[row + at, c(key, "checkpoint", "rmse", "coverage")]
  d$rule <- r; d$cut <- ct; d$passed <- !is.na(first)
  d$rmse_250 <- g$rmse[row + 1]; d$cov_250 <- g$coverage[row + 1]; d$rmse_long <- g$rmse[row + k]; d$cov_long <- g$coverage[row + k]
  delta <- if (r == "rhat") 0.25 else ct   # an R-hat rule has no delta: judged at 0.25
  w <- if (r %in% c("late", "doubled")) r else "thirds"
  tr <- truth[truth$window == w, ]; i <- match(paste(d$cell, d$set, d$checkpoint), paste(tr$cell, tr$set, tr$checkpoint)); j <- match(paste(d$cell, d$set, d$checkpoint), paste(dist$cell, dist$set, dist$checkpoint))
  d$drift_point <- d$passed & tr$max_drift[i] >= delta; d$drift_sure <- d$passed & tr$max_lower[i] >= delta; d$far_sure <- d$passed & dist$max_lower[j] >= delta; d$far_point <- d$passed & dist$max[j] >= delta
  d })))) 
per <- 64; se <- function(p, C, sets) sqrt(p * (1 - p) / (sets * per %/% C))
tab <- do.call(rbind, by(stops, stops[c("C", "cut", "rule", "cell")], function(d) { s <- length(unique(d$set)); m <- function(v) mean(d[[v]]); C <- d$C[1]
  bs <- aggregate(cbind(rmse, rmse_250, rmse_long, coverage, cov_250, cov_long) ~ set, d, mean); lr <- log(bs$rmse / bs$rmse_250)
  data.frame(cell = d$cell[1], rule = d$rule[1], cut = d$cut[1], C = C, passed = m("passed"), passed_se = se(m("passed"), C, s), median_stop = if (any(d$passed)) median(d$checkpoint[d$passed]) else NA, mean_iterations = mean(d$checkpoint),
    drift_point = m("drift_point"), drift_sure = m("drift_sure"), drift_se = se(m("drift_point"), C, s), far_point = m("far_point"), far_sure = m("far_sure"), far_se = se(m("far_point"), C, s),
    rmse_ratio = exp(mean(lr)), ratio_se = sd(lr) / sqrt(s), coverage = mean(bs$coverage), cov_se = sd(bs$coverage) / sqrt(s)) }))
rownames(tab) <- NULL; num <- vapply(tab, is.numeric, NA); tab[num] <- lapply(tab[num], round, 4); write.csv(tab, file.path(dir, "rules.csv"), row.names = FALSE)
fixed <- do.call(rbind, by(g, g[c("checkpoint", "C", "cell")], function(d) { b <- aggregate(cbind(rmse, coverage) ~ set, d, mean); b0 <- g[g$cell == d$cell[1] & g$C == d$C[1] & g$checkpoint == 250, ]; b0 <- aggregate(rmse ~ set, b0, mean); lr <- log(b$rmse / b0$rmse)
  data.frame(cell = d$cell[1], C = d$C[1], checkpoint = d$checkpoint[1], rmse = mean(b$rmse), ratio = exp(mean(lr)), ratio_se = sd(lr) / sqrt(nrow(b)), coverage = mean(b$coverage), cov_se = sd(b$coverage) / sqrt(nrow(b)), max_rhat = median(d$rhat), smallest_delta = median(d$thirds), least_delta = min(d$thirds)) }))
rownames(fixed) <- NULL; num <- vapply(fixed, is.numeric, NA); fixed[num] <- lapply(fixed[num], round, 4); write.csv(fixed, file.path(dir, "fixed_burn_in.csv"), row.names = FALSE)
options(width = 220); cat("rules\n"); print(tab[tab$rule %in% c("thirds", "rhat"), ], row.names = FALSE)
cat("\nother windows and softer versions (delta >= 0.25)\n"); print(tab[!tab$rule %in% c("thirds", "rhat") & tab$cut > 0.1, 1:14], row.names = FALSE)
cat("\nfixed burn-in\n"); print(fixed, row.names = FALSE)
avg <- function(d, by) { v <- setdiff(names(d)[vapply(d, is.numeric, NA)], c("set", by)); x <- aggregate(d[v], d[rev(by)], mean); x[v] <- lapply(x[v], round, 3); x }
cat("\ndrift between the windows, whole pool\n"); print(avg(truth[truth$window == "thirds", ], c("cell", "checkpoint")), row.names = FALSE)
cat("\ndistance from the reference\n"); print(avg(dist, c("cell", "checkpoint")), row.names = FALSE)
cat("\nreference chains\n"); print(rd("reference")); print(rd("fixed")); print(rd("pool"))
