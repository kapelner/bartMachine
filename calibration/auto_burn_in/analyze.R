#!/usr/bin/env Rscript
# Applies every rule to random groups of C chains of the pool, and measures the truth on the whole pool and on the reference chains. No fit is made.
# Usage: analyze.R <dir of study.R's units> <repository root> <out dir>
args <- commandArgs(trailingOnly = TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(args[2], "calibration", "stationary_prior", "common.R")); load_study_definitions(args[2])
source(file.path(here, "rules.R")); source(file.path(here, "cells.R"))
OUT <- args[3]; dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
SIZES <- c(4L, 8L, 16L, 32L); GROUP_COUNTS <- c(`4` = 64L, `8` = 64L, `16` = 64L, `32` = 24L); LEVELS <- c(0.1, 0.25, 0.5); RHATS <- c(1.01, 1.05, 1.1); NT <- length(CHECKPOINTS)
files <- list.files(args[1], "\\.rds$"); parts <- do.call(rbind, strsplit(sub("\\.rds$", "", files), "_"))
sets <- unique(data.frame(cell = parts[, 1], set = as.integer(parts[, 2])))
bind <- function(l) {   # joins arrays of draws x chains x quantities along the chains
  d <- dim(l[[1]]); a <- aperm(array(unlist(l), c(d, length(l))), c(1, 2, 4, 3)); dim(a) <- c(d[1], d[2] * length(l), d[3])
  stopifnot(identical(a[, d[2] + 1L, d[3]], l[[2]][, 1, d[3]])); a
}

read_kind <- function(cell, set, kind) lapply(file.path(args[1], files[parts[, 1] == cell & parts[, 2] == set & parts[, 3] == kind]), readRDS)
monitored <- function(l) {      # draws x chains x quantities, sigma^2 last
  a <- bind(lapply(l, `[[`, "f")) / 1000
  if (is.null(l[[1]]$sigsq)) return(a)
  s <- do.call(cbind, lapply(l, `[[`, "sigsq")); array(c(a, s), dim(a) + c(0, 0, 1))
}
accuracy <- function(draws, ft) {   # draws: rows x draws
  ci <- matrixStats::rowQuantiles(draws, probs = c(0.025, 0.975))
  c(sqrt(mean((rowMeans(draws) - ft)^2)), mean(ft >= ci[, 1] & ft <= ci[, 2]))
}
analyze <- function(cell, set) {
  key <- data.frame(cell = cell, set = set); set.seed(set)
  pool <- read_kind(cell, set, "pool"); ref <- read_kind(cell, set, "ref"); d <- cell_data(CELLS[[cell]], set)
  x <- monitored(pool); it <- pool[[1]]$it; M <- dim(x)[2]; Q <- dim(x)[3]
  # the reference: means and SDs of the second half of the long chains
  r <- monitored(ref); keep <- ref[[1]]$it > max(ref[[1]]$it) / 2; r1 <- r[ref[[1]]$it <= max(ref[[1]]$it) / 2 & ref[[1]]$it > max(ref[[1]]$it) / 4, , , drop = FALSE]; r <- r[keep, , , drop = FALSE]
  ref_chain <- apply(r, 2:3, mean); E <- colMeans(ref_chain); S <- apply(r, 3, sd); E_se <- apply(ref_chain, 2, sd) / sqrt(nrow(ref_chain))
  half <- (apply(r1, 2:3, mean) - ref_chain); half_z <- colMeans(half) / (apply(half, 2, sd) / sqrt(nrow(half)))
  reference <- cbind(key, chains = nrow(ref_chain), max_se = max(E_se / S), median_se = median(E_se / S), rhat_max = max(apply(r, 3, posterior::rhat)),
    drift_last_doubling_rms = sqrt(mean((colMeans(half) / S)^2)), drift_last_doubling_z2 = mean(half_z^2))
  # window moments of every chain
  mom <- lapply(WINDOWS, function(w) lapply(CHECKPOINTS, function(t) { a <- vapply(seq_len(M), function(c) window_moments(x[, c, ], it, w(t)), matrix(0, Q, 3)); dimnames(a) <- list(NULL, c("first", "last", "second_moment"), NULL); a }))
  # truth 1: the expected drift between the windows, from the whole pool; and the power
  truth <- do.call(rbind, lapply(names(WINDOWS), function(w) do.call(rbind, lapply(seq_len(NT), function(k) {
    s <- smallest_delta(mom[[w]][[k]]); dr <- abs(s[, "drift"]); se <- s[, "sd_diff"] / sqrt(M)
    need <- function(delta) { C <- 2:5000; sdm <- max(s[, "sd_diff"]); C[which(qt(1 - ALPHA, C - 1) * sdm / sqrt(C) < delta)[1]] }   # chains needed if there were no drift at all
    cbind(key, window = w, checkpoint = CHECKPOINTS[k], max_drift = max(dr), max_drift_se = se[which.max(dr)], rms_drift = sqrt(max(0, mean(dr^2 - se^2))),
      max_lower = max(dr - 2 * se), median_sd_diff = median(s[, "sd_diff"]), max_sd_diff = max(s[, "sd_diff"]), need_0.1 = need(0.1), need_0.25 = need(0.25), need_0.5 = need(0.5)) }))))
  # truth 2: the draws that would be returned (250 iterations after the checkpoint) against the reference
  distance <- do.call(rbind, lapply(seq_len(NT), function(k) {
    i <- it > CHECKPOINTS[k] & it <= CHECKPOINTS[k] + 250
    cm <- apply(x[i, , , drop = FALSE], 2:3, mean); b <- (colMeans(cm) - E) / S; se <- sqrt(apply(cm, 2, var) / M + E_se^2) / S
    v <- apply(x[i, , , drop = FALSE], 3, function(z) var(c(z))) / S^2
    cbind(key, checkpoint = CHECKPOINTS[k], rms = sqrt(max(0, mean(b^2 - se^2))), max = max(abs(b)), max_se = se[which.max(abs(b))], over_0.1 = mean(abs(b) - 2 * se > 0.1), over_0.25 = mean(abs(b) - 2 * se > 0.25),
      over_0.5 = mean(abs(b) - 2 * se > 0.5), max_lower = max(abs(b) - 2 * se), sigsq = if (Q > N_MONITOR) mean(cm[, Q]) else NA, sigsq_ref = if (Q > N_MONITOR) E[Q] else NA, var_ratio_median = median(v), var_ratio_min = min(v), var_ratio_max = max(v)) }))
  # the groups
  test <- bind(lapply(pool, function(l) l$test)) / 1000; test_it <- pool[[1]]$test_it; at <- pool[[1]]$checkpoint
  groups <- do.call(rbind, lapply(SIZES[SIZES <= M], function(C) {
    GROUPS <- GROUP_COUNTS[[as.character(C)]]
    ids <- do.call(rbind, lapply(seq_len(ceiling(GROUPS / (M %/% C))), function(i) matrix(sample(M)[seq_len(C * (M %/% C))], ncol = C)))[seq_len(GROUPS), ]
    do.call(rbind, lapply(seq_len(GROUPS), function(g) do.call(rbind, lapply(seq_len(NT), function(k) {
      t <- CHECKPOINTS[k]; id <- ids[g, ]; i <- which(it > t / 2 & it <= t); i <- i[seq(1, length(i), by = max(1, length(i) %/% 500))]   # at most 500 draws of each chain for R-hat, for speed
      a <- accuracy(matrix(aperm(test[at == t & test_it <= t + 1000 / C, id, , drop = FALSE], c(3, 1, 2)), nrow = N_TEST), d$ft)
      u <- vapply(names(WINDOWS), function(w) max(smallest_delta(mom[[w]][[k]][, , id])[, "delta"]), 0)
      q <- quantile(smallest_delta(mom$thirds[[k]][, , id])[, "delta"], c(0.5, 0.9), names = FALSE)   # softer versions: half, or 90%, of the quantities pass
      cbind(key, C = C, group = g, checkpoint = t, t(u), thirds_half = q[1], thirds_90 = q[2], rhat = max(apply(x[i, id, , drop = FALSE], 3, posterior::rhat)), rmse = a[1], coverage = a[2]) }))))
  }))
  ref_test <- bind(lapply(ref, function(l) l$test)) / 1000
  a <- accuracy(matrix(aperm(ref_test, c(3, 1, 2)), nrow = N_TEST), d$ft)
  def <- read_kind(cell, set, "default")
  da <- vapply(def, function(l) accuracy(matrix(aperm(l$test / 1000, c(3, 1, 2)), nrow = N_TEST), d$ft), numeric(2))
  fixed <- rbind(cbind(key, what = "reference, all draws", rmse = a[1], coverage = a[2], rmse_se = NA), cbind(key, what = "default fit", rmse = mean(da[1, ]), coverage = mean(da[2, ]), rmse_se = sd(da[1, ]) / sqrt(ncol(da))))
  list(reference = reference, truth = truth, distance = distance, groups = groups, fixed = fixed, pool = cbind(key, chains = M, fit_secs = mean(vapply(pool, `[[`, 0, "fit_secs")), model_MB = mean(vapply(pool, `[[`, 0, "model_MB"))))
}
res <- mclapply(seq_len(nrow(sets)), function(i) tryCatch(analyze(sets$cell[i], sets$set[i]), error = function(e) stop(sets$cell[i], ": ", conditionMessage(e))), mc.cores = min(WORKERS, 4), mc.preschedule = FALSE)
bad <- vapply(res, inherits, NA, "try-error"); if (any(bad)) { print(res[bad]); quit(status = 1) }
for (n in names(res[[1]])) { t <- do.call(rbind, lapply(res, `[[`, n)); num <- vapply(t, is.double, NA); t[num] <- lapply(t[num], signif, 5); write.csv(t, file.path(OUT, paste0(n, ".csv")), row.names = FALSE) }
