#!/usr/bin/env Rscript
# The rules on random groups of chains, and the truth. One rds per cell and set. Usage: analyze.R <units dir> <out dir> <repository root> <data dir> <second start> <cell_set,...>
args <- commandArgs(TRUE); ROOT <- args[3]; DATA <- args[4]; ALT <- args[5]
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(ROOT, "calibration", "stationary_prior", "common.R")); load_study_definitions(ROOT); source(file.path(here, "cells.R")); source(file.path(here, "rules.R")); source(file.path(here, "load.R"))
GROUPS <- 64L; CS <- c(4L, 8L, 16L); DELTAS <- c(0.15, 0.25, 0.5); K <- length(CHECKPOINTS); NB <- 1624L
analyse <- function(key) {
  cell <- sub("_[0-9]+$", "", key); set <- as.integer(sub(".*_", "", key)); D <- load_set(args[1], cell, set, c("stump", ALT)); d <- cell_data(cell, set); R <- D$ref; S <- D$pools$stump; W <- D$pools[[ALT]]
  sc <- function(x) sweep(x, 2, R$sd, "/"); rf <- sc(R$f); r1 <- rf[R$half == 0, ]; r2 <- rf[R$half == 1, ]
  # the truth: root mean square bias of E f over the 250 iterations after each checkpoint, for the stumps group and for half and half
  truth <- do.call(rbind, lapply(seq_len(K), function(k) { a <- sc(S$aft[, , k]); b <- sc(W$aft[, , k])
    est <- function(a, b, x, y) { ss <- cross_bias(a, a, x, y, TRUE); ww <- cross_bias(b, b, x, y, TRUE); sw <- cross_bias(a, b, x, y, FALSE); c(stump = ss, mixed = (ss + ww + 2 * sw) / 4) }
    jk <- function(M, f) { g <- rep_len(1:8, nrow(M)); v <- vapply(1:8, function(i) f(M[g != i, , drop = FALSE]), c(0, 0)); 7 / 8 * rowSums((v - rowMeans(v))^2) }
    e <- est(a, b, r1, r2); v <- jk(a, function(m) est(m, b, r1, r2)) + jk(b, function(m) est(a, m, r1, r2)) + jk(r1, function(m) est(a, b, m, r2)) + jk(r2, function(m) est(a, b, r1, m))
    data.frame(k = k, group = names(e), ms_bias = unname(e), se = unname(sqrt(v))) }))
  sums <- if (d$class) "leaves" else c("sigsq", "leaves"); bins <- lapply(CHECKPOINTS, make_bins)
  binned <- lapply(setNames(sums, sums), function(s) lapply(bins, function(b) bin_chains(S[[s]], b)))
  late <- lapply(CHECKPOINTS, function(t) which(seq_len(NB) * 10 > t / 2 & seq_len(NB) * 10 <= t))
  limitB <- function(g) sapply(MODELS, function(m) sapply(seq_len(K), function(k) max(vapply(sums, function(s) { x <- S[[s]][late[[k]], g]; sd <- sqrt(mean(S[[paste0(s, "2")]][late[[k]], g]) - mean(x)^2)
    decay_limit(binned[[s]][[k]][, g, drop = FALSE], sd, bins[[k]], CHECKPOINTS[k], m)[["limit"]] }, 0))))              # looks x models
  to_y <- if (d$class) pnorm else identity
  metrics <- function(C, gs, gw) t(vapply(seq_len(K), function(k) {
    pick <- function(l, g) if (length(g)) l[g, , k, drop = FALSE][, , 1, drop = TRUE] else NULL
    m <- to_y(colMeans(rbind(pick(S$test[[as.character(C)]], gs), pick(W$test[[as.character(C)]], gw)))); o <- c(rmse = sqrt(mean((m - (if (is.null(d$ft)) d$yt else d$ft))^2)), cover = NA, score = NA)
    if (!is.null(d$ft)) { i <- which(S$draw_check == k & S$draw_pos <= 1000 / C);
      x <- to_y(rbind(dr2(S, gs, i), dr2(W, gw, i)) / 1000); q <- apply(x, 2, quantile, c(0.025, 0.975)); f <- d$ft[seq_len(N_DRAWS_TEST)]
      if (d$class) o["rmse"] <- sqrt(mean((colMeans(x) - f)^2)); o["cover"] <- mean(f >= q[1, ] & f <= q[2, ]); o["score"] <- interval_score(q[1, ], q[2, ], f) }
    o }, c(0, 0, 0)))
  dr2 <- function(P, g, i) if (length(g)) { a <- aperm(P$draws[g, , i, drop = FALSE], c(1, 3, 2)); matrix(a, ncol = dim(a)[3]) }
  set.seed(1000 + set)
  runs <- list()
  for (C in CS) for (g in seq_len(GROUPS)) {
    gb <- sample(nrow(S$win), C); gs <- gb[seq_len(C / 2)]; gw <- sample(nrow(W$win), C / 2)
    A <- vapply(seq_len(K), function(k) { x <- rbind(S$win[gs, , k], W$win[gw, , k]); sd <- sqrt(pmax(colMeans(rbind(S$win2[gs, , k], W$win2[gw, , k])) - colMeans(x)^2, 1e-12)); z <- sweep(x, 2, sd, "/")
      two_start_parts(z[seq_len(C / 2), , drop = FALSE], z[-seq_len(C / 2), , drop = FALSE]) }, numeric(5))
    runs[[length(runs) + 1]] <- list(C = C, A = A, B = limitB(gb), Bhalf = limitB(gs), m_stump = metrics(C, gb, integer(0)), m_mixed = metrics(C, gs, gw))
  }
  out <- list(key = key, cell = cell, set = set, class = d$class, truth = truth, runs = runs, pool = c(nrow(S$win), nrow(W$win)), secs_per_iter = median(S$secs) / 4 / 16250, ref_noise = sqrt(mean(apply(rf, 2, var)) / nrow(rf)),
    ref_gap = root(mean((colMeans(rf[R$start == 1, ]) - colMeans(rf[R$start == 2, ]))^2) - mean(apply(rf[R$start == 1, ], 2, var)) / sum(R$start == 1) - mean(apply(rf[R$start == 2, ], 2, var)) / sum(R$start == 2)))
  saveRDS(out, file.path(args[2], paste0(key, ".rds"))); key
}
dir.create(args[2], showWarnings = FALSE, recursive = TRUE); RNGkind("L'Ecuyer-CMRG")
keys <- strsplit(args[6], ",")[[1]]; keys <- keys[!file.exists(file.path(args[2], paste0(keys, ".rds")))]
print(unlist(mclapply(keys, function(k) tryCatch(analyse(k), error = function(e) paste("FAILED", k, conditionMessage(e))), mc.cores = min(6L, WORKERS), mc.preschedule = FALSE)))
