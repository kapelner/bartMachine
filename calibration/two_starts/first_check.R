#!/usr/bin/env Rscript
# Do two starts approach the long-run mean from opposite sides? Usage: first_check.R <units dir> <out.csv prefix> <cell_set,cell_set,...>
args <- commandArgs(TRUE); here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "load.R"))
ALT <- c("warm5", "warm15", "warm60", "prior"); rows <- list(); refs <- list()
for (key in strsplit(args[3], ",")[[1]]) {
  cell <- sub("_[0-9]+$", "", key); D <- load_set(args[1], cell, as.integer(sub(".*_", "", key)), c("stump", ALT)); R <- D$ref; sc <- function(x) sweep(x, 2, R$sd, "/")
  rf <- sc(R$f); r1 <- rf[R$half == 0, ]; r2 <- rf[R$half == 1, ]; se_ref <- sqrt(mean(apply(rf, 2, var)) / nrow(rf)); st <- R$start
  drift <- rf - sc(R$early); two <- length(unique(st)) > 1
  sdiff <- function(m) (mean(m[st == 1]) - mean(m[st == 2]))
  refs[[key]] <- data.frame(data = key, ref_noise_rms = se_ref, ref_starts_gap = if (two) root(mean((colMeans(rf[st == 1, ]) - colMeans(rf[st == 2, ]))^2) - mean(apply(rf[st == 1, ], 2, var)) / sum(st == 1) - mean(apply(rf[st == 2, ], 2, var)) / sum(st == 2)) else NA,
    ref_halfdrift = root(mean(colMeans(drift)^2) - mean(apply(drift, 2, var)) / nrow(drift)), leaves = mean(R$leaves), leaves_sd = R$leaves_sd, sigsq = if (is.null(R$sigsq)) NA else mean(R$sigsq), sigsq_sd = if (is.null(R$sigsq)) NA else R$sigsq_sd)
  sums <- function(S, W, ra, rb) { ss <- cross_bias(S, S, ra, rb, TRUE); ww <- cross_bias(W, W, ra, rb, TRUE); sw <- cross_bias(S, W, ra, rb, FALSE); c(ss, ww, sw) }
  derive <- function(v) { gap <- v[1] + v[2] - 2 * v[3]; pool <- (v[1] + v[2] + 2 * v[3]) / 4
    c(rms_stump = root(v[1]), rms_other = root(v[2]), projection = v[3] / v[1], cosine = v[3] / sqrt(max(v[1], 1e-9) * max(v[2], 1e-9)), gap = root(gap), pooled_bias = root(pool), excess = pool - gap, pooled_to_gap = root(pool) / root(gap)) }
  for (k in seq_along(CHECKPOINTS)) for (a in intersect(ALT, names(D$pools))) {
    S <- sc(D$pools$stump$win[, , k]); W <- sc(D$pools[[a]]$win[, , k]); est <- derive(sums(S, W, r1, r2))
    jack <- function(M, f) { g <- rep_len(1:8, nrow(M)); v <- vapply(1:8, function(i) derive(f(M[g != i, , drop = FALSE])), est); 7 / 8 * rowSums((v - rowMeans(v))^2) }
    se <- sqrt(jack(S, function(s) sums(s, W, r1, r2)) + jack(W, function(w) sums(S, w, r1, r2)) + jack(r1, function(r) sums(S, W, r, r2)) + jack(r2, function(r) sums(S, W, r1, r)))
    b <- which(seq_len(1624) * 10 > CHECKPOINTS[k] / 2 & seq_len(1624) * 10 <= CHECKPOINTS[k])
    z <- function(s, n) if (is.null(R[[n]])) NA else (mean(D$pools[[s]][[n]][b, ]) - mean(R[[n]])) / R[[paste0(n, "_sd")]]
    zse <- function(s, n) if (is.null(R[[n]])) NA else sqrt(var(colMeans(D$pools[[s]][[n]][b, ])) / ncol(D$pools[[s]][[n]]) + var(R[[n]]) / length(R[[n]])) / R[[paste0(n, "_sd")]]
    rows[[length(rows) + 1]] <- data.frame(data = key, start = a, checkpoint = CHECKPOINTS[k], t(est), proj_se = se[["projection"]], cos_se = se[["cosine"]], pooled_se = se[["pooled_bias"]], gap_se = se[["gap"]],
      leaves_stump = z("stump", "leaves"), leaves_other = z(a, "leaves"), leaves_se = zse(a, "leaves"), sigsq_stump = z("stump", "sigsq"), sigsq_other = z(a, "sigsq"), sigsq_se = zse(a, "sigsq"))
  }
}
x <- do.call(rbind, rows); write.csv(x, paste0(args[2], ".csv"), row.names = FALSE); write.csv(do.call(rbind, refs), paste0(args[2], "_refs.csv"), row.names = FALSE)
options(width = 250); print(do.call(rbind, refs), digits = 3, row.names = FALSE); num <- vapply(x, is.numeric, NA); x[num] <- lapply(x[num], round, 2); print(x[, setdiff(names(x), c("excess"))], row.names = FALSE)
