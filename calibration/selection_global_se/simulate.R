#!/usr/bin/env Rscript
# The error rate and the power of variants of the Global SE rule of var_selection_by_permute() on simulated inclusion proportions (no models).
# Usage: Rscript calibration/selection_global_se/simulate.R [simulations per cell = 2000] [cores = 6]
# Row 1 of a matrix is the observed proportions, the other B rows are those of permuted models. alpha = 0.05.
a <- commandArgs(TRUE); sims <- if (length(a)) as.integer(a[1]) else 2000L; cores <- if (length(a) > 1) as.integer(a[2]) else 6L
k_of <- function(B, alpha = 0.05) floor(alpha * (B + 1) + 1e-8)
kth <- function(v, k) if (k < 1) Inf else sort(v, decreasing = TRUE)[k]
row_max <- function(m) m[cbind(seq_len(nrow(m)), max.col(m, "first"))]
# the largest standardized proportion of every row, by the mean and sd of the other rows (of: which rows count as the others), with a floor for the sd
leave_one_out <- function(x, floor_at) {
  n <- nrow(x) - 1; total <- colSums(x); squares <- colSums(x^2)
  mean_other <- (rep(total, each = nrow(x)) - x) / n
  var_other <- pmax(0, (rep(squares, each = nrow(x)) - x^2 - n * mean_other^2) / (n - 1))
  sd_other <- pmax(sqrt(var_other), floor_at); z <- (x - mean_other) / sd_other
  z[sd_other < 1e-12] <- ifelse((x - mean_other)[sd_other < 1e-12] > 1e-12, Inf, -Inf); z
}
rules <- list(
  # selected predictors (logical) of a matrix
  local = function(x, k) x[1, ] > apply(x[-1, , drop = FALSE], 2, kth, k),
  global_max = function(x, k) x[1, ] > kth(row_max(x[-1, , drop = FALSE]), k),
  se_now = function(x, k) { null <- x[-1, , drop = FALSE]; m <- colMeans(null); s <- apply(null, 2, sd); ok <- s > 1e-12
    z <- sweep(sweep(null[, ok, drop = FALSE], 2, m[ok]), 2, s[ok], "/"); C <- max(0, kth(row_max(z), k)); ifelse(ok, (x[1, ] - m) / ifelse(ok, s, 1) > C, is.finite(C) & x[1, ] > m) },
  se_loo_nulls = function(x, k) { null <- x[-1, , drop = FALSE]; m <- colMeans(null); s <- apply(null, 2, sd)
    C <- max(0, kth(row_max(leave_one_out(null, 0)), k)); is.finite(C) & x[1, ] - m > C * s },
  se_exact = function(x, k) { z <- leave_one_out(x, 0); C <- kth(row_max(z)[-1], k); z[1, ] > C },
  exact_half_median = function(x, k) exact_with(x, k, 0.5 * median(apply(x, 2, sd))),
  exact_half_mean = function(x, k) exact_with(x, k, 0.5 * mean(apply(x, 2, sd))),
  exact_mean = function(x, k) exact_with(x, k, mean(apply(x, 2, sd))))
exact_with <- function(x, k, floor_at) { z <- leave_one_out(x, floor_at); z[1, ] > kth(row_max(z)[-1], k) }
# kinds of data; useful: the first 3 predictors, in the last kind 2 of them and a rare one
useful_of <- function(kind, p) if (kind == "most rare") c(1, 2, p) else 1:3
make <- function(kind, B, p, signal) {
  weights <- rep(1, p)
  if (kind == "half rare") weights[seq_len(p) > p / 2] <- 0.002 # predictors (dummies, say) that are almost never used
  if (kind == "most rare") weights[seq_len(p) > p / 5] <- 0.02
  useful <- useful_of(kind, p)
  if (kind == "normal") { x <- matrix(1 / p + rnorm((B + 1) * p, 0, 0.2 / p), B + 1); x[1, 1:3] <- x[1, 1:3] + signal * 0.2 / p; return(pmax(x, 0)) }
  # 2000 splits whose probabilities vary between models: they sum to 1, as real ones
  g <- matrix(rgamma((B + 1) * p, shape = 4 * rep(weights, each = B + 1)), B + 1)
  if (signal > 0) g[1, useful] <- g[1, useful] * (1 + signal / 3)
  g <- g / rowSums(g); t(apply(g, 1, function(q) rmultinom(1, 2000, q)[, 1])) / 2000
}
RNGkind("L'Ecuyer-CMRG")
for (signal in c(0, 4)) {
  cat(if (signal == 0) "\n== no useful predictor: how often a rule selects anything (the local rule: share of predictors selected)\n" else
    sprintf("\n== 3 useful predictors (signal %d): share of them found / how often any useless one is selected\n", signal))
  for (kind in c("normal", "sum to 1", "half rare", "most rare")) for (p in c(20, 100, 500)) for (B in c(19, 100, 500)) {
    n <- if (p * B > 1e5) sims / 4 else sims; set.seed(p + B)
    out <- parallel::mclapply(seq_len(n), function(s) { x <- make(kind, B, p, signal); vapply(rules, function(r) { v <- r(x, k_of(B))
      if (signal == 0) c(any(v), mean(v)) else c(mean(v[useful_of(kind, p)]), any(v[-useful_of(kind, p)])) }, c(0, 0)) }, mc.cores = cores)
    m <- 100 * Reduce(`+`, out) / n
    if (signal == 0) m[1, "local"] <- m[2, "local"]
    if (kind == "normal" && p == 20 && B == 19) cat(sprintf("%-25s%s\n", "", paste(sprintf("%17s", names(rules)), collapse = "")))
    cat(sprintf("%-10s p %3d B %3d   %s\n", kind, p, B, paste(if (signal == 0) sprintf("%17.1f", m[1, ]) else sprintf("%10.0f /%5.1f", m[1, ], m[2, ]), collapse = "")))
  }
}
