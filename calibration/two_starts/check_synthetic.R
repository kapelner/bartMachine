#!/usr/bin/env Rscript
# The rules on synthetic chains whose bias is known. Usage: check_synthetic.R [replicates]. Writes results/synthetic_*.csv next to it if WRITE is set to a folder
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))); source(file.path(here, "rules.R"))
R <- as.integer(c(commandArgs(TRUE), 4000)[1]); library(parallel); RNGkind("L'Ecuyer-CMRG"); set.seed(20261230); WORKERS <- min(6L, as.integer(Sys.getenv("BARTMACHINE_THREADS", "4")))
par_rows <- function(g, f) cbind(g, do.call(rbind, mclapply(seq_len(nrow(g)), function(i) f(g[i, ]), mc.cores = WORKERS)))
 n <- 100; out <- Sys.getenv("WRITE", "")
DELTA <- 0.25
# noise of a chain's window mean: SD `s` per row on average, k directions with falling variances
simA <- function(C, s, k, gap, dir, same = 0) {
  v <- if (k == 1) 1 else 0.8^(0:(k - 1)); L <- qr.Q(qr(matrix(rnorm(n * k), n))) * sqrt(n); L <- t(t(L) * sqrt(v / sum(v))) * s
  g <- if (dir == "top") L[, 1] / sqrt(mean(L[, 1]^2)) else { u <- rnorm(n); u / sqrt(mean(u^2)) }
  z <- function() matrix(rnorm(C / 2 * k), C / 2) %*% t(L)
  p <- two_start_parts(sweep(z(), 2, gap * g + same, "+"), z() + same)
  vapply(LIMITS, function(l) two_start_limit(p, DELTA, l), NA)
}
grid <- expand.grid(C = c(4, 8, 16), s = c(0.1, 0.3, 0.6), k = c(1, 5, 30), case = c("gap = delta, noisiest direction", "gap = delta, random direction", "gap = 1.5 delta", "no gap", "same side: no gap, bias 1", "never meet: gap 1"), stringsAsFactors = FALSE)
a <- par_rows(grid, function(g) { case <- g$case; gap <- if (grepl("^gap = delta", case)) DELTA else if (grepl("1.5", case)) 1.5 * DELTA else if (grepl("never", case)) 1 else 0
  rowMeans(replicate(R, simA(g$C, g$s, g$k, gap, if (grepl("random", case)) "random" else "top", if (grepl("same", case)) 1 else 0))) })
cat("Rule A: share that passes one look at delta = 0.25 (nominal at most", round(ALPHA, 4), "for a gap of delta)\n")
print(aggregate(cbind(t_top, t_top_corrected, score) ~ C + case, a, max), digits = 2)
cat("no gap, by noise\n"); print(a[a$case == "no gap", ], digits = 2, row.names = FALSE)
if (out != "") write.csv(a, file.path(out, "synthetic_A.csv"), row.names = FALSE)

# Rule B: chains with AR(1) noise (posterior SD 1, correlation time 100 or 1,000 iterations) around a mean that decays; the distance left at `last` is known
curves <- list(exp = function(t, T) exp(-(t - T) / (T / 4)), power = function(t, T) (t / T)^-0.5, `two phases` = function(t, T) 0.5 * exp(-(t - T) / (T / 8)) * 0.02 + exp(-(t - T) / (3 * T)), flat = function(t, T) 0 * t)
simB <- function(C, T, tc, curve, dist) {
  bl <- T / 10; rho <- exp(-10 / tc); e <- matrix(rnorm(bl * C), bl); e[-1, ] <- e[-1, ] * sqrt(1 - rho^2); y <- apply(e, 2, function(v) stats::filter(v, rho, "recursive"))
  y <- y + dist * curves[[curve]](seq_len(bl) * 10 - 5, T); b <- make_bins(T); yb <- bin_chains(y, b)
  vapply(MODELS, function(m) decay_limit(yb, 1, b, T, m)["limit"] <= DELTA, NA)
}
RB <- max(50, R %/% 10)
gridB <- expand.grid(C = c(4, 8, 16), T = 4000, tc = c(100, 1000), curve = names(curves), dist = c(0, 0.25, 0.375, 1), stringsAsFactors = FALSE); gridB <- gridB[(gridB$curve == "flat") == (gridB$dist == 0), ]
b <- par_rows(gridB, function(g) rowMeans(replicate(RB, simB(g$C, g$T, g$tc, g$curve, g$dist))))
cat("Rule B: share that passes one look at delta = 0.25\n"); print(b, digits = 2, row.names = FALSE)
if (out != "") write.csv(b, file.path(out, "synthetic_B.csv"), row.names = FALSE)
