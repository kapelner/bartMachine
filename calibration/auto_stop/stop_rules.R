# The two pooled rules. No BART here, so check_synthetic.R can test them. Everything is in units of var(y): a squared difference of mean predictions, averaged over rows, / var(y).
CHECKPOINTS <- 250 * 2^(0:6); LOOKS <- length(CHECKPOINTS); ALPHA <- 0.05 / LOOKS
WINDOWS <- list(thirds = function(t) rbind(c(t / 3, 2 * t / 3), c(2 * t / 3, t)), doubled = function(t) rbind(c(t / 4, t / 2), c(t / 2, t)))

# Rule 1. d: rows x chains, the difference of the two window means of each chain. All that is needed is the chains x chains matrix of products.
drift_parts <- function(d, var_y) {
  C <- ncol(d); G <- crossprod(d) / nrow(d) / var_y
  mean_sq <- sum(G) / C^2                      # mean over rows of (average of the chains)^2
  R <- G - outer(rowMeans(G), rep(1, C)) - outer(rep(1, C), colMeans(G)) + mean(G)
  noise <- sum(diag(R)) / (C - 1) / C          # mean over rows of s_i^2 / C
  df <- (sum(diag(R)))^2 / sum(R^2)            # effective number of independent directions of the noise (Satterthwaite), never above C - 1: too small rather than too large
  loo <- (sum(G) - 2 * rowSums(G) + diag(G)) ; tr <- sum(diag(G)) - diag(G); K <- C - 1
  loo_drift <- (loo - tr) / (K * (K - 1))      # the drift without each chain: the average product of two different chains
  drift <- mean_sq - noise
  along <- if (mean_sq > 0) var(rowMeans(G)) / mean_sq / C else 0           # the variance of the average, in the direction of the average
  top <- max(eigen(R, symmetric = TRUE, only.values = TRUE)$values) / (C - 1) / C   # and in the direction in which it is largest
  c(drift = drift, mean_sq = mean_sq, noise = noise, df = df, along = along, top = top, jack_se = sqrt((C - 1) / C * sum((loo_drift - mean(loo_drift))^2)))
}
# Does the upper confidence limit of the drift lie at or below tol? p: one row of drift_parts per case
passes <- function(p, C, tol, alpha = ALPHA, limit) {
  if (limit == "jackknife") return(p[, "drift"] + qt(1 - alpha, C - 1) * p[, "jack_se"] <= tol)
  # t-limits for the length of a vector: length of the average + t x its standard error, in one direction. Exact with one direction of noise
  if (limit == "t_along") return(sqrt(p[, "mean_sq"]) + qt(1 - alpha, C - 1) * sqrt(p[, "along"]) <= sqrt(tol))
  if (limit == "t_top") return(sqrt(p[, "mean_sq"]) + qt(1 - alpha, C - 1) * sqrt(p[, "top"]) <= sqrt(tol))
  if (limit == "t_top_corrected") return(sqrt(pmax(p[, "drift"], 0)) + qt(1 - alpha, C - 1) * sqrt(p[, "top"]) <= sqrt(tol))   # the length corrected for noise
  # (F1, F: these invert a test of drift / noise and then multiply by the ESTIMATED noise, so they are not exact even with one direction)
  # mean_sq is about (noise / df) x a noncentral chi-square with df degrees of freedom, so mean_sq / noise is about a noncentral F: the limit is at most tol if so small a value has a probability of at most alpha when the true drift is tol
  df <- if (limit == "F1") rep(1, nrow(p)) else p[, "df"]
  # above a noncentrality of 5,000 pf() is slow and unsafe: there the root is about normal
  ncp <- df * tol / p[, "noise"]; f <- p[, "mean_sq"] / p[, "noise"]
  ifelse(ncp > 5000, sqrt(f * df) + qt(1 - alpha, C - 1) <= sqrt(ncp), suppressWarnings(pf(f, df, df * (C - 1), pmin(ncp, 5000))) <= alpha)
}
upper_limit <- function(p, C, limit, alpha = ALPHA) apply(p, 1, function(q) { q <- rbind(q); g <- function(l) passes(q, C, exp(l), alpha, limit)   # by bisection
  lo <- log(q[, "noise"]) - 20; hi <- log(q[, "noise"] + q[, "mean_sq"]) + 10; if (g(lo)) return(0); for (i in 1:40) { m <- (lo + hi) / 2; if (g(m)) hi <- m else lo <- m }; exp(hi) })

# Rule 2. m: rows x chains, the mean of each chain's draws so far
gap <- function(m, var_y) mean((rowSums(m^2) - ncol(m) * rowMeans(m)^2) / (ncol(m) - 1)) / ncol(m) / var_y
