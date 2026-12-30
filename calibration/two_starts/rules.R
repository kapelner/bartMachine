# The two rules. No BART here, so check_synthetic.R can test them. All distances are in posterior SDs.
LOOKS <- 7L; ALPHA <- 0.05 / LOOKS

# Rule A. z1, z2: chains x rows, each chain's mean over the last window (second half of the iterations so far) / posterior SD of the row; the two groups of chains.
two_start_parts <- function(z1, z2) {
  m1 <- nrow(z1); m2 <- nrow(z2); n <- ncol(z1); g <- colMeans(z1) - colMeans(z2)
  E <- rbind(sweep(z1, 2, colMeans(z1)) / sqrt(m1 * (m1 - 1)), sweep(z2, 2, colMeans(z2)) / sqrt(m2 * (m2 - 1)))   # E'E / n = estimated covariance V of g / n
  G <- tcrossprod(E) / n
  c(mean_sq = mean(g^2), noise = sum(diag(G)), top = max(eigen(G, symmetric = TRUE, only.values = TRUE)$values), frob = sum(G^2), df = m1 + m2 - 2)
}
# t_top: length of the average + t x its SE in the noisiest direction (as in ../auto_stop). t_top_corrected: the noise subtracted from the length first.
# score: noise-corrected mean square against delta^2, with the SD that it has when the true gap IS delta, along the noisiest direction (so a gap that is small by chance does not also get a small SE)
two_start_limit <- function(p, delta, limit, alpha = ALPHA) {
  q <- qt(1 - alpha, p["df"]); d <- p["mean_sq"] - p["noise"]
  unname(switch(limit, t_top = sqrt(p["mean_sq"]) + q * sqrt(p["top"]) <= delta, t_top_corrected = sqrt(max(d, 0)) + q * sqrt(p["top"]) <= delta,
    score = d + q * sqrt(2 * p["frob"] + 4 * delta^2 * p["top"]) <= delta^2))
}
LIMITS <- c("t_top", "t_top_corrected", "score")

# Rule B. y: blocks x chains, one summary averaged over blocks of `block` iterations from the start of the chain; sd: its posterior SD. Fits level + decay to the mean over chains on 12 bins, equally spaced in log(iteration).
MODELS <- c("exp1", "exp1_half", "exp2", "power")   # exp1_half: time scales of at most half the iterations so far. Added after the synthetic check, before any BART chain was looked at:
# with time scales up to 4 times the iterations the level is hardly identified, and the rule rarely passes even when nothing drifts
decay_design <- function(at, last, model) {          # the list of designs (columns: level, decay terms) and the decay terms at the last iteration
  taus <- last * exp(seq(log(0.03), log(4), length.out = 14)); one <- function(tau) exp(-at / tau); end <- function(tau) exp(-last / tau)
  if (model == "exp1") lapply(taus, function(a) list(X = cbind(1, one(a)), end = end(a)))
  else if (model == "exp1_half") lapply(taus[taus <= last / 2], function(a) list(X = cbind(1, one(a)), end = end(a)))
  else if (model == "power") lapply(c(0.15, 0.25, 0.35, 0.5, 0.7, 1, 1.4, 2, 3), function(p) list(X = cbind(1, (at / last)^-p), end = 1))
  else { k <- combn(14, 2); k <- k[, k[2, ] - k[1, ] >= 3]; lapply(seq_len(ncol(k)), function(j) list(X = cbind(1, one(taus[k[1, j]]), one(taus[k[2, j]])), end = end(taus[k[, j]]))) }
}
remaining <- function(Y, bins, last, model) {        # Y: bins x replicates. The fitted mean at the last iteration minus the fitted level
  w <- sqrt(sqrt(bins$size / max(bins$size))); best <- rep(Inf, ncol(Y)); out <- numeric(ncol(Y))
  for (D in decay_design(bins$at, last, model)) { X <- D$X * w; qrX <- qr(X, tol = 1e-10); if (qrX$rank < ncol(X)) next
    b <- qr.coef(qrX, Y * w); rss <- colSums((Y * w - X %*% b)^2); k <- rss < best; best[k] <- rss[k]; out[k] <- colSums(b[-1, , drop = FALSE] * D$end)[k] }
  out
}
make_bins <- function(last, block = 10, num = 12) { end <- seq_len(last %/% block) * block; first <- max(40, last / 16); keep <- which(end - block / 2 > first)
  id <- cut(log(end[keep] - block / 2), seq(log(first), log(last), length.out = num + 1)); id <- as.integer(factor(id)); list(keep = keep, id = id, size = tabulate(id), at = as.numeric(tapply(end[keep] - block / 2, id, mean))) }
bin_chains <- function(y, bins) rowsum(y[bins$keep, , drop = FALSE], bins$id) / bins$size
# yb: bins x chains. Estimated distance and its upper limit: t x the bootstrap SE over chains
decay_limit <- function(yb, sd, bins, last, model, B = 200, alpha = ALPHA) {
  C <- ncol(yb); W <- cbind(1 / C, rmultinom(B, C, rep(1, C)) / C); r <- remaining(yb %*% W, bins, last, model) / sd
  c(est = r[1], limit = abs(r[1]) + qt(1 - alpha, C - 1) * sqrt(mean((r[-1] - r[1])^2) * C / (C - 1)))
}
