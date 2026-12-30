# The stopping rules, as functions of the draws of a group of C chains. No BART here, so check_synthetic.R can test them.
CHECKPOINTS <- 250 * 2^(0:6)
ALPHA <- 0.05 / length(CHECKPOINTS)
# Two consecutive windows of iterations (from, to] at a checkpoint t
WINDOWS <- list(
  thirds  = function(t) rbind(c(t / 3, 2 * t / 3), c(2 * t / 3, t)),  # second and last third
  late    = function(t) rbind(c(t / 2, 3 * t / 4), c(3 * t / 4, t)),  # third and last quarter
  doubled = function(t) rbind(c(t / 4, t / 2), c(t / 2, t)))          # second quarter and second half: the drift over a doubling

# x: draws x quantities matrix of one chain, it: the iteration of each draw. The two window means and the second moment of the last window, per quantity.
window_moments <- function(x, it, w) {
  a <- it > w[1, 1] & it <= w[1, 2]; b <- it > w[2, 1] & it <= w[2, 2]
  cbind(first = colMeans(x[a, , drop = FALSE]), last = colMeans(x[b, , drop = FALSE]), second_moment = colMeans(x[b, , drop = FALSE]^2))
}
# m: quantities x 3 x chains (window_moments of C chains). The smallest delta (in posterior SDs, estimated from the pooled draws of the last window) at which each quantity
# passes both one-sided t-tests at level alpha: the group passes at delta if the largest value is below delta. Also its two parts, for the power.
smallest_delta <- function(m, alpha = ALPHA) {
  C <- dim(m)[3]
  d <- matrix(m[, "last", ] - m[, "first", ], ncol = C)
  last <- matrix(m[, "last", ], ncol = C); sq <- matrix(m[, "second_moment", ], ncol = C)
  centre <- rowMeans(last)
  sd_post <- sqrt(rowMeans(sq) - centre^2)
  se <- sqrt(rowSums((d - rowMeans(d))^2) / (C - 1) / C)
  cbind(delta = (abs(rowMeans(d)) + qt(1 - alpha, C - 1) * se) / sd_post, drift = rowMeans(d) / sd_post, sd_diff = se * sqrt(C) / sd_post)
}
