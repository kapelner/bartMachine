#!/usr/bin/env Rscript
# How far apart are the two conjugate leaf priors of log-linear BART: the log-gamma prior that the engine uses, and Murray's (2021) even mixture of it with its
# mirror image? Without the package. For the prior of log f(x), the sum of m leaf values with the standard deviation sd, by numerical
# convolution: its skewness, its total variation distance from N(0, sd^2) and from the other prior, and its central 95% interval.
STEP <- 0.005
t <- seq(-40, 40, by = STEP)
leaf <- function(sd, m) {
  a <- uniroot(function(a) trigamma(a) - sd^2 / m, c(1e-4, 1e7), tol = 1e-13)$root
  exp(a * (t + digamma(a)) - exp(t + digamma(a)) - lgamma(a))
}
# the density of the sum of m independent values with the density p on the grid, by the Fourier transform
sum_of <- function(p, m) {
  n <- length(p); half <- (n - 1) / 2
  z <- Re(fft(fft(c(p[(half + 1) : n], p[1 : half]) * STEP)^m, inverse = TRUE)) / n / STEP
  pmax(c(z[(half + 2) : n], z[1 : (half + 1)]), 0)
}
tv <- function(p, q) 0.5 * sum(abs(p - q)) * STEP
limits <- function(p) { P <- cumsum(p) * STEP; t[c(which(P >= 0.025)[1], which(P >= 0.975)[1])] }
cat("| sd | trees | skewness, log-gamma | tv(log-gamma, mixture) | tv(log-gamma, normal) | tv(mixture, normal) | 95% log-gamma | 95% mixture |\n|---|---|---|---|---|---|---|---|\n")
for (sd in c(1, 3.5 / sqrt(2))) for (m in c(1, 5, 10, 50, 200)) {
  g <- leaf(sd, m)
  gamma <- sum_of(g, m); mixture <- sum_of((g + rev(g)) / 2, m); normal <- dnorm(t, 0, sd)
  cat(sprintf("| %.3f | %d | %.3f | %.4f | %.4f | %.4f | %.2f, %.2f | %.2f, %.2f |\n", sd, m, sum(gamma * t^3) * STEP / sd^3, tv(gamma, mixture), tv(gamma, normal),
    tv(mixture, normal), limits(gamma)[1], limits(gamma)[2], limits(mixture)[1], limits(mixture)[2]))
}
