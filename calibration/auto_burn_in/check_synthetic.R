#!/usr/bin/env Rscript
# The rule on chains whose drift is known: AR(1) with SD 1 and autocorrelation rho, plus a drift. Fast, needs no slot. Output: results/synthetic.csv
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "rules.R")); set.seed(1)
N <- 1000; it <- seq_len(N)
ar1 <- function(k, rho) { e <- matrix(rnorm(N * k), N); e[1, ] <- e[1, ] / sqrt(1 - rho^2); matrix(stats::filter(e * sqrt(1 - rho^2), rho, "recursive"), N) }
one <- function(C, Q, rho, shape, drift, w, same) {   # every quantity has expected window difference `drift` (or only the first, others 0)
  s <- if (shape == "decay") exp(-it / 300) else rep(0, N)
  a <- it > w[1, 1] & it <= w[1, 2]; b <- it > w[2, 1] & it <= w[2, 2]
  if (shape == "decay") s <- s * drift / (mean(s[b]) - mean(s[a]))
  if (shape == "step") s <- drift * (it > w[2, 1])
  m <- array(NA, c(Q, 3, C), list(NULL, c("first", "last", "second_moment"), NULL))
  for (c in seq_len(C)) { x <- ar1(Q, rho); if (same) x <- x + s else x[, 1] <- x[, 1] + s; m[, , c] <- window_moments(x, it, w) }
  max(smallest_delta(m)[, "delta"])
}
grid <- expand.grid(C = c(4, 8, 16), Q = c(1, 20), rho = c(0, 0.9), delta = c(0.25, 0.5), true = c(0, 1, 1.5), shape = c("step", "decay"), window = names(WINDOWS), stringsAsFactors = FALSE)
grid <- subset(grid, !(shape == "decay" & true == 0) & !(Q == 20 & (window != "thirds" | shape == "step")) & !(window != "thirds" & C != 8))
R <- 4000
grid$pass <- unlist(parallel::mclapply(seq_len(nrow(grid)), function(i) { g <- grid[i, ]; set.seed(i)
  mean(replicate(if (g$Q == 1) R else 1000, one(g$C, g$Q, g$rho, g$shape, g$true * g$delta, WINDOWS[[g$window]](N), FALSE)) < g$delta) }, mc.cores = 2))
grid$reps <- ifelse(grid$Q == 1, R, 1000); grid$se <- sqrt(grid$pass * (1 - grid$pass) / grid$reps)
write.csv(grid, file.path(here, "results", "synthetic.csv"), row.names = FALSE)
cat("nominal level per look", ALPHA, "\n"); print(subset(grid, true >= 1)[order(-subset(grid, true >= 1)$pass), ][1:12, ]); print(subset(grid, true == 0))
