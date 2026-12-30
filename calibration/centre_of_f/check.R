# Checks of the patch and of the two edits of stochtree: Rscript check.R LIB
LIB <- commandArgs(TRUE)[1]; source("calibration/centre_of_f/lib.R")
set.seed(1); x <- matrix(runif(300 * 5), ncol = 5); f <- exp(2 * x[, 1]) * (1 + x[, 2]); y <- f + rnorm(300); y[1:3] <- y[1:3] + 30; tr <- 1:200; xt <- x[201:300, ]
centres <- c(midrange = mean(range(y[tr])), mean = mean(y[tr]), median = median(y[tr])); print(centres)
# 1. k = 1e6: every leaf is 0, so the prediction is the centre
for (pkg in c("bm", "st")) for (c in if (pkg == "bm") names(centres) else c("midrange", "mean")) { d <- draws_of(x[tr, ], y[tr], xt, list(pkg = pkg, centre = c, k = 1e6, m = 20), 3); cat(pkg, c, range(d$f), "\n"); stopifnot(abs(range(d$f) - centres[[c]]) < 0.05) }
d <- draws_of(x[tr, ], y[tr], xt, list(pkg = "bart", centre = "mean", k = 1e6, m = 20), 3); stopifnot(abs(range(d$f) - centres[["mean"]]) < 0.05)
# 2. a symmetric response: the centres are as close as two seeds
z <- 5 * sin(3 * x[, 1]) + 3 * x[, 2] + rnorm(300); z[tr] <- z[tr] - mean(z[tr]); w <- mean(range(z[tr])); cat("centre of the symmetric response", w, "sd", sd(z), "\n")
rms <- function(a, b) sqrt(mean((rowMeans(a$f) - rowMeans(b$f))^2)); run <- function(o, s) draws_of(x[tr, ], z[tr], xt, o, s)
u <- sapply(1:20, function(s) { a <- run(list(), s); b <- run(list(centre = "mean"), s + 100); c <- run(list(), s + 200); s1 <- run(list(pkg = "st", centre = "mean"), s); s2 <- run(list(pkg = "st"), s + 100); s3 <- run(list(pkg = "st", centre = "mean"), s + 200)
  c(bm_seeds = rms(a, c), bm_centres = rms(a, b), st_seeds = rms(s1, s3), st_centres = rms(s1, s2), bm_st = rms(a, s1)) })
print(rbind(mean = rowMeans(u), se = apply(u, 1, sd) / sqrt(20)))
# 3. ranks: the cut rule of to_ranks agrees with x <= cut
q <- to_ranks(cbind(c(1, 5, 5, 9)), cbind(c(0, 1, 3, 5, 9, 10))); stopifnot(q$x == c(1, 2, 2, 3), q$x_test == c(1, 1, 2, 2, 3, 4))
cat("RESULT check ok\n")
