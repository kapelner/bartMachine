#!/usr/bin/env Rscript
# The results that the vignette's text quotes but no example prints. Usage: Rscript scripts/vignette/numbers_in_text.R [library]
a <- commandArgs(TRUE); if (length(a)) .libPaths(c(a[1], .libPaths()))
suppressPackageStartupMessages(library(bartMachine)); set_bart_machine_num_cores(4, verbose = FALSE)
data("automobile", package = "bartMachine"); d <- na.omit(automobile); y <- d$log_price; X <- d; X$log_price <- NULL
set.seed(1); cv <- bartMachineCV(X, y, seed = 1, verbose = FALSE)
cat("the cross-validated model: L1", cv$L1_err_train, "L2", cv$L2_err_train, "pseudo-R2", cv$PseudoRsq, "Shapiro p", shapiro.test(cv$residuals)$p.value, "\n")
for (v in list("width", "body_style", c("width", "curb_weight", "city_mpg", "length", "horsepower", "body_style", "engine_size", "highway_mpg", "peak_rpm", "normalized_losses"))) {
  set.seed(1); utils::capture.output(p <- cov_importance_test(cv, covariates = v, plot = FALSE)$pval); cat(length(v), v[1], "p", p, "\n") }
pd <- pd_plot(cv, j = "horsepower"); p <- exp(range(pd$bart_avg_predictions_by_quantile)); cat("horsepower PDP in dollars", p, "\n")
f <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
set.seed(12); Xf <- data.frame(matrix(runif(5000), ncol = 10)); yf <- f(Xf) + rnorm(500)
m <- bartMachine(Xf, yf, num_chains = 4, dispersed_starts = TRUE, seed = 1, verbose = FALSE)
m4 <- m; set.seed(13); Xt <- data.frame(matrix(runif(2000), ncol = 10)); yt <- f(Xt) + rnorm(200)
ci <- calc_credible_intervals(m, Xt); pr <- calc_prediction_intervals(m, Xt); inside <- function(i, v) 100 * mean(i[, 1] <= v & v <= i[, 2])
cat("intervals figure: f", inside(ci, f(Xt)), "width", mean(ci[, 2] - ci[, 1]), "y", inside(pr, yt), "width", mean(pr[, 2] - pr[, 1]), "\n")
s <- cv$cv_stats[1, ]; set.seed(1)
k <- k_fold_cv(X, y, k_folds = 10, k = s[["k"]], nu = s[["nu"]], q = s[["q"]], num_trees = s[["num_trees"]], seed = 1)
cat("its 10-fold errors:", s[["num_trees"]], "trees, L1", k$L1_err, "L2", k$L2_err, "pseudo-R2", k$PseudoRsq, "\n")
for (n in c(250, 1000)) for (chains in c(1, 4)) {
  r <- rowMeans(vapply(1:40, function(s) { set.seed(s)
    Xs <- data.frame(matrix(runif((n + 500) * 10), ncol = 10)); fs <- f(Xs); ys <- fs + rnorm(n + 500); tr <- seq_len(n)
    m <- bartMachine(Xs[tr, ], ys[tr], num_chains = chains, seed = s, verbose = FALSE, run_in_sample = FALSE)
    ci <- calc_credible_intervals(m, Xs[-tr, ]); pr <- calc_prediction_intervals(m, Xs[-tr, ])
    c(mean(ci[, 1] <= fs[-tr] & fs[-tr] <= ci[, 2]), mean(pr[, 1] <= ys[-tr] & ys[-tr] <= pr[, 2])) }, c(0, 0)))
  cat("n", n, "chains", chains, "coverage of f", r[1], "of y", r[2], "\n") }
gen <- function(n) { X <- data.frame(matrix(exp(2 * rnorm(n * 3)), ncol = 3)); list(X = X, y = X$X1 + X$X2 + rnorm(n)) }
h <- vapply(1:20, function(s) { set.seed(s); tr <- gen(300); te <- gen(1000)
  e <- lapply(list(NULL, 100), function(k) predict(bartMachine(tr$X, tr$y, num_cuts = k, seed = s, verbose = FALSE), te$X) - te$y)
  c(vapply(e, function(e) sqrt(mean(e^2)), 0), vapply(e, function(e) median(abs(e)), 0)) }, numeric(4))
cat("heavy tails: grid better in", sum(h[2, ] < h[1, ]), "of 20; mean RMSE ratio", mean(h[2, ]) / mean(h[1, ]), "median absolute error ratio", mean(h[4, ]) / mean(h[3, ]), "\n")
t <- tempfile(); set.seed(12); b <- bartMachine(Xf, yf, seed = 1, verbose = FALSE); saveRDS(b, t); cat("saved model", file.size(t) / 1e6, "MB\n")
