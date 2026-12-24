#!/usr/bin/env Rscript
# Quantile BART (bartMachine's quantile = p) against the default and the heteroskedastic model. Run from the repository:
#   R_LIBS=<private install> scripts/dev/compute_slot.sh --threads 4 Rscript calibration/quantile_bart/study.R forestfires|simulation <out.csv> [repeats]
# forestfires: datasets/r_forestfires.csv in the 10 folds, with the seeds and the sizes, of run_forestfires_hetero() in calibration/study_sampler.R as run locally
#   (calibration/sampler_additions/README.md: 50 trees, 250 burn-in iterations, 1000 draws, 2 chains), then repeats - 1 more partitions into folds. The interval of a
#   pair of quantile models is from the lower to the upper prediction (sorted where they cross). On y and on log(1 + y), whose interval ends go back by exp() - 1.
# simulation: y = 2 x1 + sin(2 pi x2) + (0.5 + x3) (E - 1), E ~ Exp(1), 5 predictors: the RMSE and the coverage of 95% credible intervals of the quantiles
suppressMessages(library(bartMachine))
args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])), "..", ".."))
repeats <- if (length(args) > 2) as.integer(args[3]) else 5L
fit <- function(X, y, seed, ...) bartMachine(X, y, num_trees = 50, num_burn_in = 250, num_samples = 1000, num_chains = 2, seed = seed, verbose = FALSE, ...)
rows <- list()
record <- function(...) rows[[length(rows) + 1]] <<- data.frame(..., stringsAsFactors = FALSE)

forestfires <- function() {
  d <- read.csv(file.path(root, "datasets", "r_forestfires.csv"))
  y <- d[[ncol(d)]]; X <- d[, -ncol(d), drop = FALSE]
  scales <- list(y = list(to = identity, from = identity), log1p = list(to = log1p, from = expm1))
  for (r in seq_len(repeats)) {
    set.seed(2360000L + r - 1L)
    fold <- sample(rep_len(1 : 10, nrow(X)))
    for (k in 1 : 10) {
      tr <- fold != k; te <- fold == k
      seed <- 2360000L + 100L * (r - 1L) + k
      for (scale in names(scales)) {
        to <- scales[[scale]]$to; from <- scales[[scale]]$from
        ends <- list()
        for (het in c(FALSE, TRUE)) {
          m <- fit(X[tr, ], to(y[tr]), seed, heteroskedastic = het)
          for (conf in c(0.9, 0.95)) ends[[paste(if (het) "heteroskedastic" else "default", conf)]] <- from(calc_prediction_intervals(m, X[te, ], conf))
        }
        for (prior_k in c(2, 5)) {  # 5 is the default of quantile models
          q <- sapply(c("0.025" = 0.025, "0.05" = 0.05, "0.95" = 0.95, "0.975" = 0.975), function(p) from(predict(fit(X[tr, ], to(y[tr]), seed, quantile = p, k = prior_k), X[te, ])))
          ends[[paste0("quantile pair, k = ", prior_k, " 0.9")]] <- q[, c("0.05", "0.95")]
          ends[[paste0("quantile pair, k = ", prior_k, " 0.95")]] <- q[, c("0.025", "0.975")]
        }
        for (name in names(ends)) {
          conf <- as.numeric(sub(".* ", "", name))
          lower <- pmin(ends[[name]][, 1], ends[[name]][, 2]); upper <- pmax(ends[[name]][, 1], ends[[name]][, 2])
          a <- 1 - conf; v <- y[te]
          record(repetition = r, fold = k, scale = scale, model = sub(" [0-9.]+$", "", name), conf = conf, crossed = mean(ends[[name]][, 1] > ends[[name]][, 2]),
            coverage = mean(lower <= v & v <= upper),
            # the areas are rounded to 0.01, and 48% are 0: an end above 0 by less than the rounding misses all zeros
            coverage_rounded = mean(round(lower, 2) <= v & v <= round(upper, 2)),
            below = mean(v < round(lower, 2)), above = mean(v > round(upper, 2)), width = mean(upper - lower), median_width = median(upper - lower),
            score = mean(upper - lower + 2 / a * (pmax(lower - v, 0) + pmax(v - upper, 0))))
        }
      }
    }
    message("repetition ", r, " done")
  }
}

simulation <- function() {
  draw <- function(n) { X <- as.data.frame(matrix(runif(5 * n), n)); list(X = X, y = 2 * X[[1]] + sin(2 * pi * X[[2]]) + (0.5 + X[[3]]) * (rexp(n) - 1)) }
  truth <- function(X, p) 2 * X[[1]] + sin(2 * pi * X[[2]]) + (0.5 + X[[3]]) * (-log(1 - p) - 1)
  for (n in c(500, 2000)) for (r in seq_len(repeats)) {
    set.seed(2370000L + r + n); d <- draw(n); new <- draw(1000)
    normal <- fit(d$X, d$y, r)
    s <- fit(d$X, d$y, r, heteroskedastic = TRUE)
    f <- predict(normal, new$X); f_s <- predict(s, new$X); sd_s <- bart_machine_get_sd_posterior(s, new$X)$sd_hat
    for (p in c(0.05, 0.25, 0.5, 0.75, 0.95)) for (k in c(2, 5)) {
      m <- fit(d$X, d$y, r, quantile = p, k = k)
      ci <- calc_credible_intervals(m, new$X); t <- truth(new$X, p); f_q <- predict(m, new$X); loss <- function(e) mean(ifelse(e < 0, p - 1, p) * e)
      record(n = n, replicate = r, quantile = p, k = k, rmse = sqrt(mean((f_q - t)^2)), rmse_default = sqrt(mean((f + qnorm(p) * sqrt(mean(get_sigsqs(normal))) - t)^2)),
        rmse_heteroskedastic = sqrt(mean((f_s + qnorm(p) * sd_s - t)^2)), ci_coverage = mean(ci[, 1] <= t & t <= ci[, 2]), ci_width = mean(ci[, 2] - ci[, 1]),
        share_below = mean(new$y <= f_q), check_loss = loss(new$y - f_q), check_loss_of_truth = loss(new$y - t))
    }
  }
}

switch(args[1], forestfires = forestfires(), simulation = simulation(), stop("forestfires or simulation"))
d <- do.call(rbind, rows)
write.csv(d, args[2], row.names = FALSE)
if (args[1] == "forestfires") {
  # means over the folds, with the standard error over them for the first partition, and over the partitions' means otherwise
  measures <- c("coverage", "coverage_rounded", "below", "above", "width", "median_width", "score", "crossed")
  show <- function(d) { a <- aggregate(d[measures], d[c("conf", "scale", "model")], mean); a$coverage_se <- aggregate(d["coverage"], d[c("conf", "scale", "model")], function(v) sd(v) / sqrt(length(v)))[[4]]; print(a, digits = 3) }
  cat("the partition of study_sampler.R\n"); show(d[d$repetition == 1, ])
  cat("all", repeats, "partitions\n"); show(aggregate(d[measures], d[c("repetition", "conf", "scale", "model")], mean))
} else {
  measures <- setdiff(names(d), c("n", "replicate", "quantile", "k"))
  print(aggregate(d[measures], d[c("k", "quantile", "n")], mean), digits = 3)
}
