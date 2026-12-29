# The calibration component of bart_machine_update(), sourced by run_study.R, whose globals (record, reps) it uses, with fit_bm(), timed(), N_TEST and
# bm_regression_metrics() of study_sampler.R and suffixed() of competitors.R.
#   sim-update   is a model that takes in its data in chunks as accurate as one fitted to all of them at once? On the same data, so paired by replicate:
#     friedman-iid      n = 1000, 10 predictors, all rows independent draws of one process (no drift); the full fit, and 5 and 20 chunks
#     few-of-200-drift  n = 1000, f = 4 x1 x2 + 2 cos(2 pi x3) of 200 predictors; the full fit, and 5 chunks in the order of x1. Before the repair of the update the error of
#                       f was 1.3 to 1.6 times the full fit's here (calibration/model_update/drift/); analyze_study.R fails if that comes back. 50 trees, the package's default, not
#                       the 200 of this study: with 200 the old update lost only 2% on average (12 replicates), which no gate would catch
#     classes-iid       n = 1000, two classes, probit of Friedman's function, all rows independent draws of one process; the full fit, and 5 chunks
#     stream-iid        Friedman, iid rows: a first fit to 500 rows, then updates with 100 each up to 2,000 (_online15), against the full fit to the 2,000 (calibration/model_update/stream.R
#                       has more processes and batches)
# Metrics carry the fit as a suffix (_full, _chunks5, _chunks20, _online15); ratio_<error>_<fit> is the error divided by the full fit's of the same replicate. An update has its default
# burn-in. The coverage of the credible intervals of f falls by about 0.014 with 20 chunks, as it does in a fit from scratch with as many iterations (calibration/model_update/).
UPDATE_COMPONENTS <- "sim-update"

# the first chunk fitted from scratch, then an update for each other one
fit_in_chunks <- function(X, y, chunks, first) {
  m <- first(X[chunks[[1]], ], y[chunks[[1]]])
  for (i in seq_along(chunks)[-1]) m <- bart_machine_update(m, X[chunks[[i]], ], y[chunks[[i]]], seed = m$seed + 1000L, verbose = FALSE)
  m
}

run_update <- function() {
  friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
  few <- function(X) 4 * X[, 1] * X[, 2] + 2 * cos(2 * pi * X[, 3])
  settings <- list("friedman-iid" = list(p = 10L, f = friedman, chunks = c(5, 20)), "few-of-200-drift" = list(p = 200L, f = few, chunks = 5, drift = TRUE, trees = 50),
    "classes-iid" = list(p = 10L, f = function(X) (friedman(X) - 14) / 5, chunks = 5, classes = TRUE),
    "stream-iid" = list(p = 10L, f = friedman, n = 2000L, start = 500, batch = 100))
  for (setting in names(settings)) for (r in seq_len(reps)) {
    s <- settings[[setting]]; classes <- isTRUE(s$classes); n <- if (is.null(s$n)) 1000L else s$n
    seed <- 2400000L + 1000L * match(setting, names(settings)) + r
    set.seed(seed)
    X <- as.data.frame(matrix(runif((n + N_TEST) * s$p), ncol = s$p)); names(X) <- paste0("X", seq_len(s$p))
    f <- s$f(as.matrix(X))
    y <- if (classes) factor(ifelse(runif(n + N_TEST) < pnorm(f), "yes", "no"), levels = c("yes", "no")) else f + rnorm(n + N_TEST)
    tr <- seq_len(n); te <- n + seq_len(N_TEST)
    measure <- function(fit) {
      out <- if (classes) {
        p_hat <- predict(fit$value, X[te, ], type = "prob", verbose = FALSE); yes <- y[te] == "yes"
        list(log_loss = -mean(log(ifelse(yes, p_hat, 1 - p_hat))), brier = mean((p_hat - yes)^2), rmse_p = sqrt(mean((p_hat - pnorm(f[te]))^2)))
      } else {
        c(bm_regression_metrics(fit$value, X[te, ], f[te], y[te]), rmse_y = sqrt(mean((predict(fit$value, X[te, ], verbose = FALSE) - y[te])^2)))
      }
      c(out, seconds = fit$seconds, cpu = fit$cpu)
    }
    fit <- function(X, y) bartMachine(X, y, num_trees = if (is.null(s$trees)) NUM_TREES else s$trees, num_burn_in = BURN_IN, num_samples = ITER, num_chains = NUM_CHAINS, seed = seed, verbose = FALSE)
    full <- measure(timed(fit(X[tr, ], y[tr])))
    metrics <- suffixed(full, "full")
    order <- if (isTRUE(s$drift)) order(X$X1[tr]) else tr
    in_chunks <- if (is.null(s$batch)) setNames(lapply(s$chunks, function(K) split(order, ceiling(tr * K / n))), paste0("chunks", s$chunks)) else
      list(online15 = split(order, pmax(0, ceiling((tr - s$start) / s$batch))))
    for (name in names(in_chunks)) {
      updated <- measure(timed(fit_in_chunks(X, y, in_chunks[[name]], fit)))
      errors <- intersect(c("rmse_f", "rmse_y", "log_loss", "brier", "rmse_p"), names(full))
      ratios <- setNames(lapply(errors, function(e) updated[[e]] / full[[e]]), paste0("ratio_", errors))
      metrics <- c(metrics, suffixed(c(updated, ratios), name))
    }
    record(setting, n, r, metrics)
  }
}
