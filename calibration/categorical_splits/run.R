#!/usr/bin/env Rscript
# Would splits on subsets of a factor's levels (as in flexBART, Deshpande 2025) beat splits on its dummies? RMSE of the posterior mean (of f in simulations, of y for real data) and time of
#   dummies: bartMachine as it is; factor_orders = K: every factor as K numeric columns, each with its levels in a random order, so that a cut sends two random subsets of levels to the two sides;
#   by mean: the levels in the order of their mean responses (a prior that looks at the response); flexBART; and bartMachine without the factors' identity (codes in alphabetical order).
# The columns of a factor together have the prior weight of one numeric predictor, as dummies do by default. Usage: Rscript run.R <library> <out.csv> [reps = 5]
args <- commandArgs(trailingOnly = TRUE); library(bartMachine, lib.loc = c(args[1], .libPaths())); REPS <- if (length(args) > 2) as.integer(args[3]) else 5L
set_bart_machine_num_cores(4)
sim <- function(n, levels, kind) { force(n); force(levels); force(kind); function() {
  N <- n + 2000; X <- data.frame(g = factor(sample(sprintf("l%03d", 1:levels), N, TRUE), sprintf("l%03d", 1:levels)), h = factor(sample(letters[1:5], N, TRUE)), x1 = runif(N), x2 = runif(N), x3 = runif(N))
  effect <- if (kind == "groups") sample(c(-2, 0, 2), levels, TRUE) else rnorm(levels, sd = 1.5)
  slope <- sample(c(-3, 3), levels, TRUE); g <- as.integer(X$g)
  f <- switch(kind, groups = effect[g] + 3 * X$x1, random = effect[g] + 3 * X$x1, interaction = slope[g] * X$x1 + 2 * (X$h %in% c("a", "c")), none = 4 * X$x1 + 2 * sin(6 * X$x2))
  list(X = X, y = f + rnorm(N), f = f, train = 1:n)
} }
real <- function(name, response = "y") function() { d <- read.csv(file.path("datasets", paste0(name, ".csv")), stringsAsFactors = TRUE); if (!response %in% names(d)) names(d)[ncol(d)] <- response
  d <- d[stats::complete.cases(d), ]; n <- nrow(d); tr <- sample(n, round(0.8 * n)); list(X = d[setdiff(names(d), response)], y = d[[response]], f = d[[response]], train = tr) }
problems <- list(cpu = real("r_cpu"), automobile = real("r_automobile"))
for (kind in c("groups", "random", "interaction", "none")) for (levels in c(10, 50, 200)) for (n in c(500, 5000)) if (!(levels == 200 && n == 500)) problems[[paste(kind, levels, n, sep = "_")]] <- sim(n, levels, kind)
encode <- function(X, train, y, how, K) {
  out <- list(); w <- c()
  for (j in names(X)) { x <- X[[j]]
    if (!is.factor(x)) { out[[j]] <- x; w <- c(w, 1); next }
    L <- levels(x); orders <- switch(how, random = replicate(K, sample(length(L)), simplify = FALSE), name = list(seq_along(L)),
      mean = { m <- tapply(y, x[train], mean); m[is.na(m)] <- mean(y); list(rank(m, ties.method = "first")) })
    for (k in seq_along(orders)) { out[[paste0(j, "_", k)]] <- as.numeric(orders[[k]])[as.integer(x)]; w <- c(w, 1 / length(orders)) } }
  list(X = as.data.frame(out), w = w)
}
for (name in names(problems)) for (rep in seq_len(REPS)) {
  set.seed(100 * rep); d <- problems[[name]](); tr <- d$train; y <- d$y[tr]; te <- setdiff(seq_len(nrow(d$X)), tr)
  note <- function(arm, time, p) write.table(data.frame(problem = name, rep, arm, time = unname(time), rmse = sqrt(mean((p - d$f[te])^2))), args[2], sep = ",", append = file.exists(args[2]), col.names = !file.exists(args[2]), row.names = FALSE)
  bm <- function(arm, X, w = NULL, ...) { t <- system.time(m <- bartMachine(X[tr, , drop = FALSE], y, num_trees = 50, num_chains = 4, seed = rep, cov_prior_vec = w, run_in_sample = FALSE, verbose = FALSE, ...))[3]; note(arm, t, suppressWarnings(predict(m, X[te, , drop = FALSE]))) }
  bm("dummies", d$X)
  for (K in c(10, 30, 100)) bm(paste("factor_orders =", K), d$X, factor_orders = K)
  e <- encode(d$X, tr, y, "mean"); bm("by mean", e$X, e$w); e <- encode(d$X, tr, y, "name"); bm("by name", e$X, e$w)
  if (nzchar(Sys.getenv("NO_FLEXBART"))) next
  D <- cbind(d$X, .y = d$y); names(D) <- make.names(names(D)); r <- names(D)[ncol(D)]
  t <- system.time(capture.output(f <- try(suppressWarnings(flexBART::flexBART(as.formula(paste(r, "~ bart(.)")), train_data = D[tr, ], test_data = D[te, ], M_vec = 50, burn = 250, nd = 250, n.chains = 4, sparse = FALSE, verbose = FALSE)), silent = TRUE)))[3]
  if (!inherits(f, "try-error")) note("flexBART", t, f$yhat.test.mean) else if (rep == 1) cat(name, conditionMessage(attr(f, "condition")), "\n")
}
