#!/usr/bin/env Rscript
# Does the sampler draw sigma^2, and several trees together, from the right posterior? exact_check.R checks the trees of a
# one-tree model and never looks at the draws of sigma^2. Here the model has two trees (or three), so each tree is drawn
# given the residuals of the others (backfitting), and the draws of sigma^2 are compared with their exact posterior.
# Six records and two predictors as in exact_check.R; every pair of trees is enumerated, and with the leaf values
# integrated out y ~ N(0, sigma^2 I + sigma_mu^2 (A_1 A_1' + A_2 A_2')), A_t the leaf indicators of tree t. The posterior
# of sigma^2 is the mixture over the pairs of trees, computed on a fine grid of log(sigma^2). Compared, over RUNS
# independent long chains: the marginal frequencies of tree 1 and of tree 2, the frequencies of the pairs, and the
# share of the sigma^2 draws in each of the 10 deciles of its exact posterior, and the mean of sigma^2.
# Usage: Rscript exact_check_sigsq.R <library> <package with the engine> [runs = 16] [draws per run = 200000]
# The exact side shares no code with the engine.
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace(args[2], lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 2) as.integer(args[3]) else 16L
DRAWS <- if (length(args) > 3) as.integer(args[4]) else 200000L
CORES <- as.integer(Sys.getenv("CORES", "6"))
ALPHA <- 0.95; BETA <- 0.5; NU <- 3

X0 <- cbind(c(0.1, 0.2, 0.3, 0.4, 0.5, 0.5), c(0.6, 0.2, 0.9, 0.1, 0.4, 0.4))
y <- c(-1.0, 0.4, 0.2, 1.5, -0.6, -0.3)
y_trans <- (y - min(y)) / diff(range(y)) - 0.5
n <- length(y)
psplit <- function(d) ALPHA / (1 + d)^BETA

# every tree on records S at depth d: key, leaves (lists of records), prior weight (as exact_check.R, default options)
enumerate <- function(X, S, d) {
  differ <- function(v) any(v[-1] != v[-length(v)])
  can <- if (length(S) < 2) integer(0) else which(apply(X[S, , drop = FALSE], 2, differ))
  out <- list(list(key = "L", leaves = list(S), w = if (length(can)) 1 - psplit(d) else 1))
  for (j in can) {
    x <- X[S, j]
    values <- sort(unique(x))
    cuts <- values[-length(values)]
    for (v in cuts) {
      left <- x <= v
      w <- psplit(d) / length(can) / length(cuts)
      for (a in enumerate(X, S[left], d + 1)) for (b in enumerate(X, S[!left], d + 1))
        out[[length(out) + 1]] <- list(key = sprintf("(%d,%.6f,%s,%s)", j - 1L, v, a$key, b$key),
          leaves = c(a$leaves, b$leaves), w = w * a$w * b$w)
    }
  }
  out
}

check <- function(name, num_trees = 2L, sigsq_mu = 0.1, lambda = 0.05, settings = list()) {
  trees <- enumerate(X0, seq_len(n), 0)
  keys <- vapply(trees, `[[`, "", "key")
  w <- vapply(trees, `[[`, 0, "w")
  # the likelihood depends on a tree only through its partition of the records into leaves
  part <- vapply(trees, function(t) paste(sort(vapply(t$leaves, function(S) paste(sort(S), collapse = "."), "")), collapse = "|"), "")
  parts <- unique(part); pi_of <- match(part, parts)
  W <- tapply(w, pi_of, sum)  # prior weight of each partition
  gram <- lapply(parts, function(k) { G <- matrix(0, n, n); for (S in strsplit(strsplit(k, "|", fixed = TRUE)[[1]], ".", fixed = TRUE)) G[as.integer(S), as.integer(S)] <- 1; G })
  ls2 <- seq(-14, 6, by = 0.002); s2 <- exp(ls2)  # midpoints of cells of width 0.002 in log sigma^2
  # prior of log sigma^2: IG(nu / 2, nu lambda / 2) density times the Jacobian s2
  log_prior <- (NU / 2) * log(NU * lambda / 2) - lgamma(NU / 2) - (NU / 2) * ls2 - NU * lambda / (2 * s2)
  combos <- as.matrix(expand.grid(rep(list(seq_along(parts)), num_trees)))
  # log of W * N(y; 0, s2 I + sigsq_mu sum G) * prior on the grid, for every combination of partitions
  lj_of <- function(r) {
    e <- eigen(sigsq_mu * Reduce(`+`, gram[combos[r, ]]), symmetric = TRUE)
    proj2 <- as.vector(crossprod(e$vectors, y_trans))^2
    D <- outer(e$values, s2, `+`)
    sum(log(W[combos[r, ]])) - 0.5 * (n * log(2 * pi) + colSums(log(D)) + colSums(proj2 / D)) + log_prior
  }
  top <- max(vapply(seq_len(nrow(combos)), function(r) max(lj_of(r)), 0))
  dens <- numeric(length(ls2)); p_combo <- numeric(nrow(combos))
  for (r in seq_len(nrow(combos))) { J <- exp(lj_of(r) - top); dens <- dens + J; p_combo[r] <- sum(J) }
  p_combo <- p_combo / sum(p_combo); dens <- dens / sum(dens)  # posteriors of the partitions and of log sigma^2
  cdf <- cumsum(dens)  # the mass up to the upper end of each cell
  deciles <- approx(cdf, ls2 + 0.001, xout = seq(0.1, 0.9, by = 0.1), ties = "ordered")$y  # on the log scale
  exact_mean <- sum(dens * s2)
  # a tree's posterior: its partition's, shared in proportion to the prior weights of the trees with that partition
  marg <- sapply(seq_len(num_trees), function(t) as.vector(tapply(p_combo, factor(combos[, t], seq_along(parts)), sum))[pi_of] * w / W[pi_of])
  rownames(marg) <- keys

  s <- modifyList(list(classification = FALSE, num_trees = num_trees, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA,
    beta = BETA, k = 0.5 / sqrt(sigsq_mu * num_trees), nu = NU, chisq_quantile = NU * lambda, sample_var_y = 1,
    prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L,
    num_samples = DRAWS), settings)
  s["cov_split_prior"] <- list(NULL); s["interaction_groups"] <- list(NULL)
  runs <- parallel::mclapply(seq_len(RUNS), function(run) {
    s$seed <- as.integer(Sys.getenv("SEED0", "0")) + run
    fit <- engine$bart_build_cpp(X0, y, s, 1L, FALSE, FALSE)
    f <- engine$bart_forest_arrays_cpp(fit$forest)  # the arrays, whether the forest is held as arrays or as compact bytes
    start <- f$tree_start[-length(f$tree_start)] + 1L
    size <- diff(f$tree_start)
    node <- ifelse(f$split_attribute < 0, "L", sprintf("%d,%.6f", f$split_attribute, f$value))
    id <- vapply(split(node, rep(seq_along(size), size)), paste, "", collapse = ";")
    first <- which(!duplicated(id))
    key_at <- function(t, i) {
      a <- start[t] + i
      if (f$split_attribute[a] < 0) "L" else sprintf("(%s,%s,%s)", node[a], key_at(t, f$left_child[a]), key_at(t, f$left_child[a] + 1L))
    }
    key_of_id <- setNames(vapply(first, key_at, "", 0L), id[first])
    tk <- match(key_of_id[id], keys)  # tree index in the enumeration, for every (draw, tree) in storage order
    if (anyNA(tk)) stop("an impossible tree was sampled")
    tk <- matrix(tk, nrow = num_trees)  # storage order: the trees of draw 1, then of draw 2, ...
    sig <- fit$kept_sigsqs / diff(range(y))^2  # back to the scale of y_trans
    list(marg = sapply(seq_len(num_trees), function(t) tabulate(tk[t, ], length(trees)) / DRAWS),
      combo = if (num_trees == 2) tabulate((tk[1, ] - 1L) * length(trees) + tk[2, ], length(trees)^2) / DRAWS else NULL,
      dec = tabulate(findInterval(log(sig), deciles) + 1L, 10) / DRAWS, mean = mean(sig))
  }, mc.cores = CORES, mc.preschedule = FALSE)
  if (!is.list(runs[[1]])) stop(name, ": ", runs[[1]])
  zstat <- function(freqs, exact) {
    big <- exact >= 0.002
    z <- (colMeans(freqs) - exact)[big] / (apply(freqs, 2, sd)[big] / sqrt(RUNS))
    c(ratio = mean(z^2) / ((RUNS - 1) / (RUNS - 3)), max = max(abs(z)), cells = sum(big))
  }
  res <- list()
  for (t in seq_len(num_trees)) res[[paste0("tree ", t)]] <- zstat(t(sapply(runs, function(r) r$marg[, t])), marg[, t])
  if (num_trees == 2) {
    # engine's index of a pair: (t1 - 1) * T + t2; probability p(P1, P2) w1 / W_P1 w2 / W_P2
    T <- length(trees); pp <- matrix(0, length(parts), length(parts)); pp[combos] <- p_combo
    pc <- as.vector(t(outer(w / W[pi_of], w / W[pi_of]) * pp[pi_of, pi_of]))
    res[["pairs"]] <- zstat(t(sapply(runs, `[[`, "combo")), pc)
  }
  res[["sigma^2 deciles"]] <- zstat(t(sapply(runs, `[[`, "dec")), rep(0.1, 10))
  means <- sapply(runs, `[[`, "mean")
  zm <- (mean(means) - exact_mean) / (sd(means) / sqrt(RUNS))
  ok <- all(vapply(res, function(r) r[["ratio"]] < 2.5 && r[["max"]] < 6, NA)) && abs(zm) < 4
  cat(sprintf("%-34s %s  %d trees of %d each; E(sigma^2 | y) exact %.5f, chains %.5f (z = %.1f)\n", name, if (ok) "ok  " else "FAIL",
    num_trees, length(trees), exact_mean, mean(means), zm))
  cat(sprintf("    sigma^2 decile cells, chains (expect 0.1 each): %s\n", paste(sprintf("%.4f", colMeans(t(sapply(runs, `[[`, "dec")))), collapse = " ")))
  for (nm in names(res)) cat(sprintf("    %-16s %4d big cells: mean z^2 %.2f, largest |z| %.1f\n", nm, res[[nm]][["cells"]], res[[nm]][["ratio"]], res[[nm]][["max"]]))
  ok
}

if (nzchar(Sys.getenv("ONLY"))) { ok <- check(Sys.getenv("ONLY"), num_trees = as.integer(Sys.getenv("TREES", "2")), sigsq_mu = as.numeric(Sys.getenv("SIGSQ_MU", "0.1"))); quit(status = as.integer(!ok)) }
ok <- c(
  check("one tree", num_trees = 1L),
  check("two trees"),
  check("two trees, little noise", lambda = 0.005),
  check("two trees, dispersed starts", settings = list(dispersed_starts = TRUE)),
  check("three trees", num_trees = 3L, sigsq_mu = 0.07)
)
quit(status = as.integer(!all(ok)))
