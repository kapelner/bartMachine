#!/usr/bin/env Rscript
# Do the log-linear samplers (src/bart_log_linear.cpp: multinomial logistic, Poisson, negative binomial) have the right stationary distribution?
# A sibling of calibration/stationarity/exact_check.R. The posterior is computed without the engine and without its formulas: the leaf values are
# integrated out numerically, over R's dpois, dnbinom and class probabilities times the log-gamma prior, whose shape and rate come from R's
# digamma and trigamma, and the dispersion of the negative binomial over a grid. Two kinds of checks:
# - "one tree": the count models with one tree on 6 records and 2 predictors, where every tree can be enumerated (hundreds of trees, up to 5 leaves);
# - "product": one predictor with 3 distinct values and D trees whose product is the rate (counts, D = 2 trees of one forest: the backfitting) or
#   that belong to D = 3 classes (logit). A tree is one of 5 (no split, either split, both splits in either order), so there are 5^D structures.
# Compared, over independent chains: the posterior probabilities of the trees (of the joint structures), and the posterior means of
# the rates or class probabilities at every record and of log(kappa).
# ONLY (environment): a regular expression of the checks to run; SEED0: added to the seeds 1, ..., runs; CORES: the runs at a time (4).
# Usage: Rscript exact_check_log_linear.R <library> [runs = 16] [draws per run = 200000]
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace("bartMachine", lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 1) as.integer(args[2]) else 16L
DRAWS <- if (length(args) > 2) as.integer(args[3]) else 200000L
CORES <- as.integer(Sys.getenv("CORES", "4"))
ALPHA <- 0.95; BETA <- 0.5
psplit <- function(d) ALPHA / (1 + d)^BETA
DISPERSION_PRIOR <- c(5, 3)

# the prior of log(lambda) in a leaf: lambda ~ Gamma with E log(lambda) = 0 and var log(lambda) = sd^2 / num_trees
leaf_prior <- function(sd, num_trees) {
  shape <- uniroot(function(a) trigamma(a) - sd^2 / num_trees, c(1e-3, 1e6), tol = 1e-13)$root
  function(t) { rate <- exp(digamma(shape)); exp(shape * (t + log(rate)) - rate * exp(t) - lgamma(shape)) }
}
# kappa / (1 + kappa) ~ Beta(a, b), as weights on a grid of log(kappa)
KAPPA_STEP <- 0.15
LOG_KAPPA <- seq(-7, 9, by = KAPPA_STEP)
KAPPA_WEIGHT <- local({ q <- plogis(LOG_KAPPA); dbeta(q, DISPERSION_PRIOR[1], DISPERSION_PRIOR[2]) * q * (1 - q) * KAPPA_STEP })

# ---------------------------------------------------------------------------------------------------------------------
# The trees that the engine kept, as strings

tree_keys <- function(forest) {
  f <- engine$bart_forest_arrays_cpp(forest)
  start <- f$tree_start[-length(f$tree_start)] + 1L
  size <- diff(f$tree_start)
  node <- ifelse(f$split_attribute < 0, "L", sprintf("%d,%.6f%s", f$split_attribute, f$value, ifelse(MISSING & f$missing_right == 1, ",R", if (MISSING) ",L" else "")))
  id <- vapply(split(node, rep(seq_along(size), size)), paste, "", collapse = ";")
  first <- which(!duplicated(id))
  key_at <- function(t, i) {
    a <- start[t] + i
    if (f$split_attribute[a] < 0) "L" else sprintf("(%s,%s,%s)", node[a], key_at(t, f$left_child[a]), key_at(t, f$left_child[a] + 1L))
  }
  vapply(first, key_at, "", 0L)[match(id, id[first])]
}
MISSING <- FALSE

count_columns <- function(X) lapply(seq_len(ncol(X)), function(j) list(name = paste0("x", j), values = X[, j], levels = NULL))
count_fit <- function(X, y, exposure, family, sd, num_trees, seed, any_node, mh, sparse = FALSE) {
  options <- list(num_trees = num_trees, num_burn_in = 1000L, num_iterations_after_burn_in = DRAWS, alpha = ALPHA, beta = BETA, k = 2, q = 0.9, nu = 3,
    mh_prob_steps = c(mh, 1 - sum(mh)), thin = 1L, dispersed_starts = FALSE, change_any_node = any_node, mem_cache_for_speed = TRUE,
    num_warm_start = 0L, sparse = sparse, sample_k = FALSE, keep_leaf_y_avg = FALSE, num_chains = 1L, seed = as.integer(seed),
    use_missing_data = anyNA(X), missing_indicators = FALSE)
  engine$bart_count_fit_cpp(count_columns(X), nrow(X), y, exposure, options, family == "negative_binomial", sd, DISPERSION_PRIOR, 1L)
}

# exact: the probabilities by key; means: exact posterior means; run(seed): list(keys, means) of a chain
compare <- function(name, exact, means, run) {
  results <- parallel::mclapply(seq_len(RUNS), function(r) {
    out <- run(as.integer(Sys.getenv("SEED0", "0")) + r)
    counts <- table(out$keys)
    if (!all(names(counts) %in% names(exact))) stop("an impossible tree was sampled: ", setdiff(names(counts), names(exact))[1])
    freq <- setNames(numeric(length(exact)), names(exact))
    freq[names(counts)] <- counts / length(out$keys)
    list(freq = freq, means = out$means)
  }, mc.cores = CORES, mc.preschedule = FALSE)
  bad <- !vapply(results, is.list, NA)
  if (any(bad)) stop(name, ": ", results[[which(bad)[1]]])
  freqs <- do.call(rbind, lapply(results, `[[`, "freq"))
  m <- do.call(rbind, lapply(results, `[[`, "means"))
  z_of <- function(x, truth) (colMeans(x) - truth) / (apply(x, 2, sd) / sqrt(RUNS))
  big <- exact >= 0.002
  z <- z_of(freqs[, big, drop = FALSE], exact[big])
  z_means <- z_of(m, means)
  scale <- (RUNS - 1) / (RUNS - 3)  # the variance of a t distributed z
  ratio <- mean(z^2) / scale
  ok <- ratio < 2.5 && max(abs(z)) < 6 && mean(z_means^2) / scale < 4 && max(abs(z_means)) < 6
  cat(sprintf("%-46s %s %5d structures, total variation %.4f, %3d big cells: mean z^2 %.2f, largest |z| %.1f; %d means: mean z^2 %.2f, largest |z| %.1f, largest error %.4f\n",
    name, if (ok) "ok  " else "FAIL", length(exact), 0.5 * sum(abs(colMeans(freqs) - exact)), sum(big), ratio, max(abs(z)), length(means),
    mean(z_means^2) / scale, max(abs(z_means)), max(abs(colMeans(m) - means))))
  if (mean(z_means^2) / scale > 2) cat("    the means' z:", sprintf("%.1f", z_means), "(correlated; a real bias keeps its signs with other seeds and grows with more draws)\n")
  worst <- which.max(abs(z))
  if (abs(z[worst]) > 4) cat(sprintf("    the cell of the largest |z|: %s, exact %.5f, engine %.5f, z %.1f (a real bias stays in its cell with other seeds)\n", names(z)[worst],
    exact[big][worst], colMeans(freqs)[big][worst], z[worst]))
  ok
}

# ---------------------------------------------------------------------------------------------------------------------
# One tree on 6 records and 2 predictors (records 5 and 6 are tied, so a leaf holding only them cannot be split)

X0 <- cbind(c(0.1, 0.2, 0.3, 0.4, 0.5, 0.5), c(0.6, 0.2, 0.9, 0.1, 0.4, 0.4))
Y0 <- c(0, 7, 2, 11, 0, 3)
E0 <- c(1, 2, 0.5, 1.5, 0.7, 1)

enumerate <- function(X, S, d) {
  differ <- function(v) any(v[-1] != v[-length(v)] | is.na(v[-1]) | is.na(v[-length(v)]))
  can <- if (length(S) < 2) integer(0) else which(apply(X[S, , drop = FALSE], 2, differ))
  out <- list(list(key = "L", leaves = list(S), w = if (length(can)) 1 - psplit(d) else 1))
  for (j in can) {
    x <- X[S, j]
    values <- sort(unique(x[!is.na(x)]))
    cuts <- values[-length(values)]
    for (v in cuts) for (right in if (anyNA(X)) c(FALSE, TRUE) else FALSE) {
      left <- ifelse(is.na(x), !right, x <= v)
      w <- psplit(d) / length(can) / length(cuts) / (if (anyNA(X)) 2 else 1)
      for (a in enumerate(X, S[left], d + 1)) for (b in enumerate(X, S[!left], d + 1))
        out[[length(out) + 1]] <- list(key = sprintf("(%d,%.6f%s,%s,%s)", j - 1L, v, if (anyNA(X)) c(",L", ",R")[1 + right] else "", a$key, b$key),
          leaves = c(a$leaves, b$leaves), w = w * a$w * b$w)
    }
  }
  out
}

one_tree <- function(name, family, X = X0, any_node = FALSE, mh = c(2.5, 2.5) / 9, sd = 1, y = Y0, exposure = E0) {
  if (!grepl(Sys.getenv("ONLY", ""), name)) return(TRUE)
  MISSING <<- anyNA(X)
  n <- length(y)
  mean0 <- exposure * sum(y) / sum(exposure)
  prior <- leaf_prior(sd, 1)
  t <- seq(-30, 8, by = 0.1)  # log(lambda); the trapezoidal rule is exact to rounding for so smooth a function
  w <- prior(t) * 0.1
  stopifnot(abs(sum(w) - 1) < 1e-10, abs(sum(w * t)) < 1e-8, abs(sum(w * t^2) - sd^2) < 1e-8)
  kappas <- if (family == "poisson") Inf else exp(LOG_KAPPA)
  kappa_weight <- if (family == "poisson") 1 else KAPPA_WEIGHT
  # the likelihood of each record at every (lambda, kappa)
  like <- lapply(seq_len(n), function(i) vapply(kappas, function(kappa) if (is.infinite(kappa)) dpois(y[i], mean0[i] * exp(t)) else
    dnbinom(y[i], size = kappa, mu = mean0[i] * exp(t)), t))
  seen <- new.env()
  leaf <- function(S) {  # by kappa: the marginal likelihood of a leaf, and its integral with lambda
    key <- paste(S, collapse = ".")
    if (is.null(seen[[key]])) { l <- Reduce(`*`, like[S]); seen[[key]] <- list(m = colSums(w * l), lambda = colSums(w * exp(t) * l)) }
    seen[[key]]
  }
  trees <- enumerate(X, seq_len(n), 0)
  parts <- lapply(trees, function(tr) {
    leaves <- lapply(tr$leaves, leaf)
    by_kappa <- Reduce(`*`, lapply(leaves, `[[`, "m")) * kappa_weight
    rate <- numeric(n)
    for (a in seq_along(leaves)) rate[tr$leaves[[a]]] <- sum(by_kappa / leaves[[a]]$m * leaves[[a]]$lambda)
    tr$w * c(sum(by_kappa), rate, if (family != "poisson") sum(by_kappa * LOG_KAPPA))
  })
  table <- do.call(rbind, parts)
  exact <- setNames(table[, 1] / sum(table[, 1]), vapply(trees, `[[`, "", "key"))
  means <- colSums(table)[-1] / sum(table[, 1])
  compare(name, exact, means, function(seed) {
    f <- count_fit(X, y, exposure, family, sd, 1L, seed, any_node, mh)
    rate <- exp(engine$bart_posterior_cpp(f$model$forest, X, 1L))
    list(keys = tree_keys(f$model$forest), means = c(rowMeans(rate), if (family != "poisson") mean(log(f$dispersion))))
  })
}

# ---------------------------------------------------------------------------------------------------------------------
# D trees on one predictor with the values x_1 < x_2 < x_3. A tree makes the values at x_1 and x_2, and those at x_2 and x_3, the same or not, so the
# sum over the leaf values goes from x_1 to x_3 as in a Markov chain: the state is one leaf value per tree, on a grid

X3 <- c(0.1, 0.5, 0.9)
three_trees <- local({
  p0 <- psplit(0); p1 <- psplit(1)
  data.frame(key = c("L", "(0,0.100000,L,L)", "(0,0.500000,L,L)", "(0,0.100000,L,(0,0.500000,L,L))", "(0,0.500000,(0,0.100000,L,L),L)"),
    w = c(1 - p0, p0 / 2 * (1 - p1), p0 / 2 * (1 - p1), p0 / 2 * p1, p0 / 2 * p1),
    same_12 = c(TRUE, FALSE, TRUE, FALSE, FALSE), same_23 = c(TRUE, TRUE, FALSE, FALSE, FALSE))
})

# site: 3 arrays of dimension rep(G, D): the likelihood of the records at each x. weight: the prior on the grid. Returns the integral
chain_sum <- function(site, weight, same_12, same_23) {
  D <- length(dim(site[[1]]))
  pass <- function(a, same) {  # the values that change are integrated out, and the next site has new ones
    for (d in which(!same)) {
      perm <- c(d, setdiff(seq_len(D), d))
      b <- aperm(a, perm)
      dim(b) <- c(length(weight), length(b) / length(weight))
      s <- colSums(b * weight)
      a <- aperm(array(rep(s, each = length(weight)), dim(a)[perm]), order(perm))
    }
    a
  }
  a <- pass(site[[1]], same_12) * site[[2]]
  a <- pass(a, same_23) * site[[3]]
  for (d in seq_len(D)) a <- colSums(array(a, c(length(weight), length(a) / length(weight))) * weight)
  a
}

product_check <- function(name, D, sd, num_trees, step, site_of, value_of, kappa = FALSE, run) {
  if (!grepl(Sys.getenv("ONLY", ""), name)) return(TRUE)
  MISSING <<- FALSE
  t <- seq(-26, 7, by = step)
  weight <- leaf_prior(sd, num_trees)(t) * step
  stopifnot(abs(sum(weight) - 1) < 1e-8)
  log_kappa <- if (kappa) seq(-4, 7, by = 0.25) else 0
  kappa_weight <- if (kappa) { q <- plogis(log_kappa); dbeta(q, DISPERSION_PRIOR[1], DISPERSION_PRIOR[2]) * q * (1 - q) * 0.25 } else 1
  grid <- as.matrix(expand.grid(rep(list(t), D)))
  structures <- as.matrix(expand.grid(rep(list(1 : 5), D)))
  # the 4 partitions of the 3 values per tree: trees 4 and 5 have the same
  partition <- structures; partition[partition == 5] <- 4
  distinct <- unique(partition)
  values <- value_of(grid)  # a list by x of matrices (grid points x quantities), whose posterior means are compared
  totals <- 0
  for (g in seq_along(log_kappa)) {
    site <- lapply(site_of(grid, exp(log_kappa[g])), array, dim = rep(length(t), D))
    part <- t(apply(distinct, 1, function(p) {
      s12 <- three_trees$same_12[p]; s23 <- three_trees$same_23[p]
      total <- chain_sum(site, weight, s12, s23)
      extra <- unlist(lapply(1 : 3, function(x) apply(values[[x]], 2, function(v) {
        with <- site; with[[x]] <- with[[x]] * as.vector(v); chain_sum(with, weight, s12, s23) })))
      c(total, extra, if (kappa) total * log_kappa[g])
    }))
    totals <- totals + part * kappa_weight[g]
  }
  row <- match(apply(partition, 1, paste, collapse = " "), apply(distinct, 1, paste, collapse = " "))
  prior <- apply(structures, 1, function(s) prod(three_trees$w[s]))
  joint <- totals[row, , drop = FALSE] * prior
  exact <- setNames(joint[, 1] / sum(joint[, 1]), apply(structures, 1, function(s) paste(three_trees$key[s], collapse = " ")))
  compare(name, exact, colSums(joint)[-1] / sum(joint[, 1]), run)
}

# counts: 6 records, 2 at each x, and 2 trees
Y2 <- c(0, 1, 9, 4, 0, 14); E2 <- c(1, 0.5, 1.2, 1, 0.8, 2); AT2 <- c(1, 1, 2, 2, 3, 3)
two_trees <- function(name, family, any_node = FALSE, sd = 1.2) {
  mean0 <- E2 * sum(Y2) / sum(E2)
  product_check(name, 2, sd, 2, 0.2, kappa = family != "poisson",
    site_of = function(grid, kappa) { f <- exp(rowSums(grid))
      lapply(1 : 3, function(x) Reduce(`*`, lapply(which(AT2 == x), function(i) if (family == "poisson") dpois(Y2[i], mean0[i] * f) else
        dnbinom(Y2[i], size = kappa, mu = mean0[i] * f)))) },
    value_of = function(grid) rep(list(cbind(exp(rowSums(grid)))), 3),
    run = function(seed) {
      f <- count_fit(matrix(X3[AT2]), Y2, E2, family, sd, 2L, seed, any_node, c(2.5, 2.5) / 9)
      keys <- matrix(tree_keys(f$model$forest), nrow = 2)
      list(keys = paste(keys[1, ], keys[2, ]), means = c(rowMeans(exp(engine$bart_posterior_cpp(f$model$forest, matrix(X3), 1L))),
        if (family != "poisson") mean(log(f$dispersion))))
    })
}

# classes: 3 classes with a tree each
Y3 <- c(0L, 0L, 0L, 1L, 2L, 1L, 1L, 2L); AT3 <- c(1, 1, 1, 2, 2, 2, 3, 3)
three_classes <- function(name, any_node = FALSE, k = 5) {
  product_check(name, 3, 3.5 / sqrt(2) * 2 / k, 1, 0.4,
    site_of = function(grid, kappa) { p <- exp(grid - apply(grid, 1, max)); p <- p / rowSums(p)
      lapply(1 : 3, function(x) Reduce(`*`, lapply(which(AT3 == x), function(i) p[, Y3[i] + 1]))) },
    value_of = function(grid) { p <- exp(grid - apply(grid, 1, max)); rep(list(p / rowSums(p)), 3) },
    run = function(seed) {
      s <- list(classification = TRUE, num_trees = 1L, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA, beta = BETA, k = k, nu = 3,
        chisq_quantile = 1, sample_var_y = 1, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, change_any_node = any_node,
        mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = DRAWS, seed = as.integer(seed))
      fit <- engine$bart_multiclass_build_cpp(matrix(X3[AT3]), Y3, s, 3L, "logit", integer(0), -1L, list(), 1L, FALSE)
      keys <- vapply(fit$forests, tree_keys, character(DRAWS))
      p <- engine$bart_multiclass_probabilities_cpp(fit, matrix(X3), 500L, 1L, FALSE)$mean
      list(keys = paste(keys[, 1], keys[, 2], keys[, 3]), means = as.vector(t(p)))
    })
}

Xna <- X0; Xna[c(2, 5), 1] <- NA
ok <- c(
  one_tree("Poisson, one tree", "poisson"),
  one_tree("Poisson, one tree, unequal steps", "poisson", mh = c(0.4, 0.2)),
  one_tree("Poisson, one tree, change any node", "poisson", any_node = TRUE),
  one_tree("Poisson, one tree, missing data", "poisson", X = Xna),
  one_tree("Poisson, one tree, two counts not 0", "poisson", y = c(0, 0, 3, 0, 0, 1), any_node = TRUE),
  one_tree("negative binomial, one tree", "negative_binomial"),
  one_tree("negative binomial, one tree, change any node", "negative_binomial", any_node = TRUE),
  two_trees("Poisson, product of two trees", "poisson"),
  two_trees("Poisson, two trees, change any node", "poisson", any_node = TRUE),
  two_trees("negative binomial, product of two trees", "negative_binomial"),
  three_classes("multinomial logistic, three forests"),
  three_classes("multinomial logistic, change any node", any_node = TRUE))
quit(status = as.integer(!all(ok)))
