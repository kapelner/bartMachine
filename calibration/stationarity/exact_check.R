#!/usr/bin/env Rscript
# Does the C++ sampler have the right stationary distribution? One tree on 6 records is small enough to enumerate every
# tree, so the posterior of the tree (its rules, with the leaf means and sigma^2 integrated out) is known exactly. It is
# compared with the frequencies of the trees in independent long chains, for every option that changes the Metropolis-
# Hastings steps. The exact side shares no code with the engine. Based on calibration/sbc_leafcount/db_check.R.
# Usage: Rscript exact_check.R <library> <package with the engine> [runs = 16] [draws per run = 200000]
# ONLY (environment): a regular expression of the checks to run. SEED0: added to the seeds 1, ..., runs. The cells are
# correlated, so mean z^2 varies a lot around 1: repeat a doubtful check with other seeds and more draws, which makes a
# real bias grow and chance not.
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace(args[2], lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 2) as.integer(args[3]) else 16L
DRAWS <- if (length(args) > 3) as.integer(args[4]) else 200000L
CORES <- as.integer(Sys.getenv("CORES", "10"))
ALPHA <- 0.95; BETA <- 0.5; SIGSQ_MU <- 0.15; NU <- 3; LAMBDA <- 0.05

# records 5 and 6 are tied on both predictors, so a leaf holding only them cannot be split
X0 <- cbind(c(0.1, 0.2, 0.3, 0.4, 0.5, 0.5), c(0.6, 0.2, 0.9, 0.1, 0.4, 0.4))
y <- c(-1.0, 0.4, 0.2, 1.5, -0.6, -0.3)
y_trans <- (y - min(y)) / diff(range(y)) - 0.5
psplit <- function(d) ALPHA / (1 + d)^BETA

# leaf_var: NULL, or the shape and the rate of the inverse gamma prior of the variance of the leaf values
marginal_likelihood <- local({
  seen <- new.env()
  function(leaves, leaf_var = NULL) {
    key <- paste(c(leaf_var, sort(vapply(leaves, paste, "", collapse = "."))), collapse = "|")
    if (is.null(seen[[key]])) {
      f <- function(ls2, SIGSQ_MU) {
        s2 <- exp(ls2)
        ll <- sum(vapply(leaves, function(S) {
          Sig <- diag(s2, length(S)) + SIGSQ_MU
          as.numeric(-0.5 * (determinant(Sig)$modulus + t(y_trans[S]) %*% solve(Sig, y_trans[S])))
        }, 0)) - length(y) / 2 * log(2 * pi)
        exp(ll + (NU / 2) * log(NU * LAMBDA / 2) - lgamma(NU / 2) - (NU / 2) * ls2 - NU * LAMBDA / (2 * s2))
      }
      given <- function(v) integrate(Vectorize(function(ls2) f(ls2, v)), -15, 8, rel.tol = 1e-10)$value
      seen[[key]] <- if (is.null(leaf_var)) given(SIGSQ_MU) else
        integrate(Vectorize(function(lv) given(exp(lv)) * exp(-leaf_var[1] * lv - leaf_var[2] * exp(-lv))), -8, 8, rel.tol = 1e-7)$value
    }
    seen[[key]]
  }
})

# every subtree at depth d on records S below splits on the predictors `path`: its key, its leaves and its prior weight
enumerate <- function(X, S, d, path, o) {
  differ <- function(v) any(v[-1] != v[-length(v)] | is.na(v[-1]) | is.na(v[-length(v)]))  # a missing value differs from all
  can <- if (length(S) < 2) integer(0) else which(apply(X[S, , drop = FALSE], 2, differ))
  if (!is.null(o$groups)) {
    constrained <- intersect(path, unlist(o$groups))
    if (length(constrained)) {
      fits <- vapply(o$groups, function(g) all(constrained %in% g), NA)
      can <- intersect(can, unlist(o$groups[fits]))
    }
  }
  out <- list(list(key = "L", leaves = list(S), w = if (length(can)) 1 - psplit(d) else 1, rules = NULL))
  prior <- if (is.null(o$prior)) rep(1, ncol(X)) else o$prior
  for (j in can) {
    x <- X[S, j]
    values <- sort(unique(x[!is.na(x)]))
    cuts <- values[-length(values)]
    if (!is.null(o$num_cuts) && length(cuts)) {
      r <- range(X[, j], na.rm = TRUE)
      grid <- r[1] + seq_len(o$num_cuts) * (diff(r) / (o$num_cuts + 1))
      grid <- grid[grid >= values[1] & grid < values[length(values)]]
      if (length(grid)) cuts <- grid
    }
    for (v in cuts) for (right in if (anyNA(X)) c(FALSE, TRUE) else FALSE) {
      left <- ifelse(is.na(x), !right, x <= v)
      w <- psplit(d) * (if (isTRUE(o$sparse)) 1 else prior[j] / sum(prior[can])) / length(cuts) / (if (anyNA(X)) 2 else 1)
      for (a in enumerate(X, S[left], d + 1, c(path, j), o)) for (b in enumerate(X, S[!left], d + 1, c(path, j), o))
        out[[length(out) + 1]] <- list(key = sprintf("(%d,%.6f%s,%s,%s)", j - 1L, v, if (anyNA(X)) c(",L", ",R")[1 + right] else "", a$key, b$key),
          leaves = c(a$leaves, b$leaves), w = w * a$w * b$w, rules = c(paste(c(j, can), collapse = " "), a$rules, b$rules))
    }
  }
  out
}

# with the sparse prior: the expectation over the split probabilities s and their concentration of the product of s_j / sum(s of the predictors that can split the node) over the
# rules of a tree ("j and these predictors"), by a large sample from the prior
sparse_prior <- function(trees, p, draws = 6e6) {
  set.seed(1); g <- seq_len(1000) / 1001; theta <- p * g / (1 - g); theta <- sample(theta, draws, TRUE, g^-0.5)
  ln <- matrix(log(rgamma(draws * p, theta / p + 1)) + log(runif(draws * p)) / (theta / p), draws)  # the logarithms, as the numbers can be as small as exp(-1000)
  rules <- unique(unlist(lapply(trees, `[[`, "rules")))
  ratio <- vapply(rules, function(r) { v <- as.integer(strsplit(r, " ")[[1]]); 1 / rowSums(exp(ln[, v[-1], drop = FALSE] - ln[, v[1]])) }, numeric(draws))
  seen <- new.env()
  vapply(trees, function(t) { if (is.null(t$rules)) return(1); key <- paste(sort(t$rules), collapse = "|")
    if (is.null(seen[[key]])) seen[[key]] <- mean(Reduce(`*`, lapply(t$rules, function(r) ratio[, r]))); seen[[key]] }, 0)
}

check <- function(name, o = list(), X = X0, settings = list(), mh = c(2.5, 2.5) / 9) {
  if (!grepl(Sys.getenv("ONLY", ""), name)) return(TRUE)
  trees <- enumerate(X, seq_along(y), 0, integer(0), o)
  exact <- vapply(trees, function(t) t$w * marginal_likelihood(t$leaves, o$leaf_var), 0)
  names(exact) <- vapply(trees, `[[`, "", "key")
  if (isTRUE(o$sparse)) exact <- exact * sparse_prior(trees, ncol(X))
  # a predictor with nothing to split at (one distinct value and missing ones) counts as a predictor but gives no rule,
  # so the prior mass is below 1 only with missing data
  mass <- sum(vapply(trees, `[[`, 0, "w"))
  exact <- exact / sum(exact)
  s <- modifyList(list(classification = FALSE, num_trees = 1L, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA,
    beta = BETA, k = 0.5 / sqrt(SIGSQ_MU), nu = NU, chisq_quantile = NU * LAMBDA, sample_var_y = 1, prob_grow = mh[1],
    prob_prune = mh[2], dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = DRAWS), settings)
  s["cov_split_prior"] <- list(o$prior)
  s["interaction_groups"] <- list(if (!is.null(o$groups)) lapply(o$groups, function(g) g - 1L))
  if (!is.null(o$num_cuts)) s$num_cuts <- o$num_cuts
  if (isTRUE(o$sparse)) s$sparse <- TRUE
  if (!is.null(o$leaf_var)) s <- c(s, list(sample_k = TRUE, leaf_var_shape = o$leaf_var[1], leaf_var_rate = o$leaf_var[2]))
  freqs <- do.call(rbind, parallel::mclapply(seq_len(RUNS), function(run) {
    s$seed <- as.integer(Sys.getenv("SEED0", "0")) + run
    f <- engine$bart_build_cpp(X, y, s, 1L, FALSE, FALSE)$forest
    start <- f$tree_start[-length(f$tree_start)] + 1L
    size <- diff(f$tree_start)
    # one string per tree: the same trees have the same flat arrays
    node <- ifelse(f$split_attribute < 0, "L", sprintf("%d,%.6f%s", f$split_attribute, f$value,
      if (anyNA(X)) ifelse(f$missing_right == 1, ",R", ",L") else ""))
    id <- vapply(split(node, rep(seq_along(size), size)), paste, "", collapse = ";")
    first <- which(!duplicated(id))
    key_at <- function(t, i) {
      a <- start[t] + i
      if (f$split_attribute[a] < 0) "L" else sprintf("(%s,%s,%s)", node[a], key_at(t, f$left_child[a]), key_at(t, f$left_child[a] + 1L))
    }
    keys <- vapply(first, key_at, "", 0L)
    counts <- tapply(tabulate(match(id, id[first])), keys, sum)
    if (!all(names(counts) %in% names(exact))) stop("an impossible tree was sampled: ", setdiff(names(counts), names(exact))[1])
    out <- setNames(numeric(length(exact)), names(exact))
    out[names(counts)] <- counts / DRAWS
    out
  }, mc.cores = CORES, mc.preschedule = FALSE))
  if (!is.numeric(freqs)) stop(name, ": ", freqs[1])
  big <- exact >= 0.002
  z <- (colMeans(freqs) - exact)[big] / (apply(freqs, 2, sd)[big] / sqrt(RUNS))
  # with RUNS runs, z is t distributed: its variance is (RUNS - 1) / (RUNS - 3)
  ratio <- mean(z^2) / ((RUNS - 1) / (RUNS - 3))
  ok <- ratio < 2.5 && max(abs(z)) < 6
  cat(sprintf("%-44s %s  %5d trees, prior mass %.4f  total variation %.4f  %3d big cells: mean z^2 %.2f, largest |z| %.1f\n",
    name, if (ok) "ok  " else "FAIL", length(exact), mass, 0.5 * sum(abs(colMeans(freqs) - exact)), sum(big), ratio, max(abs(z))))
  ok
}

any_node <- list(change_any_node = TRUE)
X3 <- cbind(X0, c(1, 2, 1, 2, 1, 2))
Xna <- X0; Xna[c(2, 5), 1] <- NA
ok <- c(
  check("default"),
  check("unequal steps", mh = c(0.4, 0.2)),
  check("grid of 3 cuts", o = list(num_cuts = 3L)),
  check("covariate prior", o = list(prior = c(3, 1))),
  check("overlapping constraints", X = X3, o = list(groups = list(c(1, 2), c(1, 3)))),
  check("constraints and a free predictor", X = X3, o = list(groups = list(1, 3))),
  check("constraints, no cache", X = X3, o = list(groups = list(c(1, 2), c(1, 3))), settings = list(mem_cache_for_speed = FALSE)),
  check("missing data", X = Xna),
  check("dispersed starts", settings = list(dispersed_starts = TRUE)),
  check("change any node", settings = any_node),
  check("change any node, unequal steps", settings = any_node, mh = c(0.1, 0.2)),
  check("change any node, grid", settings = any_node, o = list(num_cuts = 3L)),
  check("change any node, covariate prior", settings = any_node, o = list(prior = c(3, 1))),
  check("change any node, overlapping constraints", settings = any_node, X = X3, o = list(groups = list(c(1, 2), c(1, 3)))),
  check("change any node, missing data", settings = any_node, X = Xna),
  check("sparse", o = list(sparse = TRUE)),
  check("sparse, three predictors", X = X3, o = list(sparse = TRUE)),
  check("sparse, constraints", X = X3, o = list(sparse = TRUE, groups = list(c(1, 2), c(1, 3)))),
  check("sparse, missing data", X = Xna, o = list(sparse = TRUE)),
  check("sparse, change any node", X = X3, o = list(sparse = TRUE), settings = any_node),
  check("sampled k", o = list(leaf_var = c(3, 0.3))),
  check("sampled k, a wide prior", o = list(leaf_var = c(1, 0.05))))
quit(status = as.integer(!all(ok)))
