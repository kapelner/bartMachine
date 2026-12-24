#!/usr/bin/env Rscript
# Does the sampler with nonparametric errors (nonparametric_errors = TRUE, src/bart_dpm.h) have the right stationary distribution? As in exact_check.R one
# tree on a few records is enumerated, here together with every partition of the records into the clusters of the Dirichlet process: the joint posterior of the tree
# and the partition is
#   P(tree) P(partition | alpha) integral prod_l N(leaf_l; 0, v) prod_k [ prod_{i in cluster k} N(y_i - leaf(i); mu_k, sigma_k^2) dG_0(mu_k, sigma_k^2) ] dleaves,
# whose inner integrals over mu_k and sigma_k^2 are closed forms and whose integral over the leaf values splits into the connected parts of the graph between
# leaves and clusters, each at most 3-dimensional with 5 records (else it is done over the at most 2 variances). Nothing here comes from the engine. The step of the
# Dirichlet process alone, on 6 records with the trees held at 0, is checked in cpp_tests/test_dpm.cpp.
# Usage: Rscript exact_check_dpm.R <library> <package with the engine> [runs = 16] [draws per run = 200000]
# ONLY, SEED0 and CORES (environment) as in exact_check.R.
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace(args[2], lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 2) as.integer(args[3]) else 16L
DRAWS <- if (length(args) > 3) as.integer(args[4]) else 200000L
CORES <- as.integer(Sys.getenv("CORES", "6"))
ALPHA <- 0.95; BETA <- 0.5; V <- 0.15  # of the tree prior; the variance of the leaf values
# records 4 and 5 are tied on both predictors, so a leaf holding only them cannot be split
X <- cbind(c(0.1, 0.2, 0.3, 0.5, 0.5), c(0.6, 0.2, 0.9, 0.4, 0.4))
y <- c(-1.0, 0.4, 0.2, 1.5, -0.6)
N <- length(y)
y_trans <- (y - min(y)) / diff(range(y)) - 0.5

enumerate <- function(S, d) {
  can <- if (length(S) < 2) integer(0) else which(apply(X[S, , drop = FALSE], 2, function(v) length(unique(v)) > 1))
  psplit <- ALPHA / (1 + d)^BETA
  out <- list(list(key = "L", leaves = list(S), w = if (length(can)) 1 - psplit else 1))
  for (j in can) {
    values <- sort(unique(X[S, j])); cuts <- values[-length(values)]
    for (v in cuts) for (a in enumerate(S[X[S, j] <= v], d + 1)) for (b in enumerate(S[X[S, j] > v], d + 1))
      out[[length(out) + 1]] <- list(key = sprintf("(%d,%.6f,%s,%s)", j - 1L, v, a$key, b$key), leaves = c(a$leaves, b$leaves),
        w = a$w * b$w * psplit / length(can) / length(cuts))
  }
  out
}
partitions <- function(n) if (n == 1) list(1L) else
  do.call(c, lapply(partitions(n - 1), function(p) lapply(seq_len(max(p) + 1L), function(c) c(p, c))))  # numbered in the order of the first records

# log of the marginal likelihood of errors e (a list of vectors, one per record of the cluster) with mu and sigma^2 integrated out
ln_cluster <- function(e, b) {
  size <- length(e); sum <- Reduce(`+`, e); squares <- Reduce(`+`, lapply(e, function(v) v^2)); a <- b$nu / 2; r <- b$nu * b$lambda / 2
  a * log(r) - lgamma(a) + lgamma(a + size / 2) - (a + size / 2) * log(r + (squares - sum^2 / (b$kappa + size)) / 2) +
    0.5 * log(b$kappa / (b$kappa + size)) - size / 2 * log(2 * pi)
}
STEP <- as.numeric(Sys.getenv("STEP", "0.055"))
# the integral for a connected part: leaves and clusters, lists of records
part_likelihood <- function(leaves, clusters, b) {
  if (length(leaves) <= 3) {  # over the leaf values, by the trapezoidal rule
    grid <- seq(-7 * sqrt(V), 7 * sqrt(V), by = STEP)
    at <- unname(as.list(expand.grid(rep(list(grid), length(leaves)))))
    ln <- Reduce(`+`, lapply(at, function(m) dnorm(m, 0, sqrt(V), log = TRUE)))
    leaf_of <- integer(N); for (l in seq_along(leaves)) leaf_of[leaves[[l]]] <- l
    for (S in clusters) ln <- ln + ln_cluster(lapply(S, function(i) y_trans[i] - at[[leaf_of[i]]]), b)
    return(sum(exp(ln)) * STEP^length(leaves))
  }
  stopifnot(length(clusters) <= 2)  # over the logarithms of the variances
  h <- 0.12; grid <- seq(-9, 6, by = h); all <- sort(unlist(clusters)); M <- matrix(0, N, N)
  for (S in leaves) M[S, S] <- V
  pieces <- lapply(clusters, function(S) { P <- matrix(0, N, N); P[S, S] <- 1 / b$kappa; diag(P)[S] <- diag(P)[S] + 1; P })
  a <- b$nu / 2; r <- b$nu * b$lambda / 2
  at <- as.matrix(expand.grid(rep(list(grid), length(clusters))))
  sum(apply(at, 1, function(ls) {
    U <- chol((M + Reduce(`+`, Map(`*`, exp(ls), pieces)))[all, all])
    exp(-sum(log(diag(U))) - sum(backsolve(U, y_trans[all], transpose = TRUE)^2) / 2 - length(all) / 2 * log(2 * pi) +
      sum(a * log(r) - lgamma(a) - a * ls - r * exp(-ls)))
  })) * h^length(clusters)
}
seen <- new.env()
likelihood <- function(leaves, partition, b) {
  clusters <- unname(split(seq_len(N), partition))
  left <- seq_along(leaves); out <- 1
  while (length(left)) {  # the connected part of the first leaf that is left
    in_leaves <- left[1]; in_clusters <- integer(0)
    repeat {
      more <- which(vapply(clusters, function(S) any(S %in% unlist(leaves[in_leaves])), NA))
      grown <- which(vapply(leaves, function(S) any(S %in% unlist(clusters[more])), NA))
      if (length(more) == length(in_clusters) && length(grown) == length(in_leaves)) break
      in_clusters <- more; in_leaves <- grown
    }
    sets <- function(l) paste(sort(vapply(l, function(S) paste(sort(S), collapse = "."), "")), collapse = "|")
    key <- paste(sets(leaves[in_leaves]), sets(clusters[in_clusters]), b$name)
    if (is.null(seen[[key]])) seen[[key]] <- part_likelihood(leaves[in_leaves], clusters[in_clusters], b)
    out <- out * seen[[key]]
    left <- setdiff(left, in_leaves)
  }
  out
}
# P(partition), with alpha on the grid of the prior if it is sampled
ln_partition_prior <- function(p, b) {
  K <- max(p); EG <- -digamma(1); divisor <- EG + log(N)
  alpha <- b$concentration; weight <- 1
  if (is.null(alpha)) {
    ends <- exp(digamma(c(1, b$most_clusters))) / divisor
    alpha <- ends[1] + diff(ends) * (0:99) / 100; weight <- (1 - (0:99) / 100)^0.5; weight <- weight / sum(weight)
  }
  sum(lgamma(tabulate(p))) + log(sum(weight * exp(K * log(alpha) + lgamma(alpha) - lgamma(alpha + N))))
}

check <- function(name, b, settings = list()) {
  if (!grepl(Sys.getenv("ONLY", ""), name)) return(TRUE)
  b$name <- name
  trees <- enumerate(seq_len(N), 0); parts <- partitions(N)
  part_keys <- vapply(parts, paste, "", collapse = "")
  prior <- exp(vapply(parts, ln_partition_prior, 0, b = b))
  exact <- vapply(trees, function(t) t$w * prior * vapply(parts, function(p) likelihood(t$leaves, p, b), 0), numeric(length(parts)))
  dimnames(exact) <- list(part_keys, vapply(trees, `[[`, "", "key"))
  exact <- exact / sum(exact)
  s <- modifyList(list(classification = FALSE, num_trees = 1L, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA, beta = BETA, k = 0.5 / sqrt(V),
    nu = 3, chisq_quantile = 0.58, sample_var_y = 1, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE,
    num_chains = 1L, num_samples = DRAWS), settings)
  s["cov_split_prior"] <- list(NULL); s["interaction_groups"] <- list(NULL)
  augment <- list(errors = c(b[setdiff(names(b), "name")], keep_labels = 1))
  freqs <- parallel::mclapply(seq_len(RUNS), function(run) {
    s$seed <- as.integer(Sys.getenv("SEED0", "0")) + run
    fit <- engine$bart_build_augmented_cpp(X, y, s, augment, 1L, FALSE, FALSE)
    f <- engine$bart_forest_arrays_cpp(fit$forest)
    start <- f$tree_start[-length(f$tree_start)] + 1L; size <- diff(f$tree_start)
    node <- ifelse(f$split_attribute < 0, "L", sprintf("%d,%.6f", f$split_attribute, f$value))
    id <- vapply(split(node, rep(seq_along(size), size)), paste, "", collapse = ";")
    first <- which(!duplicated(id))
    key_at <- function(t, i) { a <- start[t] + i
      if (f$split_attribute[a] < 0) "L" else sprintf("(%s,%s,%s)", node[a], key_at(t, f$left_child[a]), key_at(t, f$left_child[a] + 1L)) }
    tree <- match(vapply(first, key_at, "", 0L), colnames(exact))[match(id, id[first])]
    L <- matrix(fit$error_labels, nrow = N)  # the clusters numbered in the order of their first records
    number <- matrix(0L, N, ncol(L)); number[1, ] <- 1L; most <- rep(1L, ncol(L))
    for (i in 2:N) {
      for (j in seq_len(i - 1)) { same <- number[i, ] == 0L & L[j, ] == L[i, ]; number[i, same] <- number[j, same] }
      new <- number[i, ] == 0L; most[new] <- most[new] + 1L; number[i, new] <- most[new]
    }
    part <- match(as.integer(colSums(number * 10^((N - 1):0))), as.integer(part_keys))
    if (anyNA(tree) || anyNA(part)) stop("an impossible tree or partition was sampled")
    tabulate((tree - 1L) * nrow(exact) + part, length(exact)) / DRAWS
  }, mc.cores = CORES, mc.preschedule = FALSE)
  if (!all(vapply(freqs, is.numeric, NA))) stop(name, ": ", freqs[[which(!vapply(freqs, is.numeric, NA))[1]]])
  freqs <- array(unlist(freqs), c(dim(exact), RUNS))
  compare <- function(what, e, q) {  # q: a column per run
    big <- e >= 0.002
    z <- (rowMeans(q) - e)[big] / (apply(q, 1, sd)[big] / sqrt(RUNS))
    ratio <- mean(z^2) / ((RUNS - 1) / (RUNS - 3))
    ok <- ratio < 2.5 && max(abs(z)) < 6
    cat(sprintf("%-34s %-22s %s  %5d cells, total variation %.4f, %3d big cells: mean z^2 %.2f, largest |z| %.1f\n", name, what, if (ok) "ok  " else "FAIL",
      length(e), 0.5 * sum(abs(rowMeans(q) - e)), sum(big), ratio, max(abs(z))))
    ok
  }
  K <- vapply(parts, max, 0L)
  all(c(compare("tree and partition", c(exact), matrix(freqs, length(exact))),
    compare("tree", colSums(exact), apply(freqs, c(2, 3), sum)), compare("partition", rowSums(exact), apply(freqs, c(1, 3), sum)),
    compare("number of clusters", as.numeric(tapply(rowSums(exact), K, sum)), apply(freqs, 3, function(q) tapply(rowSums(q), K, sum)))))
}

ok <- c(
  check("fixed concentration", list(nu = 10, lambda = 0.02, kappa = 0.4, concentration = 1.2)),
  check("sampled concentration", list(nu = 10, lambda = 0.02, kappa = 0.4, most_clusters = 3)),
  check("heavy tails, change any node", list(nu = 3, lambda = 0.03, kappa = 1.5, concentration = 0.7), settings = list(change_any_node = TRUE)))
if (!all(ok)) quit(status = 1)
