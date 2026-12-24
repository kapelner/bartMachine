#!/usr/bin/env Rscript
# Does the sampler of the soft trees (bartMachine/src/bart_soft.cpp) have the right stationary distribution? On 8 records the posterior is computed without a
# Markov chain: trees, bandwidths, split probabilities, sigma^2 and the leaf variance are drawn from their prior by the R code below, which shares nothing with
# the engine, and weighted by the marginal likelihood of the response, a dense n x n normal density with all leaf values integrated out. Its weighted means are
# compared with the averages of independent long chains. With one tree this checks grow, prune, change, the bandwidth step and sigma^2; with two and three also
# the backfitting and the joint draw of the leaf values, on which the next tree's residuals depend; prior_only checks the Metropolis-Hastings ratios alone.
# Usage: R_LIBS=<library> Rscript exact_check.R [draws from the prior = 2e6] [runs = 24] [iterations per run = 100000]
# ONLY: a regular expression of the checks to run. SEED0: added to the seeds.
suppressMessages(library(bartMachine))
args <- as.numeric(commandArgs(trailingOnly = TRUE))
PRIOR_DRAWS <- if (length(args) > 0) args[1] else 2e6
RUNS <- if (length(args) > 1) args[2] else 24
ITERATIONS <- if (length(args) > 2) args[3] else 1e5
SEED0 <- as.integer(Sys.getenv("SEED0", "0"))
CORES <- as.integer(Sys.getenv("BARTMACHINE_THREADS", "4"))
set_bart_machine_num_cores(CORES, verbose = FALSE)

X <- cbind(c(0, 0.1, 0.25, 0.4, 0.55, 0.7, 0.85, 1), c(0.6, 0, 0.9, 0.15, 0.45, 1, 0.3, 0.75)) # already on the unit scale (quantile_scale = FALSE)
y <- c(-1, -0.7, 0.4, 0.2, 1.5, 0.8, -0.2, -0.3)
y_trans <- (y - min(y)) / diff(range(y)) - 0.5
N <- length(y); P <- ncol(X)
ALPHA <- 0.95; BETA <- 0.5; NU <- 3; LAMBDA <- 0.03; TAU <- 0.1
QUANTILE <- 0.584374374155184 # chisq_quantile; lambda = quantile / nu * sample_var_y

# ---- the reference: draws from the prior ----
# a tree as its N x leaves matrix of weights, with its number of leaves, the root's rule and its counts of splits
draw_tree <- function(tau, probs) {
  W <- NULL; splits <- integer(P); root <- c(0, NaN)
  below <- function(w, depth, low, high) {
    if (runif(1) >= ALPHA / (1 + depth)^BETA) { W <<- cbind(W, w); return(invisible()) }
    j <- if (runif(1) < probs[1]) 1L else 2L
    cut <- runif(1, low[j], high[j])
    if (depth == 0) root <<- c(j, cut)
    splits[j] <<- splits[j] + 1L
    left <- 1 / (1 + exp((X[, j] - cut) / tau))
    h <- high; h[j] <- cut; l <- low; l[j] <- cut
    below(w * left, depth + 1, low, h)
    below(w * (1 - left), depth + 1, l, high)
  }
  below(rep(1, N), 0, c(0, 0), c(1, 1))
  list(W = W, splits = splits, root = root)
}
theta_grid <- local({ s <- seq_len(1000) / 1001; list(theta = P * s / (1 - s), weight = s^-0.5) }) # theta / (theta + P) ~ Beta(1/2, 1) on the grid
statistics <- c("leaves", "one_leaf", "two_leaves", "three_leaves", "bandwidth", "small_bandwidth", "root_on_1", "root_cut_below_half", "splits_on_1", "sigsq", "f3", "f5", "f3_f5", "f5_squared")

reference <- function(m, sigsq_mu, sparse, sample_k, k_rate, prior_only, fixed_sigsq, draws, seed) {
  set.seed(seed)
  out <- matrix(0, draws, length(statistics) + 1)
  for (d in seq_len(draws)) {
    probs <- if (sparse) { g <- rgamma(P, sample(theta_grid$theta, 1, prob = theta_grid$weight) / P); if (sum(g) > 0) g / sum(g) else as.numeric(seq_len(P) == sample(P, 1)) } else rep(1 / P, P)
    s2 <- if (is.null(fixed_sigsq)) NU * LAMBDA / rchisq(1, NU) else fixed_sigsq
    s2_mu <- if (sample_k) 1 / rgamma(1, 3, rate = k_rate) else sigsq_mu
    tau <- rexp(m, 1 / TAU)
    trees <- lapply(tau, draw_tree, probs = probs)
    K <- 0
    for (t in trees) K <- K + tcrossprod(t$W)
    K <- s2_mu * K
    V <- K + diag(s2, N)
    R <- chol(V)
    z <- backsolve(R, y_trans, transpose = TRUE)
    lw <- if (prior_only) 0 else -sum(log(diag(R))) - 0.5 * sum(z^2)
    # f given everything else is normal: its moments instead of draws of it
    if (prior_only) { mean_f <- rep(0, N); var_f <- K } else { A <- backsolve(R, K, transpose = TRUE); mean_f <- drop(crossprod(A, z)); var_f <- K - crossprod(A) }
    L <- ncol(trees[[1]]$W); root <- trees[[1]]$root
    out[d, ] <- c(L, L == 1, L == 2, L == 3, tau[1], tau[1] < 0.03, root[1] == 1, root[1] > 0 && root[2] < 0.5, trees[[1]]$splits[1], s2, mean_f[3], mean_f[5],
      mean_f[3] * mean_f[5] + var_f[3, 5], mean_f[5]^2 + var_f[5, 5], lw)
  }
  out
}

# ---- the chains ----
chains <- function(m, sigsq_mu, sparse, sample_k, k_rate, prior_only, fixed_sigsq) {
  k <- 0.5 / sqrt(sigsq_mu * m)
  out <- NULL
  for (run in seq_len(RUNS)) {
    settings <- list(classification = FALSE, num_trees = m, num_burn_in = 1000L, thin = 5L, num_cuts = 0L, alpha = ALPHA, beta = BETA, k = k, nu = NU, chisq_quantile = QUANTILE,
      sample_var_y = LAMBDA * NU / QUANTILE, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, sparse = sparse,
      sample_k = sample_k, leaf_var_shape = 3, leaf_var_rate = k_rate, num_chains = CORES, num_samples = as.integer(CORES * ITERATIONS / 5), seed = as.integer(1000 * m + run + SEED0))
    fit <- bartMachine:::bart_soft_build_cpp(X, y, settings, list(bandwidth_mean = TAU, quantile_scale = FALSE, prior_only = prior_only, fixed_sigsq = fixed_sigsq), CORES, FALSE, FALSE)
    f <- fit$forest
    first <- seq(1, length(f$bandwidth), by = m) # tree 1 of every sample; the trees are exchangeable
    start <- f$soft_tree_start[first] + 1; end <- f$soft_tree_start[first + 1]
    L <- (end - start + 2) / 2
    root <- f$soft_split_attribute[start]; cut <- f$soft_value[start]
    on_1 <- c(0, cumsum(f$soft_split_attribute == 0)); splits <- on_1[end + 1] - on_1[start]
    draws <- (bartMachine:::bart_soft_posterior_cpp(f, X[c(3, 5), ], FALSE, CORES) - min(y)) / diff(range(y)) - 0.5
    s2 <- fit$kept_sigsqs / diff(range(y))^2
    # f and sigma^2 in the order of the sampler: s2 is drawn after the trees, so all are draws of the same posterior
    b <- f$bandwidth[first]
    all <- cbind(L, L == 1, L == 2, L == 3, b, b < 0.03, root == 0, root >= 0 & cut < 0.5, splits, s2, draws[1, ], draws[2, ], draws[1, ] * draws[2, ], draws[2, ]^2)
    chain <- rep(seq_len(CORES), each = nrow(all) / CORES)
    out <- rbind(out, rowsum(all, chain) / (nrow(all) / CORES))
  }
  out
}

check <- function(name, m = 1L, sigsq_mu = 0.1, sparse = FALSE, sample_k = FALSE, k_rate = 0.2, prior_only = FALSE, fixed_sigsq = NULL) {
  if (!grepl(Sys.getenv("ONLY", "."), name)) return(invisible())
  pieces <- parallel::mclapply(seq_len(CORES), function(i) reference(m, sigsq_mu, sparse, sample_k, k_rate, prior_only, fixed_sigsq, ceiling(PRIOR_DRAWS / CORES), 100 * m + i + SEED0), mc.cores = CORES)
  r <- do.call(rbind, pieces)
  w <- exp(r[, ncol(r)] - max(r[, ncol(r)])); w <- w / sum(w)
  exact <- drop(crossprod(w, r[, seq_along(statistics)]))
  se_exact <- sqrt(vapply(seq_along(statistics), function(j) sum(w^2 * (r[, j] - exact[j])^2), 0))
  means <- chains(as.integer(m), sigsq_mu, sparse, sample_k, k_rate, prior_only, fixed_sigsq)
  got <- colMeans(means); se <- apply(means, 2, sd) / sqrt(nrow(means))
  if (prior_only || !is.null(fixed_sigsq)) { j <- match("sigsq", statistics); got[j] <- exact[j]; se[j] <- NA } # sigma^2 is not that of the posterior then
  z <- (got - exact) / sqrt(se^2 + se_exact^2)
  cat(sprintf("\n%s (effective sample size of the reference: %.0f)\n", name, 1 / sum(w^2)))
  print(data.frame(statistic = statistics, exact = signif(exact, 5), chains = signif(got, 5), se = signif(sqrt(se^2 + se_exact^2), 2), z = round(z, 2)), row.names = FALSE)
  cat(sprintf("RESULT %s: mean z^2 %.2f, largest |z| %.2f\n", name, mean(z^2, na.rm = TRUE), max(abs(z), na.rm = TRUE)))
}
check("prior only", prior_only = TRUE, fixed_sigsq = 0.05)
check("one tree, sigma^2 fixed", fixed_sigsq = 0.05)
check("one tree")
check("one tree, small leaf variance", sigsq_mu = 0.02)
check("two trees", m = 2L, sigsq_mu = 0.05)
check("three trees", m = 3L, sigsq_mu = 0.03)
check("two trees, sparse", m = 2L, sigsq_mu = 0.05, sparse = TRUE)
check("two trees, sample_k", m = 2L, sigsq_mu = 0.05, sample_k = TRUE)
