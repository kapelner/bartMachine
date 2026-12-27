#!/usr/bin/env Rscript
# Does the multinomial probit sampler (src/bart_multinomial.cpp) have the right stationary distribution? A sibling of
# calibration/stationarity/exact_check.R. One tree per utility on 6 records whose one predictor has two distinct values, so
# every tree is a stump or the one split, and the posterior of the trees (with the leaf values, the latent utilities and, for the
# full covariance, Sigma integrated out) can be computed without the engine: by Monte Carlo over the prior of the leaf values (and
# of Sigma), with the class probabilities as one-dimensional integrals on a fine grid. Compared, over independent runs of the
# engine: the posterior probabilities of the 2^D tree structures, the posterior means of the class probabilities at both
# predictor values and, for the full covariance, of Sigma[1, 2] and Sigma[2, 2].
# ONLY (environment): a regular expression of the checks to run; SEED0 / EXACT_SEED0: offsets of the seeds of the chains / of the prior draws.
# Usage: Rscript exact_check_multiclass.R <library> [runs = 16] [draws per run = 100000] [prior draws = 1000000]
args <- commandArgs(trailingOnly = TRUE)
engine <- loadNamespace("bartMachine", lib.loc = c(args[1], .libPaths()))
RUNS <- if (length(args) > 1) as.integer(args[2]) else 16L
DRAWS <- if (length(args) > 2) as.integer(args[3]) else 100000L
PRIOR_DRAWS <- if (length(args) > 3) as.numeric(args[4]) else 1e6
CORES <- as.integer(Sys.getenv("CORES", "4"))
ALPHA <- 0.95; BETA <- 2; SIGMA_MU <- 1  # leaf values ~ N(0, SIGMA_MU^2): k = 3 / SIGMA_MU with one tree
GAMMA_VARIANCE <- 0.25; PHI_DF <- 4; PHI_SCALE <- 1.5  # the defaults for K = 3: Phi ~ inverse gamma(PHI_DF / 2, PHI_SCALE / 2)

X <- matrix(c(0.1, 0.1, 0.1, 0.9, 0.9, 0.9), ncol = 1)
y <- c(0L, 0L, 1L, 2L, 2L, 1L)  # classes a, b, c coded 0, 1, 2; with a full covariance c is the reference
group <- c(1, 1, 1, 2, 2, 2)

H <- 0.05  # the step of the grids of the one-dimensional integrals (midpoint rule)

# P(class k | utilities g) for N draws, all K at once: g is N x K (Sigma = I), on a grid around the largest utility
independent_p <- function(g) {
  t <- seq(-9 + H / 2, 9, by = H)
  u <- outer(apply(g, 1, max), t, "+")
  cdf <- lapply(seq_len(ncol(g)), function(j) pnorm(u - g[, j]))
  sapply(seq_len(ncol(g)), function(k) rowSums(dnorm(u - g[, k]) * Reduce(`*`, cdf[-k])) * H)
}

# The same with a full covariance: g is N x 2 (utilities of a and b; c, the reference, has 0), Sigma = [1, gamma; gamma, phi + gamma^2]
correlated_p <- function(g, gamma, phi) {
  s2 <- sqrt(phi)
  above <- outer(g[, 1] * 0, seq(H / 2, 14, by = H), "+")  # W_a > 0
  below <- -above                                           # W_a < 0
  pa <- rowSums(dnorm(above - g[, 1]) * pnorm((above - g[, 2] - gamma * (above - g[, 1])) / s2)) * H  # W_b < W_a
  pc <- rowSums(dnorm(below - g[, 1]) * pnorm(-(g[, 2] + gamma * (below - g[, 1])) / s2)) * H        # W_b < 0
  cbind(pa, 1 - pa - pc, pc)
}

# Exact (up to Monte Carlo error): the posterior of the structures and the posterior expectations, from prior draws in 10
# independent batches, whose spread gives the error. The value of a stump and of the left leaf of a split share a draw (both are
# N(0, SIGMA_MU^2) and only one of them exists), so the class probabilities at the first predictor value do not depend on the structure.
exact_side <- function(full) {
  D <- if (full) 2 else 3
  structures <- as.matrix(expand.grid(rep(list(0 : 1), D)))  # 1: the tree splits
  prior <- apply(structures, 1, function(s) prod(ifelse(s == 1, ALPHA, 1 - ALPHA)))
  chunk <- 10000
  batches <- lapply(1 : 10, function(b) {
    set.seed(as.integer(Sys.getenv("EXACT_SEED0", "0")) + b)
    acc <- 0
    for (c0 in seq_len(ceiling(PRIOR_DRAWS / 10 / chunk))) {
      mu1 <- matrix(rnorm(chunk * D, 0, SIGMA_MU), chunk)  # the stump or the left leaf
      mu2 <- matrix(rnorm(chunk * D, 0, SIGMA_MU), chunk)  # the right leaf
      if (full) {
        gamma <- rnorm(chunk, 0, sqrt(GAMMA_VARIANCE))
        phi <- 1 / rgamma(chunk, PHI_DF / 2, rate = PHI_SCALE / 2)
      }
      probs <- function(g) if (full) correlated_p(g, gamma, phi) else independent_p(g)
      p1 <- probs(mu1)
      l1 <- Reduce(`*`, lapply(which(group == 1), function(i) p1[, y[i] + 1]))
      m <- t(vapply(seq_len(nrow(structures)), function(si) {
        s <- structures[si, ]
        p2 <- probs(sapply(1 : D, function(d) if (s[d] == 1) mu2[, d] else mu1[, d]))
        like <- l1 * Reduce(`*`, lapply(which(group == 2), function(i) p2[, y[i] + 1]))
        c(like = sum(like), p1 = colSums(like * p1), p2 = colSums(like * p2),
          s12 = if (full) sum(like * gamma) else 0, s22 = if (full) sum(like * (phi + gamma^2)) else 0)
      }, numeric(9)))
      acc <- acc + m
    }
    w <- prior * acc[, "like"]
    c(setNames(w / sum(w), apply(structures, 1, paste, collapse = "")),
      colSums(prior * acc[, -1]) / sum(w))
  })
  do.call(rbind, batches)
}

engine_side <- function(full) {
  D <- if (full) 2 else 3
  s <- list(classification = TRUE, num_trees = 1L, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA, beta = BETA,
    k = 3 / SIGMA_MU, nu = 3, chisq_quantile = 1, sample_var_y = 1, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9,
    dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = DRAWS)
  runs <- parallel::mclapply(seq_len(RUNS), function(run) {
    s$seed <- as.integer(Sys.getenv("SEED0", "0")) + run
    fit <- engine$bart_multiclass_build_cpp(X, y, s, 3L, if (full) "probit" else "probit_independent", integer(0), -1L, list(), 1L, FALSE)
    split <- sapply(fit$forests, function(f) diff(f$tree_start) == 3L) * 1L  # a sample's tree has 3 nodes if it splits
    key <- apply(split, 1, paste, collapse = "")
    structures <- apply(as.matrix(expand.grid(rep(list(0 : 1), D))), 1, paste, collapse = "")
    freq <- vapply(structures, function(k) mean(key == k), 0)
    p <- engine$bart_multiclass_probabilities_cpp(fit, matrix(c(0.1, 0.9), ncol = 1), 500L, 1L, FALSE)$mean
    c(freq, p1 = p[1, ], p2 = p[2, ], s12 = if (full) mean(fit$covariances[1, 2, ]) else 0,
      s22 = if (full) mean(fit$covariances[2, 2, ]) else 0)
  }, mc.cores = CORES, mc.preschedule = FALSE)
  do.call(rbind, runs)
}

check <- function(name, full) {
  if (!grepl(Sys.getenv("ONLY", ""), name)) return(TRUE)
  exact <- exact_side(full)
  chains <- engine_side(full)
  stopifnot(ncol(exact) == ncol(chains))
  keep <- apply(exact, 2, sd) > 0 | colMeans(exact) > 0
  keep <- keep & !(colnames(chains) %in% c("s12", "s22") & !full)
  e <- colMeans(exact)[keep]
  e_se <- apply(exact, 2, sd)[keep] / sqrt(nrow(exact))
  m <- colMeans(chains)[keep]
  m_se <- apply(chains, 2, sd)[keep] / sqrt(nrow(chains))
  z <- (m - e) / sqrt(e_se^2 + m_se^2)
  ok <- mean(z^2) < 2.5 && max(abs(z)) < 5
  cat(sprintf("\n%s: %s  mean z^2 %.2f, largest |z| %.2f\n", name, if (ok) "ok" else "FAIL", mean(z^2), max(abs(z))))
  print(data.frame(quantity = names(e), exact = signif(e, 5), exact_se = signif(e_se, 2), engine = signif(m, 5), engine_se = signif(m_se, 2),
    z = round(z, 2)), row.names = FALSE)
  ok
}

ok <- c(check("Sigma = I, 3 forests", FALSE), check("full Sigma, 2 forests and the reference class", TRUE))
quit(status = as.integer(!all(ok)))
