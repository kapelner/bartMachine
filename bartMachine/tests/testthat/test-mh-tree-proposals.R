# The Metropolis-Hastings tree proposals (grow, prune, change) must leave the posterior over trees invariant. On a
# one-tree problem with 6 records the posterior over the partitions of the records that a tree induces is computed
# exactly, by enumerating every tree under the tree prior of Chipman et al. (a node splits with probability
# alpha (1 + depth)^-beta if it can be split, so a leaf that cannot be split has prior factor 1) and integrating the
# leaf means and sigma^2 out, and compared with the sampler's draws. Records 5 and 6 are tied on both predictors, so
# trees have leaves with one record and a leaf with two records that cannot be split. Before 1.4.5 the grow and prune
# ratios counted all leaves, left out P(PRUNE) / P(GROW) (wrong at a stump and with unequal mh_prob_steps) and the
# prior gave unsplittable leaves the factor 1 - alpha (1 + depth)^-beta: the total variation distance to the
# posterior was 0.18 (0.20 with unequal mh_prob_steps) in the exact-prior check of calibration/sbc_leafcount/ in the
# repository, and with the fix it is 0.004 there (2 million draws).

mh_exact_partition_posterior <- function(X, y_trans, alpha, beta, sigsq_mu, nu, lambda) {
  Xm <- as.matrix(X)
  key <- function(leaves) paste(sort(vapply(leaves, function(s) paste(s, collapse = "."), "")), collapse = "|")
  enum <- function(S, d) {
    ps <- alpha / (1 + d)^beta
    splittable <- which(apply(Xm[S, , drop = FALSE], 2, function(col) length(unique(col)) >= 2))
    growable <- length(S) >= 2 && length(splittable) > 0
    out <- list(list(leaves = list(S), w = if (growable) 1 - ps else 1))
    if (!growable) return(out)
    for (j in splittable) {
      vals <- sort(unique(Xm[S, j])); vals <- vals[-length(vals)]
      for (v in vals) {
        w_rule <- ps / (length(splittable) * length(vals))
        for (a in enum(S[Xm[S, j] <= v], d + 1)) for (b in enum(S[Xm[S, j] > v], d + 1))
          out[[length(out) + 1]] <- list(leaves = c(a$leaves, b$leaves), w = w_rule * a$w * b$w)
      }
    }
    out
  }
  trees <- enum(seq_len(nrow(Xm)), 0)
  prior <- tapply(vapply(trees, `[[`, 0, "w"), vapply(trees, function(t) key(t$leaves), ""), sum)
  marg_lik <- function(k) {
    leaves <- lapply(strsplit(strsplit(k, "|", fixed = TRUE)[[1]], ".", fixed = TRUE), as.integer)
    f <- function(ls2) vapply(ls2, function(l) {
      s2 <- exp(l)
      ll <- sum(vapply(leaves, function(S) {
        yy <- y_trans[S]; Sig <- diag(s2, length(yy)) + sigsq_mu
        as.numeric(-0.5 * (length(yy) * log(2 * pi) + determinant(Sig)$modulus + t(yy) %*% solve(Sig, yy)))
      }, 0))
      # inverse gamma(nu / 2, nu lambda / 2) density of sigma^2, times the Jacobian of log sigma^2
      exp(ll + (nu / 2) * log(nu * lambda / 2) - lgamma(nu / 2) - (nu / 2) * l - nu * lambda / (2 * s2))
    }, 0)
    integrate(f, -25, 10, rel.tol = 1e-10)$value
  }
  post <- prior * vapply(names(prior), marg_lik, 0)
  list(prior = prior, posterior = post / sum(post))
}

mh_sampled_partition_freqs <- function(X, y, levels, ...) {
  m <- bartMachine(X, y, num_trees = 1, num_chains = 1L, verbose = FALSE, ...)
  draws <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
  keys <- apply(draws, 2, function(v) {
    g <- split(seq_along(v), match(v, unique(v)))
    paste(sort(vapply(g, function(s) paste(s, collapse = "."), "")), collapse = "|")
  })
  as.numeric(table(factor(keys, levels = levels))) / length(keys)
}

test_that("the tree proposals leave the exact posterior over trees invariant (one tree, enumerable)", {
  skip_on_cran()
  X <- data.frame(x1 = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.5), x2 = c(0.6, 0.2, 0.9, 0.1, 0.4, 0.4))
  y <- c(-1.0, 0.4, 0.2, 1.5, -0.6, -0.3)
  alpha <- 0.95; beta <- 0.5; sig_sq_est <- 0.5
  # the model's priors on the transformed scale: y_trans in [-0.5, 0.5], sigsq_mu = (0.5 / (k sqrt(num_trees)))^2 with
  # k = 2, nu = 3, lambda = qchisq(1 - q, nu) / nu * sig_sq_est / range(y)^2 with q = 0.9
  y_range <- max(y) - min(y)
  y_trans <- (y - min(y)) / y_range - 0.5
  exact <- mh_exact_partition_posterior(X, y_trans, alpha, beta, sigsq_mu = 0.0625, nu = 3,
    lambda = qchisq(0.1, 3) / 3 * sig_sq_est / y_range^2)
  # the prior is the law of the generative process, so it is normalised
  expect_equal(sum(exact$prior), 1, tolerance = 1e-12)
  for (mh in list(c(2.5, 2.5, 4) / 9, c(0.4, 0.2, 0.4))) {
    freqs <- mh_sampled_partition_freqs(X, y, names(exact$posterior), alpha = alpha, beta = beta, sig_sq_est = sig_sq_est,
      mh_prob_steps = mh, num_burn_in = 500, num_samples = 40000, seed = 31, sparse = FALSE) #the exact posterior has fixed split weights
    expect_equal(sum(freqs), 1)   # every sampled partition is a possible one
    tv <- 0.5 * sum(abs(freqs - exact$posterior))
    # with these seeded 40,000 draws of a slowly mixing one-tree chain the distance is 0.025 and 0.057 (Monte Carlo
    # error: pooled over 8 runs of 100,000 draws, default mh_prob_steps, it is 0.007); the sampler before 1.4.5 gave 0.17
    # for both
    expect_lt(tv, 0.1)
  }
})
