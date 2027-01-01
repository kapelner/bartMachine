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
# fixed: NULL, or a number per predictor, positive for those exempt from the Dirichlet distribution, whose s_j it is. The others share the rest
sparse_prior <- function(trees, p, draws = 6e6, fixed = NULL) {
  under <- if (is.null(fixed)) seq_len(p) else which(fixed == 0); p <- length(under)
  set.seed(1); g <- seq_len(1000) / 1001; theta <- p * g / (1 - g); theta <- sample(theta, draws, TRUE, g^-0.5)
  ln <- matrix(log(rgamma(draws * p, theta / p + 1)) + log(runif(draws * p)) / (theta / p), draws)  # the logarithms, as the numbers can be as small as exp(-1000)
  if (!is.null(fixed)) {
    largest <- do.call(pmax, lapply(seq_len(p), function(j) ln[, j]))
    ln <- ln - largest - log(rowSums(exp(ln - largest))) + log(1 - sum(fixed))
    every <- matrix(rep(log(fixed), each = draws), draws); every[, under] <- ln; ln <- every; rm(every, largest)
  }
  rules <- unique(unlist(lapply(trees, `[[`, "rules")))
  ratio <- vapply(rules, function(r) { v <- as.integer(strsplit(r, " ")[[1]]); 1 / rowSums(exp(ln[, v[-1], drop = FALSE] - ln[, v[1]])) }, numeric(draws))
  seen <- new.env()
  vapply(trees, function(t) { if (is.null(t$rules)) return(1); key <- paste(sort(t$rules), collapse = "|")
    if (is.null(seen[[key]])) seen[[key]] <- mean(Reduce(`*`, lapply(t$rules, function(r) ratio[, r]))); seen[[key]] }, 0)
}

# The additions to the sampler of 2.3.0 (src/bart_augment.h): the marginal likelihood of a partition of the records into leaves, with the leaf
# values, sigma^2 and the parameters of the addition integrated out. Each returns a function of the leaves; augment is what the engine gets.
leaf_cov <- function(leaves, v) { M <- matrix(0, length(y), length(y)); for (S in leaves) M[S, S] <- M[S, S] + v; M }
ln_dmvnorm <- function(x, Sig) as.numeric(-0.5 * (determinant(Sig)$modulus + t(x) %*% solve(Sig, x)) - length(x) / 2 * log(2 * pi))
over_sigsq <- function(ln_given) integrate(Vectorize(function(ls2) { s2 <- exp(ls2)
  exp(ln_given(s2) + (NU / 2) * log(NU * LAMBDA / 2) - lgamma(NU / 2) - (NU / 2) * ls2 - NU * LAMBDA / (2 * s2)) }), -15, 8, rel.tol = 1e-9)$value
cached <- function(f) { seen <- new.env(); function(leaves) { key <- paste(sort(vapply(leaves, paste, "", collapse = ".")), collapse = "|")
  if (is.null(seen[[key]])) seen[[key]] <- f(leaves); seen[[key]] } }
X_LIN <- c(0.3, -0.1, 0.5, -0.4, 0.2, -0.5); V_LIN <- 0.5
XS <- (X_LIN - mean(X_LIN)) / sd(X_LIN)  # the engine standardizes the linear covariates; the prior N(0, V_LIN) is on their coefficients
GROUP <- c(0L, 0L, 1L, 1L, 2L, 2L); TAU_SCALE_SQ <- 0.1  # tau ~ half-Cauchy(0, sqrt(TAU_SCALE_SQ))
linear_part <- list(augment = list(linear_x = matrix(X_LIN), linear_prior_var = V_LIN),
  exact = cached(function(leaves) over_sigsq(function(s2) ln_dmvnorm(y_trans, diag(s2, 6) + leaf_cov(leaves, SIGSQ_MU) + V_LIN * XS %o% XS))))
tau_prior <- function(lt) exp(0.5 * lt - 0.5 * log(TAU_SCALE_SQ) - log(pi) - log1p(exp(lt) / TAU_SCALE_SQ))  # the density of log(tau^2)
random_intercepts <- list(augment = list(group = GROUP, num_groups = 3, group_scale_sq = TAU_SCALE_SQ),
  exact = cached(function(leaves) { Z <- outer(GROUP, GROUP, "==") * 1
    integrate(Vectorize(function(lt) { t2 <- exp(lt)
      over_sigsq(function(s2) ln_dmvnorm(y_trans, diag(s2, 6) + leaf_cov(leaves, SIGSQ_MU) + t2 * Z)) *
        tau_prior(lt) }), -24, 10, rel.tol = 1e-7)$value }))
CENSORED <- 2L  # its response is only known to be above y[2]
censoring <- list(augment = list(upper = replace(y, CENSORED, Inf)),
  exact = cached(function(leaves) over_sigsq(function(s2) {
    Sig <- diag(s2, 6) + leaf_cov(leaves, SIGSQ_MU); o <- -CENSORED; c <- CENSORED
    k <- solve(Sig[o, o], Sig[o, c]); m <- sum(k * y_trans[o]); v <- Sig[c, c] - sum(k * Sig[o, c])
    ln_dmvnorm(y_trans[o], Sig[o, o]) + pnorm(y_trans[c], m, sqrt(v), lower.tail = FALSE, log.p = TRUE) })))
WEIGHTS <- c(1, 2, 0.5, 0, 3, 1); FIXED_SIGSQ <- 0.05
weighted <- list(augment = list(weights = WEIGHTS, fixed_sigsq = FIXED_SIGSQ),
  exact = cached(function(leaves) { w <- WEIGHTS > 0  # a record of weight 0 tells nothing
    exp(ln_dmvnorm(y_trans[w], diag(FIXED_SIGSQ / WEIGHTS[w]) + leaf_cov(leaves, SIGSQ_MU)[w, w])) }))
# the same with sigma^2 drawn, alone and with each addition whose parameters are drawn given the weights. The marginal likelihood of the records of positive weight
some_weighted <- function(leaves, more = 0) { w <- WEIGHTS > 0
  function(s2) ln_dmvnorm(y_trans[w], diag(s2 / WEIGHTS[w]) + (leaf_cov(leaves, SIGSQ_MU) + more)[w, w]) }
weighted_sigsq <- list(augment = list(weights = WEIGHTS), exact = cached(function(leaves) over_sigsq(some_weighted(leaves))))
weighted_linear <- list(augment = c(linear_part$augment, list(weights = WEIGHTS)),
  exact = cached(function(leaves) over_sigsq(some_weighted(leaves, V_LIN * XS %o% XS))))
weighted_intercepts <- list(augment = c(random_intercepts$augment, list(weights = WEIGHTS)),
  exact = cached(function(leaves) { Z <- outer(GROUP, GROUP, "==") * 1
    integrate(Vectorize(function(lt) { t2 <- exp(lt)
      over_sigsq(some_weighted(leaves, t2 * Z)) * tau_prior(lt) }),
      -24, 10, rel.tol = 1e-7)$value }))
weighted_censoring <- list(augment = list(upper = replace(y, c(CENSORED, which(WEIGHTS == 0)), Inf), weights = WEIGHTS),  # the record of weight 0 is censored too
  exact = cached(function(leaves) over_sigsq(function(s2) {
    c <- CENSORED; o <- setdiff(which(WEIGHTS > 0), c); Sig <- diag(ifelse(WEIGHTS > 0, s2 / WEIGHTS, 0)) + leaf_cov(leaves, SIGSQ_MU)
    k <- solve(Sig[o, o], Sig[o, c]); m <- sum(k * y_trans[o]); v <- Sig[c, c] - sum(k * Sig[o, c])
    ln_dmvnorm(y_trans[o], Sig[o, o]) + pnorm(y_trans[c], m, sqrt(v), lower.tail = FALSE, log.p = TRUE) })))
VAR_SHAPE <- 3; VAR_RATE <- 0.5  # exp(y_trans) / s^2 ~ chi^2_1 with s^2 ~ InvGamma(3, 0.5) in each leaf
variance_leaves <- list(settings = list(log_variance_leaves = TRUE, variance_leaf_shape = VAR_SHAPE, variance_leaf_rate = VAR_RATE),
  exact = cached(function(leaves) exp(sum(vapply(leaves, function(S) { a <- VAR_SHAPE + length(S) / 2
    VAR_SHAPE * log(VAR_RATE) - lgamma(VAR_SHAPE) + lgamma(a) - a * log(VAR_RATE + sum(exp(y_trans[S])) / 2) - length(S) / 2 * log(2 * pi) +
      sum(y_trans[S]) / 2 }, 0)))))
# probit models: the latent variables have the variance 1, and with k = 3 / sqrt(SIGSQ_MU) the leaf values the variance SIGSQ_MU
box <- function(lower, upper, Sig) mvtnorm::pmvnorm(lower, upper, sigma = Sig, algorithm = mvtnorm::Miwa(steps = 256))[1]
Y01 <- as.integer(y > 0)
probit_linear <- list(augment = list(linear_x = matrix(X_LIN), linear_prior_var = V_LIN), y = Y01,
  settings = list(classification = TRUE, k = 3 / sqrt(SIGSQ_MU)),
  exact = cached(function(leaves) box(ifelse(Y01 == 1, 0, -Inf), ifelse(Y01 == 1, Inf, 0), diag(6) + leaf_cov(leaves, SIGSQ_MU) + V_LIN * XS %o% XS)))
# a sampled k in a probit model, the default of binary classification: given the variance v of the leaf values the leaves are independent, each the integral of
# prod pnorm(+-mu) over mu ~ N(0, v), and v ~ InvGamma(shape, rate) is integrated out
probit_sampled_k <- function(shape, rate) list(y = Y01, settings = list(classification = TRUE, sample_k = TRUE, leaf_var_shape = shape, leaf_var_rate = rate),
  exact = cached(function(leaves) integrate(Vectorize(function(lv) { sd <- exp(lv / 2)
    prod(vapply(leaves, function(S) integrate(function(u) dnorm(u) * pnorm(sd * u)^sum(Y01[S] == 1) * pnorm(-sd * u)^sum(Y01[S] == 0), -9, 9, rel.tol = 1e-9)$value, 0)) *
      exp(-shape * lv - rate * exp(-lv)) }), -10, 10, rel.tol = 1e-8)$value))
LEVEL <- c(0L, 1L, 1L, 2L, 0L, 2L); CUT_VAR <- 1  # three levels: c_1 = 0, c_2 = exp(d), d ~ N(0, 1)
ordinal <- list(augment = list(level = LEVEL, num_levels = 3, cut_prior_var = CUT_VAR), y = as.integer(LEVEL > 0),
  settings = list(classification = TRUE, k = 3 / sqrt(SIGSQ_MU)),
  exact = cached(function(leaves) { Sig <- diag(6) + leaf_cov(leaves, SIGSQ_MU)
    integrate(Vectorize(function(d) { cuts <- c(-Inf, 0, exp(d), Inf); box(cuts[LEVEL + 1], cuts[LEVEL + 2], Sig) * dnorm(d, 0, sqrt(CUT_VAR)) }),
      -7, 7, rel.tol = 1e-8)$value }))

# the cloglog link: T_i ~ Exp(lambda) with lambda ~ Gamma(A, B) in each leaf (one tree: A = 1 / 1.5^2 + 1/2, B = 1 / 1.5^2), level k when
# exp(c_k) < T <= exp(c_(k+1)); per leaf the class probabilities exp(-e^c_k lambda) - exp(-e^c_(k+1) lambda) are integrated over lambda, then the
# product over the leaves over the cutpoint d
CLOGLOG_SHAPE <- 1 / 1.5^2 + 0.5; CLOGLOG_RATE <- 1 / 1.5^2
ordinal_cloglog <- list(augment = list(level = LEVEL, num_levels = 3, cut_prior_var = CUT_VAR, ordinal_link = 1), y = as.integer(LEVEL > 0),
  settings = list(classification = TRUE),
  exact = cached(function(leaves) {
    leaf_mass <- function(S, e) integrate(Vectorize(function(ll) { lam <- exp(ll)
      prod(exp(-e[LEVEL[S] + 1] * lam) - exp(-e[LEVEL[S] + 2] * lam)) * dgamma(lam, CLOGLOG_SHAPE, CLOGLOG_RATE) * lam }), -30, 8, rel.tol = 1e-9)$value
    integrate(Vectorize(function(d) { e <- c(0, 1, exp(exp(d)), Inf)  # exp of the cutpoints -Inf, 0, exp(d), Inf
      prod(vapply(leaves, leaf_mass, 0, e = e)) * dnorm(d, 0, sqrt(CUT_VAR)) }), -7, 7, rel.tol = 1e-8)$value }))

# quantile BART (src/bart_quantile.h): errors with the density q (1 - q) / s exp(-rho(e) / s), rho the check loss. The latent weights are integrated out, as this density
# has them integrated out; the leaf values in closed form (between two responses rho is linear in the leaf value, so the integrand is a piece of a normal density);
# s, and the coefficient of a linear part, on a fine grid. The prior: s ~ InvGamma(nu / 2, c s_0 / 2) with c = nu lambda the chi^2 quantile the engine gets and
# s_0 = phi(Phi^-1(q)) for its sample_var_y = 1; the scaled response is shifted by its sample quantile.
quantile_errors <- function(q, linear = FALSE) {
  r <- y_trans - quantile(y_trans, q, names = FALSE)
  ls <- seq(-9, 7, by = 0.05); beta <- if (linear) seq(-5, 5, by = 0.005) else 0
  grid <- expand.grid(s = exp(ls), beta = beta)
  a0 <- NU / 2; b0 <- NU * LAMBDA * dnorm(qnorm(q)) / 2
  ln_prior <- a0 * log(b0) - lgamma(a0) - a0 * log(grid$s) - b0 / grid$s + if (linear) dnorm(grid$beta, 0, sqrt(V_LIN), log = TRUE) else 0
  sd <- sqrt(SIGSQ_MU); seen <- new.env()
  ln_leaf <- function(S) {  # the logarithm of the integral over the value of a leaf with the records S, for every point of the grid
    key <- paste(S, collapse = " ")
    if (is.null(seen[[key]])) {
      e <- vapply(S, function(i) r[i] - grid$beta * XS[i], numeric(nrow(grid))); dim(e) <- c(nrow(grid), length(S))
      if (ncol(e) > 1) e <- matrix(e[order(row(e), e)], nrow(e), byrow = TRUE)  # every row in increasing order
      total <- 0
      for (below in 0:ncol(e)) {  # leaf values with so many of the responses below them
        lower <- if (below == 0) -Inf else e[, below]; upper <- if (below == ncol(e)) Inf else e[, below + 1]
        slope <- ((1 - q) * below - q * (ncol(e) - below)) / grid$s  # of the loss in the leaf value
        constant <- (q * (if (below < ncol(e)) rowSums(e[, (below + 1):ncol(e), drop = FALSE]) else 0) -
          (1 - q) * (if (below > 0) rowSums(e[, seq_len(below), drop = FALSE]) else 0)) / grid$s
        z1 <- (lower + slope * SIGSQ_MU) / sd; z2 <- (upper + slope * SIGSQ_MU) / sd
        flip <- z1 > 0; t1 <- ifelse(flip, -z2, z1); t2 <- ifelse(flip, -z1, z2)
        big <- pnorm(t2, log.p = TRUE); small <- pnorm(t1, log.p = TRUE)
        total <- total + exp(-constant + slope^2 * SIGSQ_MU / 2 + big + log1p(-exp(pmin(small - big, 0))))
      }
      seen[[key]] <- log(total) + length(S) * log(q * (1 - q) / grid$s)
    }
    seen[[key]]
  }
  list(augment = c(list(quantile = q), if (linear) list(linear_x = matrix(X_LIN), linear_prior_var = V_LIN)),
    exact = cached(function(leaves) sum(exp(ln_prior + Reduce(`+`, lapply(leaves, ln_leaf))))))
}

check <- function(name, o = list(), X = X0, settings = list(), mh = c(2.5, 2.5) / 9) {
  if (!grepl(Sys.getenv("ONLY", ""), name)) return(TRUE)
  trees <- enumerate(X, seq_along(y), 0, integer(0), o)
  exact <- vapply(trees, function(t) t$w * (if (is.null(o$exact)) marginal_likelihood(t$leaves, o$leaf_var) else o$exact(t$leaves)), 0)
  names(exact) <- vapply(trees, `[[`, "", "key")
  if (isTRUE(o$sparse)) exact <- exact * sparse_prior(trees, ncol(X), fixed = o$fixed)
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
  if (!is.null(o$fixed)) s$fixed_split_probs <- o$fixed
  if (!is.null(o$leaf_var)) s <- c(s, list(sample_k = TRUE, leaf_var_shape = o$leaf_var[1], leaf_var_rate = o$leaf_var[2]))
  s <- modifyList(s, as.list(o$settings))
  response <- if (is.null(o$y)) y else o$y
  freqs <- do.call(rbind, parallel::mclapply(seq_len(RUNS), function(run) {
    s$seed <- as.integer(Sys.getenv("SEED0", "0")) + run
    f <- engine$bart_forest_arrays_cpp((if (is.null(o$augment)) engine$bart_build_cpp(X, response, s, 1L, FALSE, FALSE) else
      engine$bart_build_augmented_cpp(X, response, s, o$augment, 1L, FALSE, FALSE))$forest)  # the arrays, also of a forest held as compact bytes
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
# Two-valued predictors only: no predictor can split again below a split on it, so the draws of the sparse prior before one that can split (Chain::sample_failed_picks) are many, and
# often so many that it adds their expected numbers instead of drawing them. Both checks fail without these draws, and without the expected numbers alone. Two such predictors are no
# check: by symmetry the frequencies stay right without the draws
X3v <- cbind(c(0, 0, 0, 1, 1, 1), c(0, 1, 0, 1, 0, 1), c(0, 0, 1, 1, 1, 0))
X4v <- cbind(X3v, c(0, 1, 1, 0, 0, 0))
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
  check("sparse, three two-valued predictors", X = X3v, o = list(sparse = TRUE)),
  check("sparse, two-valued predictors, change any node", X = X3v, o = list(sparse = TRUE), settings = any_node),
  # predictors exempt from the sparse prior, as the treatment of a causal model can be
  check("exempt from sparse: one of three", X = X3, o = list(sparse = TRUE, fixed = c(0, 0, 0.3))),
  check("exempt from sparse: two of four, two-valued", X = X4v, o = list(sparse = TRUE, fixed = c(0.2, 0, 0, 0.1))),
  check("exempt from sparse: one of four, two-valued", X = X4v, o = list(sparse = TRUE, fixed = c(0.3, 0, 0, 0))),
  check("exempt from sparse: a large share", X = X4v, o = list(sparse = TRUE, fixed = c(0.9, 0, 0, 0)), settings = any_node),
  check("exempt from sparse: constraints", X = X3, o = list(sparse = TRUE, fixed = c(0, 0.3, 0), groups = list(c(1, 2), c(1, 3)))),
  check("sampled k", o = list(leaf_var = c(3, 0.3))),  # rate 2 SIGSQ_MU: centred on k, the prior of classification since 2.3.0
  check("sampled k, a wide prior", o = list(leaf_var = c(1, 0.05))),
  check("linear part", o = linear_part),
  check("linear part, change any node", o = linear_part, settings = any_node),
  check("random intercepts", o = random_intercepts),
  check("right censoring", o = censoring),
  check("weighted leaves (fixed weights, one 0)", o = weighted),
  check("weighted leaves, change any node", o = weighted, settings = any_node),
  check("weights, sigma^2 drawn", o = weighted_sigsq),
  check("weights, sigma^2 drawn, change any node", o = weighted_sigsq, settings = any_node),
  check("weights, sigma^2 drawn, linear part", o = weighted_linear),
  check("weights, sigma^2 drawn, random intercepts", o = weighted_intercepts),
  check("weights, sigma^2 drawn, censoring", o = weighted_censoring),
  check("variance leaves", o = variance_leaves),
  check("variance leaves, change any node", o = variance_leaves, settings = any_node),
  check("probit with a linear part", o = probit_linear),
  check("probit with a sampled k", o = probit_sampled_k(3, 2)),
  check("probit with a sampled k, a wide prior", o = probit_sampled_k(1, 0.5)),
  check("ordinal, three levels", o = ordinal),
  check("ordinal, cloglog link", o = ordinal_cloglog),
  check("ordinal, cloglog link, change any node", o = ordinal_cloglog, settings = any_node),
  check("quantile 0.5", o = quantile_errors(0.5)),
  check("quantile 0.05", o = quantile_errors(0.05)),
  check("quantile 0.9, change any node", o = quantile_errors(0.9), settings = any_node),
  check("quantile 0.2 with a linear part", o = quantile_errors(0.2, linear = TRUE)))
quit(status = as.integer(!all(ok)))
