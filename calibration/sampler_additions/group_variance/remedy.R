#!/usr/bin/env Rscript
# Why tau^2 mixes slowly near 0, and would parameter expansion help? Without BART: y - f and the noise variance 1 are known, 100 groups of 5 records and others.
# Chains as in the study (4 of 250 draws after 250). "engine": the sweep of R/src/bart_augment.cpp (b, aux, tau^2) for each prior. "expanded": b_g = xi eta_g,
# xi ~ N(0, A^2), eta_g ~ N(0, v), v ~ InvGamma(1/2, 1/2), so that |xi| sqrt(v) is half-Cauchy(0, A) (Gelman 2006): the same model, three conjugate draws.
# Nothing of it is in the package. Usage: Rscript remedy.R OUT.csv [data sets = 100]
args <- commandArgs(trailingOnly = TRUE); M <- if (length(args) > 1) as.integer(args[2]) else 100L; S0 <- 4.7
ig <- function(shape, rate) rate / rgamma(1, shape)
chain <- function(how, m, k) {  # m: the means of the groups, k: their sizes
  G <- length(m); t2 <- S0; xi <- sqrt(S0); v <- 1; keep <- numeric(500)
  for (i in 1 : 500) {
    if (how == "expanded") {
      p <- xi^2 * k + 1 / v; eta <- rnorm(G, xi * k * m / p, 1 / sqrt(p))
      p <- sum(k * eta^2) + 1 / S0; xi <- rnorm(1, sum(k * eta * m) / p, 1 / sqrt(p))
      v <- ig((1 + G) / 2, (1 + sum(eta^2)) / 2); t2 <- xi^2 * v
    } else {
      p <- k + 1 / t2; b <- rnorm(G, k * m / p, 1 / sqrt(p)); ss <- sum(b^2) / 2
      t2 <- switch(how, package = ig(1 + G / 2, S0 + ss), small = ig(0.5 + G / 2, 0.05 * S0 + ss), "half-cauchy" = { aux <- ig(1, 1 / S0 + 1 / t2); ig(0.5 + G / 2, 1 / aux + ss) })
    }
    keep[i] <- t2
  }
  keep[251 : 500]
}
set.seed(1); res <- NULL
for (s in list(c(100, 5, 0.1), c(100, 5, 0), c(100, 5, 1), c(20, 25, 0.1), c(5, 100, 0.1))) {
  d <- do.call(rbind, lapply(seq_len(M), function(r) { k <- rep(s[2], s[1]); m <- rnorm(s[1], 0, sqrt(s[3])) + rnorm(s[1], 0, 1 / sqrt(k))
    do.call(rbind, lapply(c("package", "small", "half-cauchy", "expanded"), function(how) { x <- replicate(4, chain(how, m, k)); data.frame(how, ess = posterior::ess_bulk(x), rhat = posterior::rhat(x), median = median(x)) })) }))
  for (how in unique(d$how)) { x <- d[d$how == how, ]; res <- rbind(res, data.frame(G = s[1], records = s[2], tau2 = s[3], sampler = how, reps = M, ess_bulk = median(x$ess), rhat_median = median(x$rhat), rhat_over_1.05 = mean(x$rhat > 1.05), post_median = median(x$median))) }
}
num <- vapply(res, is.numeric, NA); res[num] <- lapply(res[num], signif, 3); print(res, row.names = FALSE); write.csv(res, args[1], row.names = FALSE)
