#!/usr/bin/env Rscript
# Interweaving against parameter expansion for tau ~ half-Cauchy(0, A), without BART: y - f and the noise variance 1 are known (as remedy.R). Chains as in the study.
#   today        b | tau^2; aux | tau^2; tau^2 | aux, b (R/src/bart_augment.cpp)
#   expanded     b_g = xi eta_g with xi ~ N(0, A^2), eta_g ~ N(0, v), v ~ InvGamma(1/2, 1/2) (Gelman 2006), instead of today's draws
#   non-centred  b_g = tau eta_g, eta_g ~ N(0, 1): eta | tau, then tau | eta
#   interwoven   today's draws, then b and tau multiplied by one factor r, which is the draw of tau given eta (derived in README.md, part 3)
#   package, package + step: today's default prior InvGamma(1, A^2), without and with such a step (its r by a Metropolis-Hastings step, as it is not conjugate)
# Usage: Rscript interweaving.R OUT.csv [data sets = 200]
args <- commandArgs(trailingOnly = TRUE); M <- if (length(args) > 1) as.integer(args[2]) else 200L; A2 <- 4.7
ig <- function(shape, rate) rate / rgamma(1, shape)
rescale <- function(b, t2, m, k) {  # r ~ N(mean, 1 / q) with the half-Cauchy as |N(0, A^2 w)|, w ~ InvGamma(1/2, 1/2)
  w <- ig(1, 0.5 + t2 / (2 * A2)); q <- sum(k * b^2) + t2 / (A2 * w); rnorm(1, sum(k * m * b) / q, 1 / sqrt(q))
}
chain <- function(how, m, k) {
  G <- length(m); t2 <- A2; xi <- sqrt(A2); v <- 1; keep <- numeric(500)
  for (i in 1 : 500) {
    if (how == "expanded") {
      p <- xi^2 * k + 1 / v; eta <- rnorm(G, xi * k * m / p, 1 / sqrt(p))
      p <- sum(k * eta^2) + 1 / A2; xi <- rnorm(1, sum(k * eta * m) / p, 1 / sqrt(p)); v <- ig((1 + G) / 2, (1 + sum(eta^2)) / 2); t2 <- xi^2 * v
    } else {
      p <- k + 1 / t2; b <- rnorm(G, k * m / p, 1 / sqrt(p)); ss <- sum(b^2) / 2
      if (how %in% c("today", "interwoven")) { aux <- ig(1, 1 / A2 + 1 / t2); t2 <- ig(0.5 + G / 2, 1 / aux + ss) }
      if (how %in% c("package", "package + step")) t2 <- ig(1 + G / 2, A2 + ss)
      if (how %in% c("interwoven", "non-centred")) t2 <- rescale(b, t2, m, k)^2 * t2
      if (how == "package + step") { q <- sum(k * b^2); r <- rnorm(1, sum(k * m * b) / q, 1 / sqrt(q)); prior <- function(r) -3 * log(abs(r)) - A2 / (r^2 * t2)
        # the proposal is the likelihood as a function of r, so the ratio is that of the priors of tau
        if (log(runif(1)) < prior(r) - prior(1)) t2 <- r^2 * t2 }
    }
    keep[i] <- t2
  }
  keep[251 : 500]
}
set.seed(1); res <- NULL
unequal <- c(rep(1, 40), rep(3, 30), rep(10, 20), rep(17, 10))  # 100 groups, 500 records
designs <- list(list(rep(5, 100), 0.1), list(rep(5, 100), 0), list(rep(5, 100), 1), list(unequal, 0.1), list(rep(25, 20), 0.1), list(rep(25, 20), 0.01), list(rep(100, 5), 0.1), list(rep(100, 5), 0), list(rep(100, 5), 1), list(rep(100, 5), 4))
for (s in designs) { k <- s[[1]]; G <- length(k); HOW <- c("today", "expanded", "non-centred", "interwoven", "package", "package + step")
  d <- do.call(rbind, parallel::mclapply(seq_len(M), function(r) { set.seed(r); m <- rnorm(G, 0, sqrt(s[[2]])) + rnorm(G, 0, 1 / sqrt(k))
    do.call(rbind, lapply(HOW, function(how) { x <- replicate(4, chain(how, m, k)); q <- quantile(x, c(0.025, 0.975)); data.frame(how, ess = posterior::ess_bulk(x), tail = posterior::ess_tail(x), rhat = posterior::rhat(x), median = median(x), lo = q[1], hi = q[2]) }))
  }, mc.cores = as.integer(Sys.getenv("BARTMACHINE_THREADS", "4"))))
  for (how in HOW) { x <- d[d$how == how, ]; res <- rbind(res, data.frame(G, records = if (length(unique(k)) == 1) k[1] else NA, tau2 = s[[2]], sampler = how, reps = M, ess_bulk = median(x$ess), ess_tail = median(x$tail), rhat_median = median(x$rhat),
    rhat_over_1.05 = mean(x$rhat > 1.05), post_median = median(x$median), lo = exp(mean(log(x$lo))), hi = exp(mean(log(x$hi))))) }
}
num <- vapply(res, is.numeric, NA); res[num] <- lapply(res[num], signif, 3); print(res, row.names = FALSE); write.csv(res, args[1], row.names = FALSE)
