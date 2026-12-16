# Direct check of stationarity of bartMachine's tree sampler on a tiny problem (see README.md).
# One tree, n = 6 records, p = 2 predictors (records 5 and 6 are tied on both, so a leaf holding only them has two
# records but cannot be split). The posterior over the partitions of the records induced by the tree is computed exactly
# by enumerating every tree (under two tree priors: "cgm", where a leaf that cannot be split has factor 1, and "all",
# where every leaf has factor 1 - P_SPLIT(depth)) and integrating the leaf means and sigma^2 out. It is compared with
# the frequencies of the partitions in R independent long runs of the sampler (1 tree; with the exact-prior hook, so the
# priors on the leaves and on sigma^2 are fixed and y is not rescaled).
# Usage: Rscript db_check.R <lib> <label> <out_prefix> [R = 8] [iters = 100000] [setting = default] [seed0 = 1000]
# setting: "default" (alpha 0.95, beta 0.5, mh_prob_steps 2.5:2.5:4) or "unequal" (mh_prob_steps 0.4:0.2:0.4)
args <- commandArgs(trailingOnly = TRUE)
lib <- args[1]; label <- args[2]; out_prefix <- args[3]
R <- if (length(args) >= 4) as.integer(args[4]) else 8L
ITERS <- if (length(args) >= 5) as.integer(args[5]) else 100000L
setting <- if (length(args) >= 6) args[6] else "default"
SEED0 <- if (length(args) >= 7) as.integer(args[7]) else 1000L  # run r uses seed SEED0 + r
options(java.parameters = c("-Xmx1500m", "--add-modules=jdk.incubator.vector", "-XX:ActiveProcessorCount=1"))
suppressPackageStartupMessages(library(bartMachine, lib.loc = lib))
set_bart_machine_num_cores(1, verbose = FALSE)

ALPHA <- 0.95; BETA <- 0.5
MH <- if (setting == "unequal") c(0.4, 0.2, 0.4) else c(2.5, 2.5, 4) / 9
SIGSQ_MU <- 1; NU <- 3; LAMBDA <- 0.5
rJava::.jcall("java/lang/System", "S", "setProperty", "bartMachine.debug.exactPrior",
  sprintf("%.17g,%.17g,%.17g", SIGSQ_MU, NU, LAMBDA))

X <- data.frame(x1 = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.5), x2 = c(0.6, 0.2, 0.9, 0.1, 0.4, 0.4))
y <- c(-1.0, 0.4, 0.2, 1.5, -0.6, -0.3)
n <- nrow(X); Xm <- as.matrix(X)
psplit <- function(d) ALPHA / (1 + d)^BETA

# ---- exact posterior over partitions
key <- function(leaves) paste(sort(vapply(leaves, function(s) paste(s, collapse = "."), "")), collapse = "|")
# returns a list of (leaves, weight) for all subtrees rooted at records S at depth d
enum <- function(S, d, prior) {
  ps <- psplit(d)
  splittable <- which(apply(Xm[S, , drop = FALSE], 2, function(col) length(unique(col)) >= 2))
  growable <- length(S) >= 2 && length(splittable) > 0
  leaf_w <- if (prior == "all" || growable) 1 - ps else 1
  out <- list(list(leaves = list(S), w = leaf_w))
  if (!growable) return(out)
  for (j in splittable) {
    vals <- sort(unique(Xm[S, j])); vals <- vals[-length(vals)]
    for (v in vals) {
      L <- S[Xm[S, j] <= v]; Rr <- S[Xm[S, j] > v]
      w_rule <- ps / (length(splittable) * length(vals))
      for (a in enum(L, d + 1, prior)) for (b in enum(Rr, d + 1, prior))
        out[[length(out) + 1]] <- list(leaves = c(a$leaves, b$leaves), w = w_rule * a$w * b$w)
    }
  }
  out
}
marg_lik <- function(leaves) {
  f <- function(ls2) {   # log sigma^2
    s2 <- exp(ls2)
    ll <- sum(vapply(leaves, function(S) {
      yy <- y[S]; k <- length(yy)
      Sig <- diag(s2, k) + SIGSQ_MU
      as.numeric(-0.5 * (k * log(2 * pi) + determinant(Sig)$modulus + t(yy) %*% solve(Sig, yy)))
    }, 0))
    # inverse gamma(nu / 2, nu lambda / 2) density of sigma^2 times the Jacobian s2
    lp <- (NU / 2) * log(NU * LAMBDA / 2) - lgamma(NU / 2) - (NU / 2 + 1) * ls2 - NU * LAMBDA / (2 * s2) + ls2
    exp(ll + lp)
  }
  integrate(Vectorize(f), -15, 8, rel.tol = 1e-10)$value
}
exact <- list()
for (prior in c("cgm", "all")) {
  trees <- enum(seq_len(n), 0, prior)
  k <- vapply(trees, function(t) key(t$leaves), "")
  pw <- tapply(vapply(trees, `[[`, 0, "w"), k, sum)
  ml <- vapply(names(pw), function(kk) marg_lik(lapply(strsplit(strsplit(kk, "|", fixed = TRUE)[[1]], ".", fixed = TRUE), as.integer)), 0)
  post <- pw * ml; exact[[prior]] <- post / sum(post)
  cat(prior, ": trees", length(trees), "partitions", length(pw), "prior mass check", sum(pw), "\n")
}

# ---- MCMC
part_key <- function(v) {  # v: fitted values of the n records for one draw; equal values = same leaf
  g <- match(v, unique(v)); key(split(seq_len(n), g))
}
freqs <- matrix(0, R, length(exact$cgm), dimnames = list(NULL, names(exact$cgm)))
t0 <- proc.time()[["elapsed"]]
for (r in seq_len(R)) {
  m <- bartMachine(X, y, num_trees = 1, num_burn_in = 1000, num_iterations_after_burn_in = ITERS, alpha = ALPHA,
    beta = BETA, mh_prob_steps = MH, seed = SEED0 + r, verbose = FALSE, num_chains = 1L)
  post <- bart_machine_get_posterior(m, X)$y_hat_posterior_samples
  ks <- apply(post, 2, part_key)
  tab <- table(factor(ks, levels = names(exact$cgm)))
  stopifnot(sum(tab) == ITERS)   # every sampled partition is a possible one
  freqs[r, ] <- tab / ITERS
  rm(m, post); gc(verbose = FALSE)
}
secs <- proc.time()[["elapsed"]] - t0
mf <- colMeans(freqs); se <- apply(freqs, 2, sd) / sqrt(R)
res <- data.frame(partition = names(mf), mcmc = mf, se = se, exact_cgm = exact$cgm[names(mf)], exact_all = exact$all[names(mf)])
write.csv(res, paste0(out_prefix, ".csv"), row.names = FALSE)
summ <- function(target) {
  z <- (res$mcmc - res[[target]]) / pmax(res$se, 1e-12)
  big <- res[[target]] >= 0.005
  # chi-square of the R-run means against the target, with the between-run covariance (Hotelling-type, on the big cells)
  sprintf("vs %-9s TV %.4f  max|z| (cells >= 0.5%%) %.1f  cells |z|>3: %d of %d  sum z^2 %.1f",
    target, 0.5 * sum(abs(res$mcmc - res[[target]])), max(abs(z[big])), sum(abs(z[big]) > 3), sum(big), sum(z[big]^2))
}
lines <- c(sprintf("%s [%s]: %d runs x %d draws, %.0f s", label, setting, R, ITERS, secs),
  summ("exact_cgm"), summ("exact_all"),
  sprintf("P(stump): mcmc %.4f (SE %.4f)  exact_cgm %.4f  exact_all %.4f", res$mcmc[res$partition == "1.2.3.4.5.6"],
    res$se[res$partition == "1.2.3.4.5.6"], exact$cgm["1.2.3.4.5.6"], exact$all["1.2.3.4.5.6"]))
writeLines(lines); writeLines(lines, paste0(out_prefix, ".txt"))
