#!/usr/bin/env Rscript
# Are the draws of tau^2 from the right posterior? The problem of calibration/stationarity/exact_check.R (one tree, 6 records, 3 groups): every tree
# can be enumerated, so the posterior of tau^2, with the tree, the leaf values, the intercepts and sigma^2 integrated out, is known exactly. exact_check.R
# itself compares the trees only. Usage: Rscript exact_tau.R LIBRARY OUT.csv [runs = 16] [draws = 200000]     (from the root of the repository)
args <- commandArgs(trailingOnly = TRUE)
out <- args[2]; runs <- if (length(args) > 2) as.integer(args[3]) else 16L; draws <- if (length(args) > 3) as.integer(args[4]) else 200000L
commandArgs <- function(...) c(args[1], "bartMachine")  # what the definitions of exact_check.R read
for (e in parse("calibration/stationarity/exact_check.R")) {  # its definitions, not its checks
  if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("ok"))) break
  eval(e)
}
compare <- function(shape, rate, half_cauchy = FALSE) {  # half-Cauchy(0, sqrt(rate)) on tau: the shape is not used
  trees <- enumerate(X0, seq_along(y), 0, integer(0), list()); Z <- outer(GROUP, GROUP, "==") * 1
  lt <- if (half_cauchy) seq(-26, 12, by = 0.1) else seq(-11, 9, by = 0.1); t2 <- exp(lt)  # the half-Cauchy leaves a posterior with much mass near 0
  ln_prior <- if (half_cauchy) 0.5 * lt - log(pi) - 0.5 * log(rate) - log1p(t2 / rate) else shape * log(rate) - lgamma(shape) - shape * lt - rate / t2
  key <- vapply(trees, function(t) paste(sort(vapply(t$leaves, paste, "", collapse = ".")), collapse = "|"), "")
  weight <- tapply(vapply(trees, `[[`, 0, "w"), key, sum); leaves <- lapply(trees[match(names(weight), key)], `[[`, "leaves")
  density <- Reduce(`+`, parallel::mclapply(seq_along(leaves), function(i) weight[[i]] * vapply(t2, function(v)
    over_sigsq(function(s2) ln_dmvnorm(y_trans, diag(s2, 6) + leaf_cov(leaves[[i]], SIGSQ_MU) + v * Z)), 0), mc.cores = CORES)) * exp(ln_prior)
  ok <- density > max(density) * 1e-14  # no underflow in the logarithm
  fine <- seq(min(lt[ok]), max(lt[ok]), by = 0.001); d <- exp(spline(lt[ok], log(density[ok]), xout = fine)$y)  # sums over the coarse grid are off by up to 0.0005 in the tails
  cdf <- approxfun(fine, cumsum(d) - d / 2); total <- sum(d)
  probs <- c(0.025, 0.1, 0.25, 0.5, 0.75, 0.9, 0.975)
  at <- vapply(probs, function(p) uniroot(function(l) cdf(l) / total - p, range(fine), tol = 1e-9)$root, 0)  # exact quantiles of log tau^2
  s <- list(classification = FALSE, num_trees = 1L, num_burn_in = 1000L, thin = 1L, num_cuts = 0L, alpha = ALPHA, beta = BETA, k = 0.5 / sqrt(SIGSQ_MU), nu = NU,
    chisq_quantile = NU * LAMBDA, sample_var_y = 1, prob_grow = 2.5 / 9, prob_prune = 2.5 / 9, dispersed_starts = FALSE, mem_cache_for_speed = TRUE, num_chains = 1L, num_samples = draws)
  s["cov_split_prior"] <- list(NULL); s["interaction_groups"] <- list(NULL)
  below <- do.call(rbind, parallel::mclapply(seq_len(runs), function(run) {
    s$seed <- as.integer(Sys.getenv("SEED0", "0")) + run
    f <- engine$bart_build_augmented_cpp(X0, y, s, list(group = GROUP, num_groups = 3, group_var_shape = shape, group_var_rate = rate, group_half_cauchy = as.numeric(half_cauchy), group_rescaling = as.numeric(Sys.getenv("RESCALING", "1"))), 1L, FALSE, FALSE)
    t <- log(engine$bart_linear_part_cpp(f$forest, f$augmented)$tau_sq / diff(range(y))^2)
    vapply(at, function(a) mean(t <= a), 0)
  }, mc.cores = CORES))
  se <- apply(below, 2, sd) / sqrt(runs)
  data.frame(prior = if (half_cauchy) "half-Cauchy" else "inverse gamma", shape = if (half_cauchy) NA else shape, rate, prob = probs, exact_tau_sq = exp(at), share_of_draws_below = colMeans(below), se, z = (colMeans(below) - probs) / se)
}
res <- if (Sys.getenv("ONLY") == "half-Cauchy") rbind(compare(1, 0.1, TRUE), compare(1, 1, TRUE)) else
  rbind(compare(1.5, 0.1), compare(1, 1), compare(1, 0.1, TRUE), compare(1, 1, TRUE))
print(res, digits = 4); write.csv(format(res, digits = 5), out, row.names = FALSE)
