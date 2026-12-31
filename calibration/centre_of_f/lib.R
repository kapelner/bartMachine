# Shared by the scripts of this investigation. LIB: the library with the engine patched by engine.patch, whose only switch is the environment variable
# CF_CENTRE (mean, median; unset or anything else: the midrange, bit-identical to the unpatched engine, checked in check.R). Run from the repository's root.
suppressPackageStartupMessages(library(bartMachine, lib.loc = c(LIB, .libPaths())))
set_bart_machine_num_cores(1, verbose = FALSE)  # one thread per fit; the processes run fits in parallel
engine <- asNamespace("bartMachine")
`%||%` <- function(a, b) if (is.null(a)) b else a
sigsq_hat <- function(X, y) if (ncol(X) >= length(y)) var(y) else sum(lm.fit(cbind(1, X), y)$residuals^2) / (length(y) - 1)  # as calibration/competitors.R

# the distance of the mean of y from the midrange in prior standard deviations of f(x), at k; f(x) has prior sd range / (2 k) whatever the number of trees
distance <- function(y, k = 2) (mean(y) - mean(range(y))) / (diff(range(y)) / (2 * k))
skewness <- function(y) mean((y - mean(y))^3) / sd(y)^3

# x as dense ranks of its training values: a cut that is uniform on this scale falls between any two neighbouring values with the same probability,
# which is bartMachine's rule. A new value goes to the side of the next larger training value, as in bartMachine (x <= cut goes left)
to_ranks <- function(x, x_test) {
  for (j in seq_len(ncol(x))) { u <- sort(unique(x[, j])); x[, j] <- match(x[, j], u); x_test[, j] <- findInterval(x_test[, j], u, left.open = TRUE) + 1 }
  list(x = x, x_test = x_test)
}

# One fit: draws f (test rows x draws) and sigma^2. o: pkg (bm, st, bart), centre, k, m, cuts (num_cuts), gp (grow and prune only), sparse, s0 (factor of
# the estimate of sigma^2 that calibrates its prior), log, burn, thin, chains; st also: ranks, min_leaf, sampled (leaf variance)
draws_of <- function(x, y, x_test, o, seed) {
  z <- if (isTRUE(o$log)) log(y) else y; m <- o$m %||% 200; k <- o$k %||% 2; pkg <- o$pkg %||% "bm"; ch <- o$chains %||% 4L; per <- 1000 / 4
  centre <- o$centre %||% "midrange"; burn <- o$burn %||% 250; thin <- as.integer(o$thin %||% 1L); s0 <- sigsq_hat(x, z) * (o$s0 %||% 1)
  if (pkg == "bm") {
    X <- as.data.frame(x); names(X) <- paste0("x", seq_len(ncol(x))); Xt <- as.data.frame(x_test); names(Xt) <- names(X)
    if (centre == "midrange") Sys.unsetenv("CF_CENTRE") else Sys.setenv(CF_CENTRE = centre)
    on.exit(Sys.unsetenv("CF_CENTRE"))
    b <- bartMachine(X, z, num_trees = m, k = k, num_burn_in = burn, num_samples = per * ch, num_chains = ch, thin = thin, num_cuts = o$cuts,
      sparse = o$sparse %||% FALSE, sample_k = FALSE, sig_sq_est = if (!is.null(o$s0)) s0, mh_prob_steps = if (isTRUE(o$gp)) c(0.5, 0.5, 1e-9) else c(2.5, 2.5, 4) / 9,
      seed = seed, run_in_sample = FALSE, verbose = FALSE)
    return(list(f = bart_machine_get_posterior(b, Xt)$y_hat_posterior_samples, v = as.numeric(get_sigsqs(b, verbose = FALSE))))
  }
  if (pkg == "bart") {  # BART::wbart, whose centre is an argument
    r <- lapply(seq_len(ch), function(c) { set.seed(seed + c); capture.output(b <- BART::wbart(x, z, x_test, ntree = m, k = k, nskip = burn, ndpost = per, keepevery = thin,
      fmean = if (centre == "mean") mean(z) else mean(range(z)), sigest = sqrt(s0))); list(f = t(b$yhat.test), v = as.vector(b$sigma)[burn + thin * seq_len(per)]^2) })
    return(list(f = do.call(cbind, lapply(r, `[[`, "f")), v = unlist(lapply(r, `[[`, "v"))))
  }
  if (isTRUE(o$ranks)) { r <- to_ranks(x, x_test); x <- r$x; x_test <- r$x_test }
  v <- var(z)
  b <- stochtree_with(centre)(X_train = x, y_train = z, X_test = x_test, num_gfr = 0, num_burnin = burn, num_mcmc = per,
    general_params = list(random_seed = seed, num_threads = 1, num_chains = ch, keep_every = thin, verbose = FALSE, sigma2_global_shape = 3 / 2, sigma2_global_scale = s0 / v * qchisq(0.1, 3) / 2),
    mean_forest_params = list(num_trees = m, min_samples_leaf = o$min_leaf %||% 1, max_depth = -1, sample_sigma2_leaf = isTRUE(o$sampled), sigma2_leaf_init = (diff(range(z)) / (2 * k * sqrt(m)))^2 / v))
  list(f = b$y_hat_test, v = b$sigma2_global_samples)
}

# stochtree centres at the mean; for the midrange its R function is edited: the centre, and roots that start at 0 (it starts them at the mean of the centred response)
stochtree_with <- function(centre) {
  if (centre == "mean") return(stochtree::bart)
  s <- paste(deparse(stochtree::bart), collapse = "\n")
  swap <- function(s, from, to) { stopifnot(lengths(regmatches(s, gregexpr(from, s, fixed = TRUE))) == 1); sub(from, to, s, fixed = TRUE) }
  s <- swap(s, "y_bar_train <- mean_cpp(as.numeric(y_train))\n", "y_bar_train <- mean(range(y_train))\n")
  s <- swap(s, "init_val_mean <- mean_cpp(as.numeric(resid_train))", "init_val_mean <- 0")
  eval(parse(text = s), asNamespace("stochtree"))
}

# What is kept of a fit. extreme: which test rows are left out of the "core" measures; truth: f where it is known
assess <- function(d, o, y_train, y_test, extreme, truth = NULL, rows = FALSE) {
  lg <- isTRUE(o$log); z <- if (lg) log(y_test) else y_test; V <- matrix(d$v, nrow(d$f), ncol(d$f), byrow = TRUE)
  mean_draws <- if (lg) exp(d$f + V / 2) else d$f
  pred <- rowMeans(mean_draws)
  l <- dnorm(z, d$f, sqrt(V), log = TRUE); mx <- apply(l, 1, max); ln <- mx + log(rowMeans(exp(l - mx))) - if (lg) z else 0
  int <- engine$bart_mixture_intervals_cpp(d$f, V, 0.95, 1L); if (lg) int <- exp(int)
  e <- pred - y_test; F <- ecdf(y_train); chain <- rep(1:4, each = ncol(d$f) / 4)
  out <- list(rmse = sqrt(mean(e^2)), mae = mean(abs(e)), medae = median(abs(e)), rmse_core = sqrt(mean(e[!extreme]^2)), rmse_extreme = sqrt(mean(e[extreme]^2)), rmse_rank = sqrt(mean((F(pred) - F(y_test))^2)),
    ln = mean(ln), ln_core = mean(ln[!extreme]), cover = mean(int[, 1] <= y_test & y_test <= int[, 2]), width = mean(int[, 2] - int[, 1]), sigma = sqrt(mean(d$v)), bias = mean(e),
    rhat_sigma = local({ h <- matrix(sqrt(d$v), ncol = 8); w <- mean(apply(h, 2, var)); n <- nrow(h); sqrt(((n - 1) / n * w + var(colMeans(h))) / w) }))
  if (!is.null(truth)) { ci <- apply(mean_draws, 1, quantile, c(0.025, 0.975)); out <- c(out, rmse_f = sqrt(mean((pred - truth)^2)), mae_f = mean(abs(pred - truth)), cover_f = mean(ci[1, ] <= truth & truth <= ci[2, ]), width_f = mean(ci[2, ] - ci[1, ])) }
  if (rows) out$rows <- cbind(pred = pred, ln = ln)
  out
}
