# Tests for bart_machine_convergence_diagnostics(): the rank-normalised split R-hat and bulk / tail ESS of
# Vehtari et al. (2021), computed in C++ (src/bart_diagnostics.h), and their use on bartMachine models.

conv_stats <- function(x) bartMachine:::convergence_stats(x)
geweke_z <- function(x, first = 0.1, last = 0.5) bartMachine:::bart_convergence_cpp(list(as.matrix(x) + 0), first, last)[-(1:3), 1]

ar1_chains <- function(n, num_chains, phi, means = rep(0, num_chains)) {
  sapply(seq_len(num_chains), function(c) {
    x <- numeric(n)
    x[1] <- rnorm(1) / sqrt(1 - phi^2)
    for (i in 2:n) x[i] <- phi * x[i - 1] + rnorm(1)
    x + means[c]
  })
}

test_that("R-hat and ESS agree with the posterior package", {
  # posterior 1.8.0 changed the upper tail of ess_tail() to the draws at or above the 95% quantile (#471), as
  # bartMachine does; earlier versions differ when that quantile falls exactly on a draw (one_chain below)
  skip_if_not_installed("posterior", minimum_version = "1.8.0")
  set.seed(1)
  cases <- list(
    iid = matrix(rnorm(4000), 1000),
    ar1 = ar1_chains(500, 4, 0.9),
    ar1_strong = ar1_chains(500, 4, 0.99),
    shifted_means = sapply(c(0, 0, 0, 1), function(m) rnorm(300, m)),
    heavy_tails = matrix(rcauchy(4000), 1000),
    scale_differs = sapply(c(1, 1, 1, 3), function(s) rnorm(400, 0, s)),
    one_chain = matrix(seq(0, 1, length.out = 501) + rnorm(501, sd = 0.3), ncol = 1),
    odd_length = matrix(rnorm(303), 101),
    discrete = matrix(rpois(1000, 40), 250),
    antithetic = matrix(rep(c(1, -1), 2000) * abs(rnorm(4000)), 1000)
  )
  for (nm in names(cases)) {
    x <- cases[[nm]]
    expected <- suppressWarnings(c(
      rhat = posterior::rhat(x),
      ess_bulk = posterior::ess_bulk(x),
      ess_tail = posterior::ess_tail(x)
    ))
    expect_equal(conv_stats(x), expected, tolerance = 1e-12, info = nm)
  }
})

test_that("Geweke z-scores agree with coda::geweke.diag", {
  skip_if_not_installed("coda")
  set.seed(3)
  max_diff <- 0
  for (n in c(20, 57, 101, 500, 1003)) {
    for (phi in c(0, 0.5, 0.9, 0.99)) {
      for (fr in list(c(0.1, 0.5), c(0.2, 0.3), c(0.5, 0.5))) {
        x <- ar1_chains(n, 1, phi)[, 1]
        ours <- geweke_z(x, fr[1], fr[2])
        theirs <- unname(coda::geweke.diag(x, fr[1], fr[2])$z)
        max_diff <- max(max_diff, abs(ours - theirs))
      }
    }
  }
  expect_lt(max_diff, 1e-10)
  #several chains at once
  x <- ar1_chains(400, 3, 0.8)
  expect_equal(geweke_z(x), vapply(1:3, function(j) unname(coda::geweke.diag(x[, j])$z), numeric(1)),
    tolerance = 1e-10)
  #a segment that is exactly linear in time has spectral density zero, as in coda
  y <- c(rnorm(50), seq(0, 1, length.out = 50))
  expect_equal(geweke_z(y), unname(coda::geweke.diag(y)$z), tolerance = 1e-10)
})

test_that("Geweke z-scores are small for a stationary series and large for a drifting one", {
  set.seed(4)
  stationary <- ar1_chains(2000, 4, 0.5)
  z <- geweke_z(stationary)
  expect_length(z, 4)
  expect_true(all(abs(z) < 3))
  drifting <- ar1_chains(2000, 2, 0.5) + seq(0, 5, length.out = 2000)
  expect_true(all(abs(geweke_z(drifting)) > 5))
  #the early draws above the late ones give a positive z
  expect_gt(geweke_z(rev(drifting[, 1])), 5)
  #too few draws or constant draws give NA
  expect_true(is.na(geweke_z(rnorm(3))))
  expect_true(is.na(geweke_z(rep(1, 100))))
})

test_that("R-hat building blocks follow the formulas of Vehtari et al. (2021)", {
  #by hand: split the chains (dropping the middle draw of an odd number), replace the draws by normal scores of their average ranks, take
  #the classic potential scale reduction factor, and the larger of that of the draws and of their distances from the median
  by_hand <- function(x) {
    h <- floor(nrow(x) / 2)
    halves <- cbind(x[1:h, ], x[(nrow(x) - h + 1):nrow(x), ])
    z <- matrix(qnorm((rank(halves) - 3 / 8) / (length(halves) + 1 / 4)), h)
    sqrt((h - 1) / h + var(colMeans(z)) / mean(apply(z, 2, var)))
  }
  set.seed(5)
  x <- matrix(round(rnorm(33), 1), 11)
  expect_equal(conv_stats(x)[["rhat"]], max(by_hand(x), by_hand(abs(x - median(x)))))
  #iid chains: R-hat near 1 and ESS near the number of draws
  set.seed(2)
  st <- conv_stats(matrix(rnorm(4000), 1000))
  expect_lt(abs(st[["rhat"]] - 1), 0.01)
  expect_gt(st[["ess_bulk"]], 3000)
  #chains with different means or scales are flagged; a trend in one chain is caught by splitting it
  expect_gt(conv_stats(sapply(c(0, 0, 0, 2), function(m) rnorm(300, m)))[["rhat"]], 1.1)
  expect_gt(conv_stats(sapply(c(1, 1, 1, 4), function(s) rnorm(300, 0, s)))[["rhat"]], 1.05) #the folded (tail) R-hat
  expect_gt(conv_stats(matrix(seq(0, 3, length.out = 400) + rnorm(400), ncol = 1))[["rhat"]], 1.1)
  #too few draws or constant draws give NA
  expect_true(all(is.na(conv_stats(matrix(rnorm(6), 3)))))
  expect_true(all(is.na(conv_stats(matrix(1, 10, 2)))))
})

test_that("the kept draws are split into chains correctly when the chains have unequal lengths", {
  layout <- function(N, C) bartMachine:::kept_draws_chain_layout(list(num_chains = C, num_cores = 1, num_iterations_after_burn_in = N))
  expect_equal(layout(400, 4)[c("chains", "length")], list(chains = 1:4, length = 100))
  #402 = 101 + 101 + 101 + 99: every chain is cut to 99 draws
  expect_equal(layout(402, 4)[c("chains", "length")], list(chains = 1:4, length = 99))
  #10 = 3 + 3 + 3 + 1: the short last chain is left out
  expect_equal(layout(10, 4)[c("chains", "length")], list(chains = 1:3, length = 3))
  #9 = 3 + 3 + 3 + 0
  expect_equal(layout(9, 4)[c("chains", "length")], list(chains = 1:3, length = 3))
  l <- layout(402, 4)
  m <- bartMachine:::kept_draws_to_chains(1:402, l)
  expect_equal(m[, 1], 1:99)
  expect_equal(m[, 4], 304:402)
})

test_that("convergence diagnostics work for a regression model with several chains", {
  skip_on_cran()
  m <- with_num_cores(2, cov_reg_model(num_chains = 3, num_burn_in = 10, num_samples = 61, seed = 1))
  out <- capture.output(d <- bart_machine_convergence_diagnostics(m, num_rows = 7))
  expect_s3_class(d, "bartMachine_convergence")
  expect_true(any(grepl("3 chains of 21 post burn-in draws", out)))
  expect_equal(d$diagnostics$quantity[1:2], c("sigsq", "num_leaves"))
  expect_equal(nrow(d$diagnostics), 2 + 7)
  expect_equal(d$rows, as.integer(round(seq(1, m$n, length.out = 7))))
  expect_equal(d$draws_per_chain, 21)
  #61 = 21 + 21 + 19: f(x) uses 19 draws of each chain
  expect_equal(d$draws_per_chain_f, 19)
  expect_equal(d$chains_f, 1:3)
  expect_true(all(is.finite(d$diagnostics$rhat)))
  expect_true(all(d$diagnostics$ess_bulk > 0))
  expect_equal(d$diagnostics$flag, d$diagnostics$rhat > 1.01)
  expect_equal(d$max_rhat, max(d$diagnostics$rhat))
  #Geweke: one z per chain and quantity, the largest |z| and its flag in the diagnostics
  expect_equal(dim(d$geweke_z), c(2L + 7L, 3L))
  expect_equal(rownames(d$geweke_z), d$diagnostics$quantity)
  expect_equal(d$geweke_z["sigsq", ], geweke_z(bartMachine:::get_sigsqs_by_chain(m)), ignore_attr = TRUE)
  expect_equal(d$diagnostics$geweke_z_max, unname(apply(abs(d$geweke_z), 1, max)))
  expect_equal(d$diagnostics$geweke_flag, d$diagnostics$geweke_z_max > 1.96)
  expect_equal(d$geweke_frac, c(0.1, 0.5))
  expect_true(any(grepl("Geweke max\\|z\\|", out)))
  expect_true(any(grepl("Geweke z \\(within each chain, mean of the first 10% vs the last 50%", out)))
  #R-hat and ESS do not depend on the Geweke arguments
  d_g <- bart_machine_convergence_diagnostics(m, num_rows = 7, geweke_frac1 = 0.2, geweke_frac2 = 0.4, geweke_z_threshold = 0, verbose = FALSE)
  expect_equal(d_g$diagnostics[, c("rhat", "ess_bulk", "ess_tail", "flag")], d$diagnostics[, c("rhat", "ess_bulk", "ess_tail", "flag")])
  expect_true(all(d_g$diagnostics$geweke_flag))

  #sigma^2 by chain: every chain's share of the post burn-in draws from getGibbsSamplesSigsqs, aligned with the kept trees
  s <- bartMachine:::get_sigsqs_by_chain(m)
  expect_equal(dim(s), c(21L, 3L))
  all_sigsqs <- get_sigsqs(m, after_burn_in = FALSE)
  expect_equal(as.vector(s), c(all_sigsqs[10 + 1:21], tail(all_sigsqs, 42)))
  #the number of leaves follows from the number of nodes of each tree
  leaves <- bartMachine:::get_num_leaves_by_chain(m)
  nodes <- bartMachine:::get_tree_num_nodes_and_leaves(m)
  expect_equal(as.vector(leaves)[seq_len(nrow(nodes))], (rowSums(nodes) + m$num_trees) / 2)

  #explicit rows, no rows, threshold
  d2 <- bart_machine_convergence_diagnostics(m, rows = c(2, 5), verbose = FALSE)
  expect_equal(d2$diagnostics$row[3:4], c(2L, 5L))
  d0 <- bart_machine_convergence_diagnostics(m, num_rows = 0, verbose = FALSE)
  expect_equal(nrow(d0$diagnostics), 2)
  d_hi <- bart_machine_convergence_diagnostics(m, rhat_threshold = 100, verbose = FALSE)
  expect_true(d_hi$converged)
  expect_error(bart_machine_convergence_diagnostics(m, rows = m$n + 1, verbose = FALSE))
  expect_error(bart_machine_convergence_diagnostics(m, rhat_threshold = 0.5, verbose = FALSE))
  expect_error(bart_machine_convergence_diagnostics(m, geweke_frac1 = 0, verbose = FALSE), "positive")
  expect_error(bart_machine_convergence_diagnostics(m, geweke_frac1 = 1.5, verbose = FALSE))
  expect_error(bart_machine_convergence_diagnostics(m, geweke_frac2 = -0.1, verbose = FALSE))
  expect_error(bart_machine_convergence_diagnostics(m, geweke_frac1 = 0.6, geweke_frac2 = 0.5, verbose = FALSE), "overlap")
  expect_error(bart_machine_convergence_diagnostics(m, geweke_z_threshold = -1, verbose = FALSE))
  expect_error(bart_machine_convergence_diagnostics(m, geweke_z_threshold = "a", verbose = FALSE))
})

test_that("short burn-in with dispersed starts is flagged", {
  skip_on_cran()
  set.seed(BART_TESTS$seed)
  n <- 200
  X <- data.frame(matrix(runif(n * 5), ncol = 5))
  y <- 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - .5)^2 + 10 * X[, 4] + 5 * X[, 5] + rnorm(n)
  m <- with_num_cores(2, bartMachine(X, y, num_chains = 4, num_burn_in = 5, num_samples = 400,
    dispersed_starts = TRUE, seed = 1, verbose = FALSE))
  out <- capture.output(d <- bart_machine_convergence_diagnostics(m))
  expect_false(d$converged)
  expect_gt(d$max_rhat, 1.01)
  expect_true(any(grepl("WARNING: R-hat > 1.01", out)))
  expect_true(any(grepl("started from trees drawn from the prior", out)))
  expect_true(any(grepl("<-- R-hat > 1.01", out)))
  #summary and print show the one-line verdict
  s_out <- capture.output(summary(m))
  expect_true(any(grepl("split R-hat for f\\(x\\), largest of 50 training rows: [0-9.]+ \\(4 chains\\)  > 1.01, common for BART", s_out)))
})

test_that("convergence diagnostics work for classification", {
  skip_on_cran()
  m <- with_num_cores(2, cov_class_model(num_chains = 2, num_samples = 40, seed = 1))
  d <- bart_machine_convergence_diagnostics(m, num_rows = 5, verbose = FALSE)
  expect_false("sigsq" %in% d$diagnostics$quantity)
  expect_equal(d$diagnostics$quantity[1:2], c("k", "num_leaves")) #k is sampled for classification by default (2.3.0)
  expect_equal(nrow(d$diagnostics), 2 + 5)
  expect_equal(d$f_scale, "latent (probit)")
  expect_true(all(is.finite(d$diagnostics$rhat)))
  expect_true(all(c("geweke_z_max", "geweke_flag") %in% names(d$diagnostics)))
  expect_true(all(is.finite(d$diagnostics$geweke_z_max)))
  expect_equal(dim(d$geweke_z), c(2L + 5L, 2L))
  expect_true(any(grepl("latent \\(probit\\) scale", capture.output(print(d)))))
  expect_true(any(grepl("split R-hat for f\\(x\\), largest of 40 training rows", capture.output(summary(m)))))
})

test_that("convergence diagnostics work with one chain", {
  skip_on_cran()
  m <- with_num_cores(1, cov_reg_model(num_samples = 20))
  expect_equal(bartMachine:::bart_machine_get_num_chains(m), 1)
  out <- capture.output(d <- bart_machine_convergence_diagnostics(m, num_rows = 3))
  expect_equal(d$num_chains, 1)
  expect_true(any(grepl("Only one chain", out)))
  expect_true(all(is.finite(d$diagnostics$rhat)))
  expect_equal(ncol(d$geweke_z), 1L)
  expect_true(all(is.finite(d$diagnostics$geweke_z_max)))
  expect_true(any(grepl("1 chain, halves only", capture.output(summary(m)))))
})

test_that("too few draws per chain give NA without failing", {
  skip_on_cran()
  m <- with_num_cores(2, cov_reg_model(num_chains = 4, num_samples = 10))
  out <- capture.output(d <- bart_machine_convergence_diagnostics(m, num_rows = 3))
  expect_true(all(is.na(d$diagnostics$rhat)))
  expect_true(all(is.na(d$diagnostics$geweke_z_max)))
  expect_false(any(d$diagnostics$geweke_flag))
  expect_true(is.na(d$converged))
  expect_true(any(grepl("not available", out)))
  expect_true(any(grepl("split R-hat for f\\(x\\): NA \\(too few draws per chain\\)", capture.output(summary(m)))))
})


test_that("the sigsq convergence plot shows R-hat", {
  skip_on_cran()
  m <- with_num_cores(2, cov_reg_model(num_chains = 2, num_samples = 40, seed = 1))
  p <- bartMachine:::plot_sigsqs_convergence_diagnostics(m)
  expect_s3_class(p, "ggplot")
  expect_match(p$labels$subtitle, "^split R-hat = [0-9.]+.*ESS bulk = [0-9]+, ESS tail = [0-9]+ \\(2 chains\\)$")
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  expect_silent(print(p))
  m1 <- with_num_cores(2, cov_reg_model(num_chains = 4, num_samples = 10))
  expect_match(bartMachine:::plot_sigsqs_convergence_diagnostics(m1)$labels$subtitle, "not available")
})
