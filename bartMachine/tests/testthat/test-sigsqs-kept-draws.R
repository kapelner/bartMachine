# get_sigsqs(after_burn_in = TRUE), the avg sigsq of summary() and the noise of calc_prediction_intervals use the sigma^2
# draws that go with the kept trees. Before 1.4.5 the first two took the last num_iterations_after_burn_in entries of the
# whole record (getGibbsSamplesSigsqs), which include the first chain's final draw (its trees are not kept) and do not
# line up with the kept trees when num_iterations_after_burn_in is not a multiple of num_chains; the prediction
# intervals paired kept sample g with entry g of the whole record (the first chain's start and burn-in).

sigsq_model <- function(num_chains, N, num_burn_in = 7) {
  with_num_cores(2, cov_reg_model(num_chains = num_chains, num_burn_in = num_burn_in,
                                  num_iterations_after_burn_in = N, seed = 1))
}

#the kept draws taken straight from the whole record: chain 1's iterations num_burn_in, ..., num_burn_in + m - 1
#(entry 1 is its starting value), then the m post burn-in draws of each other chain, cut to N
expected_kept_sigsqs <- function(m_fit) {
  C <- bartMachine:::bart_machine_get_num_chains(m_fit)
  N <- m_fit$num_iterations_after_burn_in
  B <- m_fit$num_burn_in
  m <- ceiling(N / C)
  all_sigsqs <- get_sigsqs(m_fit, after_burn_in = FALSE, verbose = FALSE)
  expect_length(all_sigsqs, 1 + B + C * m)
  kept <- all_sigsqs[B + seq_len(m)]
  if (C > 1) {
    kept <- c(kept, all_sigsqs[-seq_len(1 + B + m)])
  }
  kept[seq_len(N)]
}

for (cfg in list(c(1, 20), c(2, 20), c(2, 21), c(3, 21), c(3, 22), c(3, 23), c(4, 20), c(4, 22))) {
  C <- cfg[1]
  N <- cfg[2]
  test_that(sprintf("get_sigsqs and sigsq_est use the draws of the kept trees (%d chains, %d draws)", C, N), {
    m_fit <- sigsq_model(C, N)
    s <- get_sigsqs(m_fit, verbose = FALSE)
    expect_length(s, N)
    expect_equal(s, expected_kept_sigsqs(m_fit))
    #the pooled per-chain draws of the convergence diagnostics, the last chain cut short like the trees
    expect_equal(s, as.vector(bartMachine:::get_sigsqs_by_chain(m_fit))[seq_len(N)])
    #the Java getter that the prediction intervals use returns the same draws
    expect_equal(s, rJava::.jcall(m_fit$java_bart_machine, "[D", "getGibbsSamplesSigsqsAfterBurnIn"))
    expect_equal(bartMachine:::sigsq_est(m_fit), mean(s))
    out <- capture.output(summary(m_fit))
    expect_true(any(grepl(paste("avg sigsq estimate after burn-in:", round(mean(s), 5)), out, fixed = TRUE)))
    #the histogram is of the same draws
    h <- get_sigsqs(m_fit, plot_hist = TRUE, verbose = FALSE)
    expect_equal(as.vector(h), s)
    expect_equal(attr(h, "plot")$data$var_est, s)
    h_sigma <- get_sigsqs(m_fit, plot_hist = TRUE, plot_sigma = TRUE, verbose = FALSE)
    expect_equal(attr(h_sigma, "plot")$data$var_est, sqrt(s))
  })
}

test_that("the first chain's final draw is not among the kept draws", {
  m_fit <- sigsq_model(1, 20)
  all_sigsqs <- get_sigsqs(m_fit, after_burn_in = FALSE, verbose = FALSE)
  expect_length(all_sigsqs, 1 + 7 + 20)
  expect_equal(get_sigsqs(m_fit, verbose = FALSE), all_sigsqs[7 + 1:20])
})

test_that("models without a num_chains field (one chain per core) use num_cores", {
  m_fit <- sigsq_model(3, 22)
  m_old <- m_fit
  m_old$num_chains <- NULL
  m_old$num_cores <- 3
  expect_equal(bartMachine:::bart_machine_get_num_chains(m_old), 3)
  expect_equal(get_sigsqs(m_old, verbose = FALSE), get_sigsqs(m_fit, verbose = FALSE))
  expect_equal(bartMachine:::sigsq_est(m_old), mean(get_sigsqs(m_fit, verbose = FALSE)))
})

test_that("prediction intervals draw the noise of each kept sample from its own sigma^2", {
  #with sigma^2 draws of chain 1's start and burn-in (as before 1.4.5), the intervals can be far off; now their
  #width matches that implied by the posterior samples and the kept sigma^2 draws
  m_fit <- sigsq_model(2, 41, num_burn_in = 30)
  X_new <- m_fit$X[1:3, , drop = FALSE]
  post <- bart_machine_get_posterior(m_fit, X_new)$y_hat_posterior_samples
  s <- get_sigsqs(m_fit, verbose = FALSE)
  set.seed(1)
  pi_r <- t(apply(post, 1, function(mu) {
    g <- sample.int(length(s), 20000, replace = TRUE)
    quantile(rnorm(length(g), mu[g], sqrt(s[g])), c(.025, .975))
  }))
  pi_j <- calc_prediction_intervals(m_fit, X_new, num_samples_per_data_point = 20000)
  expect_equal(unname(pi_j), unname(pi_r), tolerance = 0.05)
})
