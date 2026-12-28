# num_chains decouples the number of Gibbs chains from the number of cores.

chains_data <- function(classification = FALSE) {
  set.seed(BART_TESTS$seed)
  n <- 80
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  y <- 3 * X$x1 + 2 * X$x2 + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  list(X = X, y = y)
}

# everything a seeded fit produces that depends on its chains
chains_fit_outputs <- function(cores, classification = FALSE, ...) {
  d <- chains_data(classification)
  with_num_cores(cores, {
    m <- bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 20, num_samples = 61,
                     seed = BART_TESTS$seed, verbose = FALSE, ...)
    new_X <- d$X[1:7, ]
    out <- list(
      num_chains = m$num_chains,
      posterior = bart_machine_get_posterior(m, new_X)$y_hat_posterior_samples,
      credible = calc_credible_intervals(m, new_X)
    )
    if (classification) {
      out$p_hat_train <- m$p_hat_train
      out$prob <- predict(m, new_X, type = "prob", verbose = FALSE)
    } else {
      out$y_hat_train <- m$y_hat_train
      out$pred <- predict(m, new_X)
      out$sigsqs <- get_sigsqs(m, after_burn_in = FALSE, verbose = FALSE)
      out$prediction <- calc_prediction_intervals(m, new_X)
    }
    out
  })
}

test_that("by default there is one chain per core and num_chains = num_cores gives the same model", {
  for (cores in c(1, 2, 4)) {
    default <- chains_fit_outputs(cores)
    expect_equal(default$num_chains, cores)
    # the same chains run on one core: identical posterior samples, sigsqs and posterior means
    expect_identical(chains_fit_outputs(1, num_chains = cores)[-1], default[-1])
  }
  m <- with_num_cores(2, cov_reg_model())
  expect_equal(m$num_chains, 2)
  expect_true(m$chains_follow_cores)
  out <- capture.output(print(m))
  expect_true(any(grepl(if (bart_machine_build_info()$openmp) "on 2 cores, 5 trees" else "on 1 core, 2 chains, 5 trees", out, fixed = TRUE)))
})

test_that("a build without OpenMP says that it used one core, with the same chains and results", {
  with_openmp <- with_num_cores(3, cov_reg_model(seed = 4))
  local_mocked_bindings(bart_machine_build_info = function() list(openmp = FALSE), .package = "bartMachine")
  without <- with_num_cores(3, cov_reg_model(seed = 4))
  expect_equal(without$num_cores, 1)
  expect_equal(without$num_chains, 3)
  expect_identical(without$y_hat_train, with_openmp$y_hat_train)
  out <- capture.output(s <- summary(without))
  expect_true(any(grepl("on 1 core, 3 chains, 5 trees", out, fixed = TRUE)))
  expect_equal(s$num_cores, 1)
  expect_equal(with_num_cores(3, bartMachine:::refit_settings(without))$num_chains, 3)
  old <- bart_machine_num_cores()
  on.exit(set_bart_machine_num_cores(old, verbose = FALSE), add = TRUE)
  expect_output(set_bart_machine_num_cores(3, verbose = TRUE), "compiled without OpenMP and uses one core. By default a model has 3 chains")
  expect_equal(bart_machine_num_cores(), 3)
  expect_output(set_bart_machine_num_cores(1, verbose = TRUE), "now using 1 cores")
})

test_that("with num_chains and a seed, results are identical for any number of cores", {
  for (classification in c(FALSE, TRUE)) {
    one_core <- chains_fit_outputs(1, classification, num_chains = 4)
    expect_equal(one_core$num_chains, 4)
    expect_equal(ncol(one_core$posterior), 61)
    expect_identical(chains_fit_outputs(2, classification, num_chains = 4), one_core)
    expect_identical(chains_fit_outputs(4, classification, num_chains = 4), one_core)
  }
})

test_that("more chains than cores and fewer chains than cores both work", {
  more <- chains_fit_outputs(2, num_chains = 5) #5 chains on 2 threads
  expect_identical(chains_fit_outputs(1, num_chains = 5), more)
  fewer <- chains_fit_outputs(4, num_chains = 3) #3 chains on 4 cores
  expect_identical(chains_fit_outputs(1, num_chains = 3), fewer)
  for (res in list(more, fewer)) {
    expect_equal(ncol(res$posterior), 61)
    expect_true(all(is.finite(res$pred)))
  }
  # a single chain on many cores
  expect_identical(chains_fit_outputs(4, num_chains = 1)[-1], chains_fit_outputs(1)[-1])
})

test_that("per-chain diagnostics, printing and refits use the number of chains", {
  m <- with_num_cores(2, cov_reg_model(num_chains = 3, num_samples = 12))
  expect_equal(m$num_cores, if (bart_machine_build_info()$openmp) 2 else 1)
  expect_equal(m$num_chains, 3)
  expect_false(m$chains_follow_cores)
  mh <- bartMachine:::get_mh_acceptance_reject(m)
  expect_length(mh$a_r_after_burn_in, 3)
  expect_equal(nrow(mh$a_r_after_burn_in[[1]]), 4)
  expect_equal(nrow(bartMachine:::get_tree_depths(m)), 12)
  expect_equal(nrow(bartMachine:::get_tree_num_nodes_and_leaves(m)), 12)
  p <- bartMachine:::plot_mh_acceptance_reject(m)
  expect_s3_class(p, "ggplot")
  expect_equal(nlevels(p$layers[[3]]$data$core), 3)
  out <- capture.output(print(m))
  expect_true(any(grepl(if (bart_machine_build_info()$openmp) "on 2 cores, 3 chains, 5 trees" else "on 1 core, 3 chains, 5 trees", out, fixed = TRUE)))
  # refits (e.g. for variable importance) keep the user's number of chains
  expect_equal(with_num_cores(1, bartMachine:::refit_settings(m))$num_chains, 3)
  # models built before num_chains existed have one chain per core
  m$num_chains <- NULL
  m$num_cores <- 2
  expect_equal(bartMachine:::bart_machine_get_num_chains(m), 2)
})

test_that("num_chains is validated and passed on by bartMachineCV", {
  d <- cov_data()
  expect_error(cov_fit(d$X, d$y, num_chains = 0), "num_chains")
  expect_error(cov_fit(d$X, d$y, num_chains = 1.5), "num_chains")
  expect_error(bartMachineCV(d$X, d$y, num_chains = 0), "num_chains")
  cv <- bartMachineCV(d$X, d$y, num_trees_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2,
                      num_chains = 3, num_burn_in = 5, num_samples = 10)
  expect_equal(cv$num_chains, 3)
})
