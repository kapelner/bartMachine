# thin = k: each chain runs k Gibbs sweeps after burn-in per kept draw and keeps the last of them.

thin_data <- function(classification = FALSE, missing = FALSE, n = 80) {
  set.seed(BART_TESTS$seed)
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  y <- 3 * X$x1 + 2 * X$x2 + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  if (missing) {
    X$x1[sample(n, 15)] <- NA
  }
  list(X = X, y = y)
}

thin_fit <- function(cores = 1, classification = FALSE, missing = FALSE, ...) {
  d <- thin_data(classification, missing)
  args <- list(X = d$X, y = d$y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 60,
               seed = BART_TESTS$seed, verbose = FALSE)
  if (missing) {
    args$use_missing_data <- TRUE
  }
  args[names(list(...))] <- list(...)
  with_num_cores(cores, do.call(bartMachine, args))
}

thin_outputs <- function(m, classification = FALSE) {
  new_X <- thin_data(classification)$X[1:7, ]
  out <- list(
    posterior = bart_machine_get_posterior(m, new_X)$y_hat_posterior_samples,
    num_nodes = bartMachine:::get_tree_num_nodes_and_leaves(m),
    depths = bartMachine:::get_tree_depths(m),
    var_counts = get_var_counts_over_chain(m),
    mh_after = rJava::.jcall(m$java_bart_machine, "[[Z", "getAcceptRejectMHsAfterBurnIn", 1L, simplify = TRUE)
  )
  if (classification) {
    out$p_hat_train <- m$p_hat_train
  } else {
    out$y_hat_train <- m$y_hat_train
    out$sigsqs <- get_sigsqs(m)
    out$sigsqs_all <- get_sigsqs(m, after_burn_in = FALSE)
  }
  out
}

test_that("thin = 1 is identical to not passing thin", {
  skip_on_cran()
  for (classification in c(FALSE, TRUE)) {
    for (cores in c(1, 2)) {
      for (chains in list(NULL, 3L)) {
        a <- thin_outputs(thin_fit(cores, classification, dispersed_starts = TRUE, num_chains = chains), classification)
        b <- thin_outputs(thin_fit(cores, classification, dispersed_starts = TRUE, num_chains = chains, thin = 1L), classification)
        expect_identical(a, b)
      }
    }
  }
})

test_that("thin = k keeps the right number of draws per chain and in total", {
  skip_on_cran()
  # 61 is not a multiple of 3 chains: each chain keeps ceiling(61 / 3) = 21 draws and the pooled chain the first 61
  m <- thin_fit(1, num_chains = 3L, thin = 3L, num_iterations_after_burn_in = 61)
  expect_identical(m$thin, 3L)
  X_new <- thin_data()$X[1:5, ]
  expect_equal(dim(bart_machine_get_posterior(m, X_new)$y_hat_posterior_samples), c(5L, 61L))
  expect_length(get_sigsqs(m), 61L)
  expect_equal(nrow(get_var_counts_over_chain(m)), 61L)
  # every sweep is in the sigma^2 record: 1 + burn-in + 3 chains x 3 x 21
  expect_length(get_sigsqs(m, after_burn_in = FALSE), 1L + 20L + 3L * 3L * 21L)
  expect_equal(dim(bartMachine:::get_sigsqs_by_chain(m)), c(21L, 3L))
  expect_equal(dim(bartMachine:::get_sigsqs_by_chain(m, kept_only = FALSE)), c(63L, 3L))
  expect_equal(dim(bartMachine:::get_num_leaves_by_chain(m)), c(21L, 3L))
  expect_equal(nrow(bartMachine:::get_tree_num_nodes_and_leaves(m)), 3L * 21L)
  # the Metropolis-Hastings record keeps every sweep after burn-in
  mh <- rJava::.jcall(m$java_bart_machine, "[[Z", "getAcceptRejectMHsAfterBurnIn", 1L, simplify = TRUE)
  expect_equal(nrow(mh), 3L * 21L)
  # the kept sigma^2 draws are the last of every 3 sweeps after burn-in and are those the Java getter returns
  expect_identical(get_sigsqs(m), as.vector(bartMachine:::get_sigsqs_by_chain(m))[1:61])
  expect_equal(get_sigsqs(m), rJava::.jcall(m$java_bart_machine, "[D", "getGibbsSamplesSigsqsAfterBurnIn"))
  all_post <- bartMachine:::get_sigsqs_by_chain(m, kept_only = FALSE)
  expect_identical(bartMachine:::get_sigsqs_by_chain(m), all_post[c(3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36, 39, 42, 45, 48, 51, 54, 57, 60, 63), ])
})

test_that("the draws kept with thin = 2 are every 2nd sweep of the unthinned chains with the same seed", {
  skip_on_cran()
  # the thinned-out sweeps are sampled exactly as the kept ones (only their trees are not stored), so the chains are
  # the same sweep for sweep
  for (classification in c(FALSE, TRUE)) {
    for (cores in c(1, 2)) {
      thinned <- thin_fit(cores, classification, missing = TRUE, dispersed_starts = TRUE, num_chains = 2L,
                          num_iterations_after_burn_in = 60, thin = 2L)
      unthinned <- thin_fit(cores, classification, missing = TRUE, dispersed_starts = TRUE, num_chains = 2L,
                            num_iterations_after_burn_in = 120)
      a <- thin_outputs(thinned, classification)
      b <- thin_outputs(unthinned, classification)
      # chain c keeps unthinned draws 2, 4, ..., 60 of its 60 (pooled: 2, 4, ..., 60, 62, ..., 120)
      kept <- seq(2, 120, by = 2)
      expect_identical(a$posterior, b$posterior[, kept])
      expect_identical(a$num_nodes, b$num_nodes[kept, ])
      expect_identical(a$depths, b$depths[kept, ])
      expect_identical(a$var_counts, b$var_counts[kept, ])
      expect_identical(a$mh_after, b$mh_after)
      if (!classification) {
        expect_identical(a$sigsqs, b$sigsqs[kept])
        expect_identical(a$sigsqs_all, b$sigsqs_all)
      }
      # the in-sample posterior mean is the average over the kept draws
      train_post <- bart_machine_get_posterior(thinned, thin_data(classification, TRUE)$X)$y_hat_posterior_samples
      if (classification) {
        expect_equal(thinned$p_hat_train, rowMeans(train_post), tolerance = 1e-12)
      } else {
        expect_equal(thinned$y_hat_train, rowMeans(train_post), tolerance = 1e-12)
      }
    }
  }
})

test_that("thin is validated", {
  skip_on_cran()
  d <- thin_data()
  for (bad in list(0, -1, 1.5, NA, "2", c(1, 2), NULL)) {
    expect_error(bartMachine(d$X, d$y, thin = bad, verbose = FALSE), "thin")
  }
  expect_error(build_bart_machine(d$X, d$y, thin = 0, verbose = FALSE), "thin")
  expect_error(bartMachineCV(d$X, d$y, thin = 0), "thin")
  # an integer-valued double is fine
  expect_identical(thin_fit(thin = 2)$thin, 2L)
})

test_that("predictions, intervals, diagnostics and summaries work with thinning", {
  skip_on_cran()
  m <- thin_fit(1, num_chains = 2L, thin = 4L)
  X_new <- thin_data()$X[1:5, ]
  pred <- predict(m, X_new)
  expect_length(pred, 5L)
  ci <- calc_credible_intervals(m, X_new)
  pi <- calc_prediction_intervals(m, X_new)
  expect_true(all(ci[, 1] <= pred & pred <= ci[, 2]))
  expect_true(all(pi[, 1] < pi[, 2]))
  diag <- bart_machine_convergence_diagnostics(m, num_rows = 5, verbose = FALSE)
  expect_identical(diag$thin, 4L)
  expect_identical(diag$draws_per_chain, 30L)
  expect_equal(diag$draws_per_chain_f, 30)
  expect_true(all(c("sigsq", "num_leaves") %in% diag$diagnostics$quantity))
  expect_true(any(grepl("thinned (1 of every 4 sweeps kept)", capture.output(print(diag)), fixed = TRUE)))
  expect_true(any(grepl("Thinning ON", capture.output(print(m)), fixed = TRUE)))
  expect_s3_class(bartMachine:::plot_sigsqs_convergence_diagnostics(m), "ggplot")
  # classification
  mc <- thin_fit(1, classification = TRUE, num_chains = 2L, thin = 3L)
  expect_length(predict(mc, thin_data(TRUE)$X[1:5, ], type = "prob", verbose = FALSE), 5L)
  expect_identical(bart_machine_convergence_diagnostics(mc, num_rows = 5, verbose = FALSE)$draws_per_chain, 30L)
})

test_that("models duplicated internally keep thin and models without it mean thin = 1", {
  skip_on_cran()
  m <- thin_fit(1, thin = 3L)
  expect_identical(bartMachine:::bart_machine_duplicate(m)$thin, 3L)
  m$thin <- NULL
  expect_identical(bartMachine:::bart_machine_get_thin(m), 1L)
  expect_identical(bartMachine:::bart_machine_duplicate(m)$thin, 1L)
})

test_that("a model saved by bartMachine 1.4.4 (without thin) loads as thin = 1", {
  skip_on_cran()
  fixture <- readRDS(test_path("fixtures", "bartMachine_1.4.4_serialized.rds"))
  bm <- fixture$bm_reg
  expect_null(bm$thin)
  expect_identical(bartMachine:::bart_machine_get_thin(bm), 1L)
  bm <- bartMachine:::check_serialization(bm)
  expect_identical(rJava::.jcall(bm$java_bart_machine, "I", "getThin"), 1L)
  expect_equal(predict(bm, fixture$X_new), fixture$pred_reg, tolerance = 1e-10)
  expect_length(get_sigsqs(bm), bm$num_iterations_after_burn_in)
  expect_s3_class(bart_machine_convergence_diagnostics(bm, num_rows = 3, verbose = FALSE), "bartMachine_convergence")
})

test_that("bartMachineCV and k_fold_cv pass thin on to their fits", {
  skip_on_cran()
  d <- thin_data(n = 60)
  folds <- rep(1:2, length.out = 60)
  cv_args <- list(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), folds_vec = folds,
                  num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3)
  cv1 <- do.call(bartMachineCV, cv_args)
  cv1_explicit <- do.call(bartMachineCV, c(cv_args, list(thin = 1L)))
  cv3 <- do.call(bartMachineCV, c(cv_args, list(thin = 3L)))
  expect_identical(cv1$thin, 1L)
  expect_identical(cv3$thin, 3L)
  expect_identical(cv1$cv_stats, cv1_explicit$cv_stats)
  # the cross-validation fits are thinned too (the Java fold builds for regression)
  expect_false(identical(cv1$cv_stats[, "oos_error"], cv3$cv_stats[, "oos_error"]))
  kf1 <- k_fold_cv(d$X, d$y, folds_vec = folds, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3)
  kf3 <- k_fold_cv(d$X, d$y, folds_vec = folds, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3, thin = 3L)
  expect_false(identical(kf1$y_hat, kf3$y_hat))
  # classification fits its folds in R
  dc <- thin_data(classification = TRUE, n = 60)
  cvc <- bartMachineCV(dc$X, dc$y, num_tree_cvs = 5, k_cvs = 2, folds_vec = folds, num_burn_in = 5,
                       num_iterations_after_burn_in = 10, seed = 3, thin = 2L)
  expect_identical(cvc$thin, 2L)
  kfc1 <- k_fold_cv(dc$X, dc$y, folds_vec = folds, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3)
  kfc2 <- k_fold_cv(dc$X, dc$y, folds_vec = folds, num_trees = 5, num_burn_in = 5, num_iterations_after_burn_in = 10, seed = 3, thin = 2L)
  expect_false(identical(kfc1$phat, kfc2$phat))
})
