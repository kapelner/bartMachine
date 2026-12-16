# dispersed_starts starts each Gibbs chain from trees drawn from the tree prior instead of from stumps.

dispersed_data <- function(classification = FALSE, missing = FALSE) {
  set.seed(BART_TESTS$seed)
  n <- 80
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  y <- 3 * X$x1 + 2 * X$x2 + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  if (missing) {
    X$x1[sample(n, 15)] <- NA
    X$x3[sample(n, 10)] <- NA
  }
  list(X = X, y = y)
}

dispersed_fit <- function(cores, classification = FALSE, missing = FALSE, ...) {
  d <- dispersed_data(classification, missing)
  args <- list(X = d$X, y = d$y, num_trees = 10, num_burn_in = 20, num_iterations_after_burn_in = 61,
               seed = BART_TESTS$seed, verbose = FALSE)
  if (missing) {
    args$use_missing_data <- TRUE
  }
  args[names(list(...))] <- list(...)
  with_num_cores(cores, {
    set.seed(BART_TESTS$seed) #the libraries of random draws come from R's generator
    do.call(bartMachine, args)
  })
}

# everything a seeded fit produces that depends on its chains
dispersed_fit_outputs <- function(cores, classification = FALSE, missing = FALSE, ...) {
  m <- dispersed_fit(cores, classification, missing, ...)
  new_X <- dispersed_data(classification, missing)$X[1:7, ]
  out <- list(
    posterior = bart_machine_get_posterior(m, new_X)$y_hat_posterior_samples,
    depths = bartMachine:::get_tree_depths(m),
    num_nodes = bartMachine:::get_tree_num_nodes_and_leaves(m)
  )
  if (classification) {
    out$p_hat_train <- m$p_hat_train
  } else {
    out$y_hat_train <- m$y_hat_train
    out$sigsqs <- get_sigsqs(m, after_burn_in = FALSE, verbose = FALSE)
  }
  out
}

# the trees of the zeroth (starting) Gibbs sample of chain 1: with no burn-in it is the first kept sample
starting_trees <- function(m) {
  stopifnot(m$num_burn_in == 0)
  extract_raw_node_data(m, g = 1)
}

all_nodes <- function(node) {
  if (node$isLeaf) {
    return(list(node))
  }
  c(list(node), all_nodes(node$left), all_nodes(node$right))
}

test_that("dispersed_starts = FALSE is the default and gives the same model as before", {
  for (classification in c(FALSE, TRUE)) {
    expect_identical(dispersed_fit_outputs(2, classification, dispersed_starts = FALSE),
                     dispersed_fit_outputs(2, classification))
    expect_identical(dispersed_fit_outputs(1, classification, num_chains = 3, dispersed_starts = FALSE),
                     dispersed_fit_outputs(1, classification, num_chains = 3))
  }
  m <- cov_reg_model()
  expect_false(m$dispersed_starts)
  expect_false(any(grepl("Dispersed", capture.output(print(m)))))
  # the chains start from stumps
  m0 <- dispersed_fit(2, num_burn_in = 0, num_chains = 2)
  depths <- bartMachine:::get_tree_depths(m0)
  expect_true(all(depths[c(1, 32), ] == 0)) #the starting samples of chains 1 and 2 (31 samples per chain)
})

test_that("with dispersed_starts, a seed and num_chains, results are identical for any number of cores", {
  for (classification in c(FALSE, TRUE)) {
    one_core <- dispersed_fit_outputs(1, classification, num_chains = 4, dispersed_starts = TRUE)
    expect_identical(dispersed_fit_outputs(2, classification, num_chains = 4, dispersed_starts = TRUE), one_core)
    expect_identical(dispersed_fit_outputs(4, classification, num_chains = 4, dispersed_starts = TRUE), one_core)
    # the starting trees change the chains
    expect_false(identical(dispersed_fit_outputs(1, classification, num_chains = 4), one_core))
  }
  # reproducible with a seed and one chain per core
  expect_identical(dispersed_fit_outputs(2, dispersed_starts = TRUE), dispersed_fit_outputs(2, dispersed_starts = TRUE))
})

test_that("the starting trees are drawn from the tree prior", {
  for (classification in c(FALSE, TRUE)) {
    m <- dispersed_fit(2, classification, num_trees = 50, num_burn_in = 0, num_iterations_after_burn_in = 20,
                       num_chains = 2, dispersed_starts = TRUE)
    expect_true(m$dispersed_starts)
    depths <- bartMachine:::get_tree_depths(m)
    start_1 <- depths[1, ]
    start_2 <- depths[11, ] #10 samples per chain
    # the root splits with probability alpha = 0.95, so nearly all of the 50 trees are not stumps
    expect_gt(mean(start_1 > 0), 0.8)
    expect_gt(mean(start_2 > 0), 0.8)
    expect_false(identical(start_1, start_2)) #each chain draws its own starting trees
    # the starting leaf values are draws from the leaf prior, not 0
    trees <- starting_trees(m)
    leaf_vals <- unlist(lapply(trees, function(tree) {
      sapply(Filter(function(node) node$isLeaf, all_nodes(tree)), function(node) node$y_pred)
    }))
    expect_true(all(is.finite(leaf_vals)))
    expect_true(all(leaf_vals != 0))
    expect_true(all(is.finite(if (classification) m$p_hat_train else m$y_hat_train)))
  }
  # alpha = 0: every node stays a leaf
  m <- dispersed_fit(1, num_burn_in = 0, num_iterations_after_burn_in = 5, alpha = 0, dispersed_starts = TRUE)
  expect_true(all(bartMachine:::get_tree_depths(m)[1, ] == 0))
  # alpha = 1 and beta = 0: every node splits until it cannot, i.e. one leaf per observation (the x's have no ties)
  m <- dispersed_fit(1, num_trees = 3, num_burn_in = 0, num_iterations_after_burn_in = 5, alpha = 1, beta = 0,
                     dispersed_starts = TRUE)
  expect_equal(bartMachine:::get_tree_num_nodes_and_leaves(m)[1, ], rep(2 * 80 - 1, 3))
  # the root splits with probability alpha, the proportion of non-stumps is near it
  m <- dispersed_fit(1, num_trees = 400, num_burn_in = 0, num_iterations_after_burn_in = 5, alpha = 0.5,
                     dispersed_starts = TRUE)
  expect_equal(mean(bartMachine:::get_tree_depths(m)[1, ] > 0), 0.5, tolerance = 0.2)
})

test_that("the starting trees respect the interaction constraints and the covariate prior", {
  # x1 and x2 may only interact with each other
  m <- dispersed_fit(1, num_trees = 5, num_burn_in = 0, num_iterations_after_burn_in = 5, alpha = 1, beta = 0,
                     interaction_constraints = list(c(1, 2)), dispersed_starts = TRUE)
  constrained <- 0 : 1 #the Java indices of x1 and x2
  num_checked <- 0
  for (tree in starting_trees(m)) {
    for (node in all_nodes(tree)) {
      if (!node$isLeaf && node$splitAttributeM %in% constrained) {
        for (daughter in list(node$left, node$right)) {
          if (!daughter$isLeaf) {
            expect_true(daughter$splitAttributeM %in% constrained)
            num_checked <- num_checked + 1
          }
        }
      }
    }
  }
  expect_gt(num_checked, 0)
  # a covariate prior that strongly favors x3
  m <- dispersed_fit(1, num_trees = 50, num_burn_in = 0, num_iterations_after_burn_in = 5,
                     cov_prior_vec = c(1, 1, 100), dispersed_starts = TRUE)
  split_vars <- unlist(lapply(starting_trees(m), function(tree) {
    sapply(Filter(function(node) !node$isLeaf, all_nodes(tree)), function(node) node$splitAttributeM)
  }))
  expect_gt(mean(split_vars == 2), 0.8)
})

test_that("dispersed_starts works with missing data", {
  for (classification in c(FALSE, TRUE)) {
    one_core <- dispersed_fit_outputs(1, classification, missing = TRUE, num_chains = 2, dispersed_starts = TRUE)
    expect_identical(dispersed_fit_outputs(2, classification, missing = TRUE, num_chains = 2, dispersed_starts = TRUE),
                     one_core)
    expect_true(all(is.finite(one_core$posterior)))
  }
  m <- dispersed_fit(1, missing = TRUE, num_trees = 50, num_burn_in = 0, num_iterations_after_burn_in = 5,
                     dispersed_starts = TRUE)
  expect_gt(mean(bartMachine:::get_tree_depths(m)[1, ] > 0), 0.8)
  d <- dispersed_data(missing = TRUE)
  expect_true(all(is.finite(predict(m, d$X))))
})

test_that("dispersed_starts is stored, printed, kept by duplicates and validated", {
  m <- cov_reg_model(dispersed_starts = TRUE)
  expect_true(m$dispersed_starts)
  expect_true(any(grepl("Dispersed starting trees ON", capture.output(print(m)), fixed = TRUE)))
  dup <- bartMachine:::bart_machine_duplicate(m)
  expect_true(dup$dispersed_starts)
  # models built before dispersed_starts existed started from stumps
  m$dispersed_starts <- NULL
  expect_false(bartMachine:::bart_machine_duplicate(m)$dispersed_starts)
  d <- cov_data()
  for (bad in list(NA, "yes", 1, c(TRUE, FALSE), NULL)) {
    expect_error(cov_fit(d$X, d$y, dispersed_starts = bad), "dispersed_starts")
  }
  expect_error(build_bart_machine(d$X, d$y, dispersed_starts = "yes"), "dispersed_starts")
  expect_error(bartMachineCV(d$X, d$y, dispersed_starts = NA), "dispersed_starts")
  cv <- bartMachineCV(d$X, d$y, num_tree_cvs = 5, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), k_folds = 2,
                      dispersed_starts = TRUE, num_burn_in = 5, num_iterations_after_burn_in = 10)
  expect_true(cv$dispersed_starts)
})
