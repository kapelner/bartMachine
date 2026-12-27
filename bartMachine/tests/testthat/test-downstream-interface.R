# bartMan and bartXViz (CRAN) read bartMachine models through the fields and functions below. They are not dependencies of
# bartMachine, so these tests check the surface they use directly: renaming or removing any of it breaks those packages.
# bartMan also calls the Java object of 1.x models for the raw trees, which bartMachine >= 2.0 cannot keep: extract_raw_node_data() gives
# the same fields.

downstream_fit <- function(classification = FALSE) {
  set.seed(BART_TESTS$seed)
  n <- 60
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = factor(sample(c("a", "b"), n, replace = TRUE)))
  y <- 3 * X$x1 + 2 * X$x2 + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  bartMachine(X, y, num_trees = 5, num_burn_in = 20, num_samples = 12, num_chains = 3,
              seed = BART_TESTS$seed, verbose = FALSE)
}

test_that("the model fields bartMan and bartXViz read exist", {
  m <- downstream_fit()
  for (field in c("fit", "num_iterations_after_burn_in", "num_burn_in", "num_trees", "p", "X",
                  "training_data_features", "training_data_features_with_missing_features",
                  "model_matrix_training_data", "pred_type", "y_hat_train",
                  "replace_missing_data_with_x_j_bar", "impute_missingness_with_rf_impute")) {
    expect_false(is.null(m[[field]]), info = field)
  }
  #bartMan drops the last column of model_matrix_training_data as the response
  expect_equal(ncol(m$model_matrix_training_data), m$p + 1)
  expect_equal(colnames(m$model_matrix_training_data)[seq_len(m$p)], m$training_data_features)
  mc <- downstream_fit(classification = TRUE)
  expect_s3_class(mc$y_hat_train, "factor")
  expect_length(mc$p_hat_train, length(mc$y_hat_train))
})

test_that("extract_raw_node_data gives the node fields bartMan reads for every kept sample", {
  m <- downstream_fit()
  for (g in c(1, m$num_iterations_after_burn_in)) {
    trees <- extract_raw_node_data(m, g)
    expect_length(trees, m$num_trees)
    count <- c(0, 0)
    walk <- function(node, depth) {
      expect_identical(node$depth, depth)
      expect_type(node$isLeaf, "logical")
      expect_type(node$n_eta, "integer")
      expect_type(node$string_location, "character")
      expect_identical(node$is_stump, node$isLeaf && depth == 0L)
      if (node$isLeaf) {
        expect_type(node$y_pred, "double")
        # since 2.3.0 a fit keeps no leaf averages of the response (smaller models), so y_avg and the posterior mean of the leaf
        # value, which needs it, are NA (models of 2.0 to 2.2 have them); the posterior variance needs only the leaf's count
        expect_true(is.na(node$y_avg) && is.na(node$posterior_mean))
        expect_true(is.finite(node$posterior_var) && node$posterior_var > 0)
        count[1] <<- count[1] + 1
      } else {
        expect_type(node$splitAttributeM, "integer")
        expect_type(node$splitValue, "double")
        expect_identical(node$n_eta, node$left$n_eta + node$right$n_eta)
        count[2] <<- count[2] + 1
        walk(node$left, depth + 1L)
        walk(node$right, depth + 1L)
      }
    }
    for (tree in trees) {
      expect_identical(tree$n_eta, m$n)
      walk(tree, 0L)
    }
    expect_equal(sum(count), sum(bartMachine:::get_tree_num_nodes_and_leaves(m)[g, ]))
    expect_equal(count[2], sum(get_var_counts_over_chain(m)[g, ]))
  }
})

test_that("the functions bartMan and bartXViz call keep their signatures and shapes", {
  m <- downstream_fit()
  vc <- get_var_counts_over_chain(m)
  #one row per kept Gibbs sample, one column per predictor; bartMan sums it over the rows
  expect_equal(dim(vc), c(m$num_iterations_after_burn_in, m$p))
  expect_equal(colnames(vc), m$training_data_features)
  expect_length(get_var_props_over_chain(m), m$p)
  #bartMan's trace plot reads the whole record (after_burn_in = FALSE): the first chain's start, burn-in, m kept draws and
  #final draw, then the m kept draws of every other chain; after_burn_in = TRUE gives the draws of the kept trees
  sigsqs <- get_sigsqs(m, after_burn_in = FALSE, verbose = FALSE)
  num_chains <- bartMachine:::bart_machine_get_num_chains(m)
  share <- ceiling(m$num_iterations_after_burn_in / num_chains)
  expect_length(sigsqs, 1 + m$num_burn_in + num_chains * share)
  kept <- c(sigsqs[m$num_burn_in + seq_len(share)], sigsqs[-seq_len(1 + m$num_burn_in + share)])
  expect_equal(get_sigsqs(m, verbose = FALSE), kept[seq_len(m$num_iterations_after_burn_in)])
  post <- bart_machine_get_posterior(m, m$X)$y_hat_posterior_samples
  expect_equal(dim(post), c(nrow(m$X), m$num_iterations_after_burn_in))
  expect_length(predict(m, new_data = m$X), nrow(m$X))
  #SuperLearner and bartXViz build models with these arguments; one has another name since 2.1.0 and is accepted until 4.0.0
  expect_true(all(c("num_trees", "num_burn_in", "verbose", "alpha", "beta", "k", "q", "nu", "seed", "flush_indices_to_save_RAM") %in%
                    names(formals(bartMachine))))
  old <- suppressWarnings(bartMachine(m$X, m$y, num_trees = 2, num_burn_in = 2, num_iterations_after_burn_in = 7, verbose = FALSE))
  expect_equal(old$num_iterations_after_burn_in, 7)
})
