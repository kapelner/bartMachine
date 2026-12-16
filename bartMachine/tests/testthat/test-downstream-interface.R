# bartMan and bartXViz (CRAN) read bartMachine models through the fields, functions and Java members below, without
# going through extract_raw_node_data(). They are not dependencies of bartMachine, so these tests check the surface they
# use directly: renaming or removing any of it breaks those packages.

downstream_fit <- function(classification = FALSE) {
  set.seed(BART_TESTS$seed)
  n <- 60
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = factor(sample(c("a", "b"), n, replace = TRUE)))
  y <- 3 * X$x1 + 2 * X$x2 + rnorm(n, sd = 0.3)
  if (classification) {
    y <- factor(ifelse(y > median(y), "yes", "no"))
  }
  bartMachine(X, y, num_trees = 5, num_burn_in = 20, num_iterations_after_burn_in = 12, num_chains = 3,
              seed = BART_TESTS$seed, verbose = FALSE)
}

test_that("the model fields bartMan and bartXViz read exist", {
  m <- downstream_fit()
  for (field in c("java_bart_machine", "num_iterations_after_burn_in", "num_burn_in", "num_trees", "p", "X",
                  "training_data_features", "training_data_features_with_missing_features",
                  "model_matrix_training_data", "pred_type", "y_hat_train")) {
    expect_false(is.null(m[[field]]), info = field)
  }
  #bartMan drops the last column of model_matrix_training_data as the response
  expect_equal(ncol(m$model_matrix_training_data), m$p + 1)
  expect_equal(colnames(m$model_matrix_training_data)[seq_len(m$p)], m$training_data_features)
  mc <- downstream_fit(classification = TRUE)
  expect_s3_class(mc$y_hat_train, "factor")
  expect_length(mc$p_hat_train, length(mc$y_hat_train))
})

test_that("extractRawNodeInformation and the tree node members bartMan reads work for every kept sample", {
  m <- downstream_fit()
  for (g in c(1, m$num_iterations_after_burn_in)) {
    #bartMan's extract_raw_node_dataSP() makes this exact call
    trees <- rJava::.jcall(m$java_bart_machine, "[LbartMachine/bartMachineTreeNode;", "extractRawNodeInformation",
                           as.integer(g - 1), simplify = TRUE)
    expect_length(trees, m$num_trees)
    root <- trees[[1]]
    expect_type(root$depth, "integer")
    expect_type(root$isLeaf, "logical")
    expect_type(root$n_eta, "integer")
    expect_type(root$splitAttributeM, "integer")
    expect_type(root$splitValue, "double")
    expect_type(root$y_pred, "double")
    expect_type(root$isStump(), "logical")
    expect_type(root$stringLocation(), "character")
    expect_true(rJava::is.jnull(root$left) || methods::is(root$left, "jobjRef"))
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
  #bartXViz's SuperLearner wrapper builds models with these arguments
  expect_true(all(c("num_trees", "num_burn_in", "verbose", "alpha", "beta", "k", "q", "nu",
                    "num_iterations_after_burn_in", "seed", "flush_indices_to_save_RAM") %in% names(formals(bartMachine))))
})
