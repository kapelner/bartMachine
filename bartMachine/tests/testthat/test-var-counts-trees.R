# get_var_counts_over_chain(type = "trees") counts, for each predictor and kept sample, the trees that split on it at
# least once. Before 1.4.5 the engine made the running total binary at every tree, so every count was at most 2.

# the predictors (1-based model-matrix columns) that a tree from extract_raw_node_data() splits on, with repeats
tree_split_attributes <- function(node) {
  if (isTRUE(node$isLeaf)) return(integer(0))
  c(node$splitAttributeM + 1L, tree_split_attributes(node$left), tree_split_attributes(node$right))
}

test_that("type = \"trees\" counts the trees that use each predictor, checked by hand from the trees", {
  set.seed(BART_TESTS$seed)
  n <- 80
  X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n))
  y <- 5 * X$x1 + 3 * X$x2 + rnorm(n, sd = 0.3)
  m <- bartMachine(X, y, num_trees = 6, num_burn_in = 20, num_iterations_after_burn_in = 8, seed = 7, verbose = FALSE)
  trees_counts <- get_var_counts_over_chain(m, "trees")
  splits_counts <- get_var_counts_over_chain(m, "splits")
  expect_identical(dim(trees_counts), c(8L, 3L))
  for (g in seq_len(8)) {
    attributes <- lapply(extract_raw_node_data(m, g), tree_split_attributes)
    by_hand_trees <- Reduce(`+`, lapply(attributes, function(a) tabulate(unique(a), nbins = 3)))
    by_hand_splits <- Reduce(`+`, lapply(attributes, function(a) tabulate(a, nbins = 3)))
    expect_identical(unname(trees_counts[g, ]), as.integer(by_hand_trees))
    expect_identical(unname(splits_counts[g, ]), as.integer(by_hand_splits))
  }
  expect_true(all(trees_counts <= m$num_trees))
  expect_true(all(trees_counts <= splits_counts))
  # x1 and x2 carry the signal, so with 6 trees some sample has more than 2 trees splitting on one of them
  expect_gt(max(trees_counts), 2L)
  expect_equal(unname(get_var_props_over_chain(m, "trees")), unname(colSums(trees_counts) / sum(trees_counts)))
})
