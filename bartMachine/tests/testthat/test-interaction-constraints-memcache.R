# mem_cache_for_speed only caches work: with interaction constraints the draws must be the same with it on and off.
# They used to differ: the change step decided whether the node's original daughters can be grown after it had
# changed the node's split rule in place, so with the cache off (and with the cache on whenever a daughter's candidate
# predictors were not cached yet) a daughter's candidate predictors were those allowed under the proposed rule.

ic_memcache_data <- function(n = 90) {
  set.seed(1984)
  X <- data.frame(x1 = runif(n), x2 = rexp(n)^3, x3 = rbinom(n, 1, 0.5), x4 = sample(1:3, n, TRUE),
                  f = factor(sample(c("a", "b", "c"), n, TRUE)))
  y <- 3 * X$x1 + log1p(X$x2) + X$x3 + (X$f == "a") + rnorm(n, sd = 0.3)
  list(X = X, y = y)
}

ic_memcache_fit <- function(d, cores = 2, ...) {
  with_num_cores(cores, bartMachine(d$X, d$y, num_trees = 10, num_burn_in = 30, num_samples = 60,
    seed = 1984, num_chains = 2L, verbose = FALSE, ...))
}

ic_memcache_outputs <- function(m) {
  list(posterior = bart_machine_get_posterior(m, m$X[1:10, ])$y_hat_posterior_samples,
       sigsqs = get_sigsqs(m, after_burn_in = FALSE, verbose = FALSE))
}

test_that("mem_cache_for_speed on and off give the same draws with and without interaction constraints", {
  d <- ic_memcache_data()
  for (ic in list(NULL, list(c("x1", "x2"), "x3"), list(1, 2, 3))) {
    for (cores in c(1, 2)) {
      info <- paste("constraints", paste(deparse(ic), collapse = ""), "cores", cores)
      on <- ic_memcache_fit(d, cores = cores, interaction_constraints = ic)
      off <- ic_memcache_fit(d, cores = cores, interaction_constraints = ic, mem_cache_for_speed = FALSE)
      expect_identical(ic_memcache_outputs(off), ic_memcache_outputs(on), info = info)
      if (!is.null(ic)) {
        # the constraints hold in both: x3 never interacts with x1 or x2 (columns 1 to 3 of the model matrix)
        for (m in list(on, off)) {
          counts <- bartMachine:::bart_count_interactions_cpp(m$fit$forest)
          expect_equal(counts[1, 3] + counts[3, 1] + counts[2, 3] + counts[3, 2], 0, info = info)
          if (length(ic) == 3) {
            expect_equal(counts[1, 2] + counts[2, 1], 0, info = info)
          }
        }
      }
    }
  }
})

test_that("mem_cache_for_speed on and off give the same draws with interaction constraints and the split point grid", {
  d <- ic_memcache_data()
  ic <- list(c("x1", "x2"), "x3")
  on <- ic_memcache_fit(d, num_cuts = 25L, interaction_constraints = ic)
  off <- ic_memcache_fit(d, num_cuts = 25L, interaction_constraints = ic, mem_cache_for_speed = FALSE)
  expect_identical(ic_memcache_outputs(off), ic_memcache_outputs(on))
})

test_that("constraints apply along the whole path: predictors that share no group never interact", {
  d <- ic_memcache_data()
  # x1 may interact with x2 and with x3, but x2 and x3 share no group (1.x checked a node's parent only, so a path
  # x2 -> x1 -> x3 was allowed)
  m <- ic_memcache_fit(d, interaction_constraints = list(c("x1", "x2"), c("x1", "x3")))
  counts <- bartMachine:::bart_count_interactions_cpp(m$fit$forest)
  expect_equal(counts[2, 3] + counts[3, 2], 0)
  expect_gt(counts[1, 2], 0)
  expect_gt(counts[1, 3], 0)
  # a predictor in no group may be split on above the constrained ones but not below them
  forest <- bartMachine:::forest_arrays(m)
  walk <- function(start, node, above) {
    j <- forest$split_attribute[start + node]
    if (j < 0) return(TRUE)
    if (any(above < 3) && j >= 3) return(FALSE)
    walk(start, forest$left_child[start + node], c(above, j)) && walk(start, forest$left_child[start + node] + 1L, c(above, j))
  }
  starts <- forest$tree_start[-length(forest$tree_start)] + 1L
  expect_true(all(vapply(starts, walk, NA, node = 0L, above = integer(0))))
})
