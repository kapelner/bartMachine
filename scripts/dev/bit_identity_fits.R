# Seeded fits for scripts/dev/run bit-identity: Rscript bit_identity_fits.R <out.rds>. Saves a named list of numbers; the two
# versions compared must give identical() lists. Uses only argument names that 1.4.5 and 2.x both accept, so it can compare
# across releases (where differences are expected only for documented fixes). Add a fit here when an option needs guarding.
suppressMessages(library(bartMachine))
if (packageVersion("bartMachine") < "2.0.0") set_bart_machine_num_cores(1) # the Java engine was reproducible on one core only
out <- commandArgs(TRUE)[1]
set.seed(1)
n <- 200
X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n), x4 = factor(sample(c("a", "b", "c"), n, TRUE)))
y <- 10 * sin(pi * X$x1 * X$x2) + 5 * X$x3 + (X$x4 == "b") + rnorm(n)
y_class <- factor(ifelse(y > median(y), "yes", "no"))
X_missing <- X
X_missing$x1[sample(n, 30)] <- NA
X_missing$x3[X$x3 > 0.8 & runif(n) < 0.5] <- NA
# 2.3.0 made sparse = TRUE and (binary classification) sample_k = TRUE the defaults, which changes every seeded fit by design: from 2.2.0 on
# (where both exist) the fits ask for the old defaults explicitly, so that what is compared is everything else
old_defaults <- if (packageVersion("bartMachine") >= "2.2.0") list(sparse = FALSE, sample_k = FALSE) else list()
fit <- function(X, y, ...) do.call(bartMachine, c(list(X, y, num_trees = 20, num_burn_in = 50, seed = 7, verbose = FALSE), old_defaults, list(...)))
summarise <- function(m, X) {
  p <- predict(m, X)
  list(predictions = p, sigsqs = if (!m$pred_type == "classification") get_sigsqs(m) else NULL)
}
res <- list()
add <- function(name, m, X) { s <- summarise(m, X); res[paste0(name, "_", names(s))] <<- s }
add("regression", fit(X, y), X)
add("classification", fit(X, y_class), X)
add("missing", fit(X_missing, y, use_missing_data = TRUE), X_missing)
add("constraints", fit(X[, 1:3], y, interaction_constraints = list(c("x1", "x2"), "x3")), X[, 1:3])
add("chains", fit(X, y, num_chains = 2), X)
if (packageVersion("bartMachine") >= "2.2.0") { # the sparse prior and the sampled k: the defaults since 2.3.0, the same models where both versions sample k alike
  X_wide <- data.frame(X[, 1:3], matrix(runif(n * 300), n))
  y_rare <- factor(ifelse(y > quantile(y, 0.95), "yes", "no"))
  with_options <- function(X, y, ...) bartMachine(X, y, num_trees = 20, num_burn_in = 50, seed = 7, verbose = FALSE, ...)
  add("sparse", with_options(X, y, sparse = TRUE), X)
  add("sparse_wide", with_options(X_wide, y, sparse = TRUE), X_wide)
  add("sparse_wide_change", with_options(X_wide, y, sparse = TRUE, change_any_node = TRUE, num_warm_start = 5), X_wide)
  add("sampled_k", with_options(X, y_class, sparse = FALSE, sample_k = TRUE), X)
  add("sampled_k_rare", with_options(X, y_rare, sparse = TRUE, sample_k = TRUE), X)
  add("sampled_k_wide", with_options(X_wide, y_class, sparse = TRUE, sample_k = TRUE), X_wide)
}
if (exists("bart_machine_causal")) { # 2.3.0: the models built on the fits; sparse is given where a version may have another default
  more <- list(num_trees = 10, num_burn_in = 50, num_samples = 100, num_chains = 2, seed = 7)
  z <- as.integer(X$x1 + rnorm(n, sd = 0.5) > 0.5)
  time <- ceiling(5 * X$x2 + rexp(n))
  wrapper <- function(f, ...) do.call(f, c(list(...), more))
  res$causal_sparse <- wrapper(bart_machine_causal, X, z, y, sparse = TRUE)$cate_draws
  res$causal_uniform <- wrapper(bart_machine_causal, X, z, y, sparse = FALSE)$cate_draws
  res$causal_bcf <- wrapper(bart_machine_causal, X, z, y, method = "bcf")$cate_draws
  res$survival <- predict(wrapper(bart_machine_survival, X, time, z), X)$survival
  res$hurdle <- predict(wrapper(bart_machine_hurdle, X, pmax(0, y - 5)), X)$summary
  res$bcf <- wrapper(bart_machine_bcf, X, z, y, verbose = FALSE)$ate_draws
}
if (exists("bart_machine_update")) { # chains that start from another model's trees
  first <- function(y) fit(X[1:150, ], y[1:150], num_chains = 2)
  add("update", bart_machine_update(first(y), X[151:n, ], y[151:n], num_burn_in = 10, seed = 8, verbose = FALSE), X)
  add("update_class", bart_machine_update(first(y_class), X[151:n, ], y_class[151:n], num_burn_in = 10, seed = 8, verbose = FALSE), X)
}
res <- res[!vapply(res, is.null, TRUE)]
saveRDS(res, out)
cat("saved", length(res), "results to", out, "\n")
