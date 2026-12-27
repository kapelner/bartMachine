# Makes fixtures/bartMachine_1.4.5_exports.rds: models written by bart_machine_export() of bartMachine 1.4.5 (the last
# release with the Java engine), with what that release itself computed from them on new data. test-import.R checks that
# bart_machine_import() reproduces it. Run with 1.4.5 installed:
#   Rscript make_bartMachine_1.4.5_exports.R <library holding 1.4.5>
options(java.parameters = c("-Xmx2g", "--add-modules=jdk.incubator.vector"))
library(bartMachine, lib.loc = c(commandArgs(TRUE)[1], .libPaths()))
stopifnot(packageVersion("bartMachine") == "1.4.5")
set.seed(145)
n <- 80
X <- data.frame(x1 = runif(n), x2 = rnorm(n), colour = factor(sample(c("red", "green", "blue"), n, TRUE)),
                size = sample(c("S", "M", "L"), n, TRUE), stringsAsFactors = FALSE)
y <- 5 * X$x1 + X$x2 + 2 * (X$colour == "red") + (X$size == "L") + rnorm(n, sd = 0.5)
holes <- X
holes$x1[sample(n, 12)] <- NA
holes$colour[sample(n, 8)] <- NA
X_new <- X[sample(n, 20), ]
X_new$x2 <- rnorm(20)
X_new_holes <- X_new
X_new_holes$x1[1:4] <- NA
X_new_holes$colour[3:6] <- NA
fit <- function(X, y, ...) bartMachine(X, y, num_trees = 8, num_burn_in = 30, num_iterations_after_burn_in = 31, seed = 5,
                                       num_chains = 2, verbose = FALSE, ...)
models <- list(
  regression = list(fit(X, y), X_new),
  classification = list(fit(X, factor(ifelse(y > median(y), "hi", "lo"))), X_new),
  missing_dummies = list(fit(holes, y, use_missing_data = TRUE, use_missing_data_dummies_as_covars = TRUE), X_new_holes),
  mean_imputation = list(fit(holes[c("x1", "x2", "colour")], y, replace_missing_data_with_x_j_bar = TRUE), X_new_holes[c("x1", "x2", "colour")]),
  rf_imputation = list(fit(holes[c("x1", "x2")], y, use_missing_data = TRUE, impute_missingness_with_rf_impute = TRUE), NULL))
out <- lapply(models, function(m) {
  bm <- m[[1]]; new <- m[[2]]
  file <- tempfile(fileext = ".rds")
  suppressWarnings(bart_machine_export(bm, file))
  list(exported = readRDS(file), X_new = new,
    posterior = if (!is.null(new)) bart_machine_get_posterior(bm, new)$y_hat_posterior_samples,
    prediction = if (!is.null(new)) predict(bm, new, verbose = FALSE),
    intervals = if (!is.null(new)) unname(calc_credible_intervals(bm, new)),
    splits = get_var_counts_over_chain(bm, "splits"), trees = get_var_counts_over_chain(bm, "trees"),
    depths = bartMachine:::get_tree_depths(bm)[1:31, ],
    sigsqs = if (bm$pred_type == "regression") get_sigsqs(bm))
})
saveRDS(out, "bartMachine_1.4.5_exports.rds", version = 3, compress = "xz")
