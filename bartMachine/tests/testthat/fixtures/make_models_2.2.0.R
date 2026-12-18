# Run with bartMachine 2.2.0 installed: Rscript make_models_2.2.0.R models_2.2.0.rds
# Models saved by bartMachine 2.2.0 (forest kept as arrays), with their predictions, for the tests of loading legacy models
suppressMessages(library(bartMachine))
stopifnot(packageVersion("bartMachine") == "2.2.0")
set.seed(5)
n = 60
X = data.frame(x1 = runif(n), x2 = runif(n), group = factor(sample(c("blue", "green", "red"), n, TRUE)))
y = 4 * X$x1 + (X$group == "red") + rnorm(n, sd = 0.3)
X_missing = X; X_missing$x1[c(3, 9)] = NA
y_class = factor(ifelse(y > 2.5, "high", "low"), levels = c("high", "low"))
fit = function(X, y, ...) bartMachine(X, y, num_trees = 8, num_burn_in = 30, num_samples = 60, seed = 3L, verbose = FALSE, ...)
regression = fit(X, y)
classification = fit(X_missing, y_class, use_missing_data = TRUE)
out = list(version = as.character(packageVersion("bartMachine")), X = X, X_missing = X_missing,
	regression = regression, classification = classification,
	regression_posterior = bart_machine_get_posterior(regression, X)$y_hat_posterior_samples,
	classification_prob = predict(classification, X_missing, type = "prob"),
	regression_nodes = extract_raw_node_data(regression, 1))
saveRDS(out, commandArgs(TRUE)[1], compress = "xz")
