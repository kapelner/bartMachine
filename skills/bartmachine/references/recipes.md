# bartMachine recipes (2.1.0 and later)

Each block runs as written, in order, in one R session. `scripts/dev/check_skill_recipes.R` runs them all, so they can't go
out of date without someone noticing. The data are small so that each block takes seconds. Real analyses use the defaults
(50 trees, 250 burn-in, 1000 samples) or more.

## 0. Setup and example data

```r
library(bartMachine)
set_bart_machine_num_cores(2)   # once per session; the default is 1 thread, and results don't depend on the number
set.seed(1)
n <- 300
X <- data.frame(x1 = runif(n), x2 = runif(n), x3 = runif(n), x4 = factor(sample(c("a", "b", "c"), n, replace = TRUE)))
y <- 10 * sin(pi * X$x1 * X$x2) + 5 * X$x3 + 2 * (X$x4 == "b") + rnorm(n)
train <- 1:250
test <- 251:300
```

## 1. Regression: fit, predict, intervals

```r
fit <- bartMachine(X[train, ], y[train], num_trees = 50, seed = 1, verbose = FALSE)
fit                                          # summary: training fit, sigma, settings
yhat <- predict(fit, X[test, ])              # posterior mean of f(x)
ci <- calc_credible_intervals(fit, X[test, ], conf_level = 0.95)    # for f(x): columns ci_lower, ci_upper
pi <- calc_prediction_intervals(fit, X[test, ], conf_level = 0.95)  # for a new y: columns pi_lower, pi_upper
sqrt(mean((yhat - y[test])^2))               # test RMSE
mean(y[test] >= pi[, "pi_lower"] & y[test] <= pi[, "pi_upper"])   # coverage of the prediction intervals
```

## 2. Classification

```r
y_class <- factor(ifelse(y > median(y), "high", "low"))   # a factor with two levels
fit_class <- bartMachine(X[train, ], y_class[train], num_trees = 50, seed = 1, verbose = FALSE)
p_high <- predict(fit_class, X[test, ], type = "prob")    # probability of the FIRST level, here "high"
classes <- predict(fit_class, X[test, ], type = "class")  # with the threshold prob_rule_class (0.5 by default)
mean(classes == y_class[test])
```

## 3. Tuning by cross-validation

```r
fit_cv <- bartMachineCV(X[train, ], y[train], num_trees_cvs = c(50, 100), k_folds = 3, seed = 1, verbose = FALSE)
fit_cv$cv_stats[1:3, ]       # the grid, best first; fit_cv is already refit with the best setting
```

## 4. Out-of-sample error without a test set

```r
oos <- k_fold_cv(X, y, k_folds = 5, num_trees = 50, seed = 1, verbose = FALSE)
oos$rmse
```

## 5. Missing predictor values: no imputation needed

```r
X_missing <- X
X_missing$x1[sample(n, 40)] <- NA
fit_missing <- bartMachine(X_missing[train, ], y[train], use_missing_data = TRUE, missing_indicators = TRUE,
                           num_trees = 50, seed = 1, verbose = FALSE)
predict(fit_missing, X_missing[test, ])[1:5]   # new data may have missing values too
```

## 6. Which predictors matter

```r
imp <- investigate_var_importance(fit, num_replicates = 3, plot = FALSE, verbose = FALSE)
imp$avg_var_props                          # share of splits per predictor (factors appear as dummies)
sel <- var_selection_by_permute(fit, num_permutations = 20, num_replicates = 3, plot = FALSE, verbose = FALSE)
sel$important_vars_local_names             # predictors selected by the local threshold
cov_importance_test(fit, covariates = "x3", num_permutations = 20, plot = FALSE, verbose = FALSE)$pval
```

## 7. Convergence

```r
fit_chains <- bartMachine(X[train, ], y[train], num_trees = 50, num_chains = 4, seed = 1, verbose = FALSE)
diag <- bart_machine_convergence_diagnostics(fit_chains, verbose = FALSE)
diag$converged                             # TRUE when every R-hat is below diag$rhat_threshold (1.01)
diag$max_rhat
head(diag$diagnostics)                     # per quantity: R-hat, effective sample size, Geweke z
# not converged: raise num_burn_in and num_samples (and look at plot_convergence_diagnostics(fit_chains))
```

## 8. Partial dependence

```r
pd <- pd_plot(fit, j = "x3", verbose = FALSE)   # also draws the plot
str(pd, max.level = 1)
```

## 9. Saving and loading

```r
file <- tempfile(fileext = ".rds")
saveRDS(fit, file)
fit_again <- readRDS(file)
stopifnot(identical(predict(fit_again, X[test, ]), yhat))
portable <- tempfile(fileext = ".rds")
bart_machine_export(fit, portable)               # a documented, versioned format (inst/export_format.md)
imported <- bart_machine_import(portable)        # predicts, but has no training data
predict(imported, X[test, ])[1:5]
```
