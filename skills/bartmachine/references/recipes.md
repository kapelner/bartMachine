# bartMachine recipes (2.1.0 and later; recipes 10-13, quiet mode, summary()'s list and tidy()/glance() need 2.3.0, recipes 14-18 and multiclass_method = "logit" 2.4.0)

Each block runs as written, in order, in one R session. `scripts/dev/check_skill_recipes.R` runs them all, so they can't go
out of date without someone noticing. The data are small so that each block takes seconds. Real analyses use the defaults
(50 trees, 250 burn-in, 1000 samples) or more.

## 0. Setup and example data

```r
library(bartMachine)
set_bart_machine_num_cores(2)   # once per session; the default is 1 thread, and results don't depend on the number
options(bartMachine.verbose = FALSE)   # 2.3.0: quiet mode, no messages from building or predicting (verbose = TRUE still wins)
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
s <- summary(fit, verbose = FALSE)            # 2.3.0: the printed numbers as a list (rmse, PseudoRsq, sigsq_mean, rhat of f(x), ...; 2.4.0: sampling_error of the mean prediction)
if (packageVersion("bartMachine") >= "2.3.0" && requireNamespace("generics", quietly = TRUE)) {
  print(generics::glance(fit))                # one row: size, fit, R-hat (broom style)
  print(head(generics::tidy(fit)))            # a row per predictor: share of the splits
}
if (packageVersion("bartMachine") >= "2.3.0") {
  print(check_assumption_homoskedasticity(fit, num_permutations = 19, seed = 1))   # Breusch-Pagan, White, BART: a small p_value -> heteroskedastic = TRUE
}
```

When the residuals are far from normal but alike everywhere (`check_assumption_error_normality(fit)`: skewed, several modes, heavy tails), estimate their distribution too (2.3.0):

```r
if (packageVersion("bartMachine") >= "2.3.0") {
  free <- bartMachine(X[train, ], y[train], nonparametric_errors = TRUE, num_trees = 50, seed = 1, verbose = FALSE)
  head(calc_prediction_intervals(free, X[test, ]))       # quantiles of the estimated mixture, not of a normal
  errors <- get_error_density(free)                      # grid, density, intervals, num_clusters
  mean(errors$num_clusters)
}
```

## 2. Classification

```r
y_class <- factor(ifelse(y > median(y), "high", "low"))   # a factor with two levels
fit_class <- bartMachine(X[train, ], y_class[train], num_trees = 50, seed = 1, verbose = FALSE)
p_high <- predict(fit_class, X[test, ], type = "prob")    # probability of the FIRST level, here "high"
classes <- predict(fit_class, X[test, ], type = "class")  # with the threshold prob_rule_class (0.5 by default)
mean(classes == y_class[test])

# more than two classes (2.3.0): a factor with K levels gives an n x K matrix of class probabilities
# (multiclass_method = "logit", 2.4.0: multinomial logistic regression)
y_three <- cut(y, quantile(y, c(0, 1/3, 2/3, 1)), include.lowest = TRUE, labels = c("low", "mid", "high"))
fit_multi <- bartMachine(X[train, ], y_three[train], multiclass_method = "sequential", num_trees = 50, seed = 1, verbose = FALSE)
p_multi <- predict(fit_multi, X[test, ])                  # n x 3, rows sum to 1, columns named by the levels
mean(predict(fit_multi, X[test, ], type = "class") == y_three[test])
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
# R-hat above 1.01 is common for BART and does not mean that a longer burn-in predicts better: compare settings (num_burn_in, num_trees, ...)
# by their error on held-out data, with k_fold_cv() or
if (packageVersion("bartMachine") >= "2.3.0") {
  summary(fit_chains, new_data = X[test, ], new_y = y[test])   # the largest R-hat of f(x), held-out RMSE, coverage of 95% prediction intervals
}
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

## 10. Saving and loading in the engine's model file (2.3.0)

```r
model_file <- tempfile(fileext = ".bart")
bart_machine_save(fit, model_file)              # the engine's own format (inst/model_file_format.md), also read by the other languages
fit_loaded <- bart_machine_load(model_file)     # predicts; has no training data
stopifnot(identical(predict(fit_loaded, X[test, ]), yhat))
class_file <- tempfile(fileext = ".bart")
bart_machine_save(fit_class, class_file)
fit_class_loaded <- bart_machine_load(class_file)   # with the class labels (y_levels = is for files without them, of bartMachine 2.2)
stopifnot(identical(predict(fit_class_loaded, X[test, ], type = "prob"), p_high), identical(fit_class_loaded$y_levels, levels(y_class)))
```

## 11. Causal effects of a binary treatment (2.3.0)

```r
z <- rbinom(n, 1, pnorm(X$x1 - 0.5))                     # treatment, more likely when x1 is large (confounding)
y_obs <- y + z * (1 + 2 * X$x2)                          # effect 1 + 2 * x2, average 2
causal <- bart_machine_causal(X, z, y_obs, num_trees = 50, seed = 1)
causal                                                    # ATE, ATT, ATC with credible intervals; overlap flags
                                                          # (unlike bartMachine(), sparse = FALSE by default, so that small effects are not shrunk)
causal$estimates                                          # the same as a data frame
head(causal$cate)                                         # conditional effects per row, with intervals
cate_new <- predict(causal, X[test, ])                    # effects at new rows (the propensity is predicted too)
# many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment (2.4.0)
causal_sparse <- bart_machine_causal(X, z, y_obs, num_trees = 50, seed = 1, sparse_covariates_only = TRUE)
causal_sparse$estimates
bcf <- bart_machine_bcf(X, z, y_obs, num_trees = 50, num_effect_trees = 20, num_burn_in = 200, num_samples = 400,
                        seed = 1, verbose = FALSE)        # Bayesian causal forests: a separate forest for the effect
mean(bcf$ate_draws)
quantile(bcf$ate_draws, c(0.025, 0.975))
head(bcf_effects(bcf, new_data = X[test, ])$cate)         # effects at new rows
```

## 12. Survival, competing risks and recurrent events (2.3.0)

```r
time <- ceiling(rexp(n, rate = exp(-2 + X$x1)) * 10)      # discrete event times, sooner for large x1
censor <- sample(5:60, n, replace = TRUE)
obs_time <- pmin(time, censor)
event <- as.integer(time <= censor)                       # 1 = event, 0 = censored
surv <- bart_machine_survival(X, obs_time, event, num_time_points = 15, num_trees = 50, seed = 1)
curves <- predict(surv, X[test[1:3], ])
curves$times                                              # the time grid
curves$survival                                           # one row per person, one column per time; also survival_lower / _upper
curves$median_survival
hr <- bart_machine_hazard_ratio(surv, X[test, ][X$x1[test] > 0.5, ], X[test, ][X$x1[test] <= 0.5, ])   # two groups of rows
cause <- ifelse(event == 0, 0L, ifelse(X$x2 > 0.5, 1L, 2L))                                               # 0 censored, causes 1 and 2
cr <- bart_machine_competing_risks(X, obs_time, cause, num_time_points = 15, num_trees = 50, seed = 1)
names(predict(cr, X[test[1:3], ]))                        # cumulative incidence per cause: incidence, incidence_lower, ...
end_time <- sample(10:30, n, replace = TRUE)              # recurrent events: each person's event times up to their end_time
event_times <- lapply(seq_len(n), function(i) which(runif(end_time[i]) < pnorm(-2 + X$x1[i])))
recurrent <- bart_machine_recurrent(X, event_times, end_time, num_trees = 50, seed = 1)
rp <- predict(recurrent, X[test, ], event_times = event_times[test], end_time = end_time[test])   # new rows need their own histories
head(rp$expected_events)                                  # expected number of events by each time
```

## 13. Zeros and positive values: hurdle models (2.3.0)

```r
y_hurdle <- ifelse(runif(n) < pnorm(2 * X$x1 - 1), exp(1 + X$x2 + rnorm(n, sd = 0.5)), 0)   # e.g. spending: many zeros
hurdle <- bart_machine_hurdle(X[train, ], y_hurdle[train], num_trees = 50, seed = 1)
hp <- predict(hurdle, X[test, ])
head(hp$summary)                                          # y_hat, ci_*, pi_*, prob_zero, positive_mean per row
```

## 14. A quantile of y instead of its mean (2.4.0)

```r
q90 <- bartMachine(X[train, ], y[train], quantile = 0.9, seed = 1, num_chains = 2)      # k is 5 by default here, not 2
upper <- predict(q90, X[test, ])                          # the 0.9 quantile of y at each row
head(calc_credible_intervals(q90, X[test, ]))             # of the quantile; there are no prediction intervals
bart_predict_for_test_data(q90, X[test, ], y[test])$check_loss      # the error of a quantile model, also of k_fold_cv(quantile = )
q10 <- bartMachine(X[train, ], y[train], quantile = 0.1, seed = 1, num_chains = 2)
mean(predict(q10, X[test, ]) <= y[test] & y[test] <= upper)         # two models give an interval for a new y. It aims at 0.8 but covers less with
                                                                    # few rows, as here (about 0.6): check it on held-out rows
```

## 15. Counts: Poisson and negative binomial models (2.4.0)

```r
years <- runif(n, 1, 4)                                   # the exposure of each row: the time, or the population, that its count is of
claims <- rpois(n, years * exp(X$x1 + X$x2))
counts <- bart_machine_count(X[train, ], claims[train], exposure = years[train], family = "negative_binomial", num_trees = 50, seed = 1)
summary(counts)                                           # the overall rate, and kappa: the variance is mean + mean^2 / kappa (family = "poisson", the default: the mean)
cp <- predict(counts, X[test, ], exposure = 10)           # of a new count over 10 years; without exposure, 1: the rates
head(cp$summary)                                          # y_hat, ci_* (of the expected count), pi_* (of the count), prob_zero per row
```

## 16. Checking a model before its numbers are reported (2.4.0)

Each check judges the model by rows it did not see: 5 folds of the training data, for which it is refitted (each check takes about 5 fits), or
`new_data` with `new_y`. Small p-values speak against the model; the plots (`plot = TRUE`, the default) show how much it matters.

```r
fit <- bartMachine(X[train, ], y[train], seed = 1)
calibration <- check_calibration(fit, seed = 1, plot = FALSE)     # do prediction intervals (of classes: the probabilities) contain the share that they state?
calibration                                               # spread: positive for intervals that are too narrow, negative for too wide
subset(attr(calibration, "coverage"), level %in% c(0.5, 0.8, 0.95))   # the coverage of the central intervals, with an interval of its own
check_calibration(fit, new_data = X[test, ], new_y = y[test], seed = 1, plot = FALSE)      # with held-out rows nothing is refitted
regions <- check_systematic_error_regions(fit, seed = 1, plot = FALSE)   # where are the predictions too low (mean_error > 0) or too high?
regions
beyond <- check_extrapolation(fit, new_data = transform(X[test, ], x1 = x1 + 1), plot = FALSE)   # which new rows are unlike the training data?
table(beyond$flagged)                                     # do not trust the predictions of the flagged ones
poisson <- bart_machine_count(X[train, ], claims[train], exposure = years[train], num_trees = 50, seed = 1)
check_posterior_predictive(poisson, seed = 1, plot = FALSE)       # do simulated counts have the zeros, the variance and the largest value of the data?
a <- log_predictive_density(counts, seed = 1)             # which of two models of the same response predicts better? Larger is better; the same seed: the same folds
b <- log_predictive_density(poisson, seed = 1)
difference <- attr(a, "pointwise") - attr(b, "pointwise")
c(difference = sum(difference), se = sqrt(length(difference)) * sd(difference))    # within about 2 se of 0: no difference to speak of
check_survival_predictions(surv, seed = 1, plot = FALSE)  # concordance, Brier score against that of Kaplan-Meier, observed and expected events by risk group
check_causal_assumptions(causal, seed = 1, plot = FALSE)  # overlap, balance of the covariates, and how strong a confounder would explain the effect away
```

## 17. Building in the background: progress, and stopping early (2.4.0)

For a fit of minutes or hours: `wait = FALSE` gives a build at once, threads of the engine work on it, and R goes on. The model is the one that waiting
gives. After `bart_machine_stop()` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and
`bart_machine_wait()` fails. `bartMachineCV()` and every `bart_machine_*()` function that builds a model take it too. Here 1,000,000 draws are asked
for, and the build is stopped once there are 1,000.

```r
build <- bartMachine(X[train, ], y[train], num_samples = 1e6, num_chains = 2, seed = 1, wait = FALSE)
while (bart_machine_progress(build, verbose = FALSE, convergence = FALSE)$num_samples_completed < 1000) {   # without the convergence, which takes longer
  Sys.sleep(0.01)                                         # or other work
}
build                                                     # how far it is, as text
now <- bart_machine_progress(build, verbose = FALSE)      # also time_remaining_estimate (minutes), done
now$progress
now$convergence$diagnostics                               # R-hat of f(x) and sigma^2 of the draws so far; bart_machine_watch(build) plots them
bart_machine_stop(build, verbose = FALSE)                 # enough; leave it out for all draws
early <- bart_machine_wait(build)                         # waits for the end, and gives the model
stopifnot(early$num_iterations_after_burn_in < 1e6, length(predict(early, X[test, ])) == length(test))
```

## 18. A positive, right-skewed y whose noise also varies: a model of log(y), predicted by the median (2.4.0)

```r
cost <- exp(y / 10 + rnorm(n, sd = 0.1 + 0.4 * X$x1))
skewed <- bartMachine(X[train, ], cost[train], response_transform = "log", heteroskedastic = TRUE, seed = 1, num_chains = 2)
yhat <- predict(skewed, X[test, ], summarize_posterior_via = "median")     # of E(y | x), on the scale of y. With both options the posterior mean does not exist: a few extreme
                                                                           # draws can make the default, "mean", absurdly large, which predict() warns of
bart_predict_for_test_data(skewed, X[test, ], cost[test], summarize_posterior_via = "median")$rmse
k_fold_cv(X, cost, response_transform = "log", heteroskedastic = TRUE, summarize_posterior_via = "median", k_folds = 3, seed = 1)$rmse
```
