# bartMachine recipes (2.1.0 and later; recipes 10-13, 18, 19, 22, quiet mode, summary()'s list and tidy()/glance() need 2.3.0, recipes 14-17, the log density in 3 and multiclass_method = "logit" 2.4.0)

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
  print(check_assumption_homoskedasticity(fit, num_permutations = 19, seed = 1))   # Breusch-Pagan, White, BART: a small p_value -> heteroskedastic = TRUE (recipe 18)
  print(check_assumption_independence(fit, groups = X$x4[train], bart_permutations = 19, seed = 1))   # also order = , coordinates = ; groups -> random_intercepts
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
# 2.4.0: choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
fit_ld <- bartMachineCV(X[train, ], y[train], num_trees_cvs = 20, k_cvs = 2, nu_q_cvs = list(c(3, 0.9)), sample_k_cvs = c(FALSE, TRUE),
                        heteroskedastic_cvs = c(FALSE, TRUE), loss_function = "log_density", k_folds = 3, seed = 1, verbose = FALSE)
fit_ld$cv_stats              # the best first; for prediction intervals, as its RMSE can be worse. search = "random", "halving" or "bayesopt" searches large grids
```

## 4. Out-of-sample error without a test set

```r
oos <- k_fold_cv(X, y, k_folds = 5, num_trees = 50, seed = 1, verbose = FALSE)
oos$rmse
```

## 5. Missing predictor values: no imputation needed

`bart_machine_bcf()` alone has no such option and predicts missing covariates from the others by default (`impute = TRUE`, 2.4.0).

```r
X_missing <- X
X_missing$x1[sample(n, 40)] <- NA
fit_missing <- bartMachine(X_missing[train, ], y[train], use_missing_data = TRUE, missing_indicators = TRUE,
                           num_trees = 50, seed = 1, verbose = FALSE)
predict(fit_missing, X_missing[test, ])[1:5]   # new data may have missing values too
```

## 6. Which predictors matter

Three questions. What do the trees split on most: `investigate_var_importance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`var_selection_by_permute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `cov_importance_test`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```r
imp <- investigate_var_importance(fit, num_replicates = 3, plot = FALSE, verbose = FALSE)
imp$avg_var_props                          # share of splits per predictor (factors appear as dummies)
sel <- var_selection_by_permute(fit, num_permutations = 20, num_replicates = 3, plot = FALSE, verbose = FALSE)
sel$important_vars_local_names             # predictors selected by the local threshold
cov_importance_test(fit, covariates = "x3", num_permutations = 20, plot = FALSE, verbose = FALSE)$pval
sel_cv <- var_selection_by_permute_cv(fit, k_folds = 3, num_replicates = 2, num_permutations = 20, verbose = FALSE)   # which of the three rules to trust
sel_cv$best_method
sel_cv$important_vars_cv
get_var_props_over_chain(fit, type = "trees")   # by trees instead of splits: a predictor counts once per tree that uses it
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

A passed `check_calibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic = TRUE`, recipe 18).

```r
fit <- bartMachine(X[train, ], y[train], seed = 1)
calibration <- check_calibration(fit, seed = 1, plot = FALSE)     # do prediction intervals (of classes: the probabilities) contain the share that they state?
calibration                                               # spread: positive for intervals that are too narrow, negative for too wide
subset(attr(calibration, "coverage"), level %in% c(0.5, 0.8, 0.95))   # the coverage of the central intervals, with an interval of its own
check_calibration(fit, new_data = X[test, ], new_y = y[test], seed = 1, plot = FALSE)      # with held-out rows nothing is refitted
regions <- check_systematic_error_regions(fit, seed = 1, plot = FALSE)   # where are the predictions too low (mean_error > 0) or too high?
regions
predicted <- y[train] - attr(regions, "errors")           # the predictions of the folds, which are those of the calibration (the same seed)
inside <- abs(attr(calibration, "pit") - 0.5) <= 0.45     # the share of y inside its 90% interval, by quarter of the prediction, from the lowest:
tapply(inside, cut(rank(predicted), 4, labels = FALSE), mean)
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

## 18. Groups, linear terms, censored and ordinal responses, noise that varies

Arguments of `bartMachine()` (2.3.0), most of which can be combined: an effect known to be linear whose size you want (`linear_covariates`), repeated measures or sites
(`random_intercepts`), times of which some are only known to be longer (`censored`), ordered levels (an ordered factor `y`), and prediction intervals whose width
depends on `x` (`heteroskedastic`). The trees do not split on a column of `linear_covariates` or `random_intercepts`.

`pd_plot`, `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute` and `cov_importance_test` refuse these models, but the ordinal ones: use a model without the additions for them.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows (2.4.0).
Whether the noise varies: compare both models by `heteroskedastic_cvs` (recipe 3) or by the coverage in recipe 16. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```r
grouped <- bartMachine(X[train, ], y[train], linear_covariates = "x3", random_intercepts = "x4", num_trees = 50, seed = 1)
parts <- get_linear_part(grouped)                         # draws of beta, random_intercepts and tau_sq (the variance of the intercepts)
quantile(parts$beta[, "x3"], c(0.025, 0.5, 0.975))        # the coefficient of x3
aft <- bartMachine(X, log(obs_time), censored = event == 0, num_trees = 50, seed = 1)   # an accelerated failure time model; y_upper = for intervals of times
bart_machine_aft_survival(aft, X[test[1:3], ], times = c(5, 10, 20))$survival           # its survival curves: a row per person, a column per time
ordered_fit <- bartMachine(X[train, ], factor(y_three[train], ordered = TRUE), num_trees = 50, seed = 1)   # levels from the lowest; uses their order, unlike recipe 2
p_ordered <- predict(ordered_fit, X[test, ])              # rows x levels of probabilities; type = "class": the levels
noisy <- bartMachine(X[train, ], y[train], heteroskedastic = TRUE, num_trees = 50, seed = 1)   # variance_prior_sd = 0.75 (2.4.0; default 1.5) lets the noise vary less
bart_machine_get_sd_posterior(noisy, X[test[1:3], ])$sd_hat          # the standard deviation of the noise at each row; also its draws
stopifnot(ncol(parts$beta) == 1, all(abs(rowSums(p_ordered) - 1) < 1e-9))
```

## 19. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `response_transform = "log"` (2.3.0) models `log(y)`, and predictions and intervals are of `y`
itself: don't take `exp()` of them, and don't model `log(y)` yourself and take `exp()` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```r
price <- exp(1 + 2 * X$x1 + X$x2 + rnorm(n, sd = 0.3))
fit_log <- bartMachine(X[train, ], price[train], response_transform = "log", num_trees = 50, seed = 1)
price_hat <- predict(fit_log, X[test, ])                  # the mean of price, not of its logarithm
price_pi <- calc_prediction_intervals(fit_log, X[test, ])
stopifnot(all(price_hat > 0), all(price_pi[, "pi_lower"] > 0))
c(log = k_fold_cv(X, price, k_folds = 3, response_transform = "log", num_trees = 50, seed = 1)$rmse,      # both on the scale of price
  none = k_fold_cv(X, price, k_folds = 3, num_trees = 50, seed = 1)$rmse)
price_median <- predict(fit_log, X[test, ], summarize_posterior_via = "median")   # (2.4.0)
# with heteroskedastic = TRUE as well always take the median of the draws, also in k_fold_cv() and bart_predict_for_test_data(): a few extreme draws can make the mean far too large
```

## 20. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```r
pairs <- interaction_investigator(fit, num_replicates = 3, plot = FALSE, verbose = FALSE)
head(pairs$interaction_counts_avg_and_sd_long)            # the pairs that are split on in the same branch of a tree, most often first. Counts, no test
# x1 and x2 may interact, the others only add up; as.list(names(X)) gives an additive model
constrained <- bartMachine(X[train, ], y[train], interaction_constraints = list(c("x1", "x2"), "x3", "x4"), num_trees = 50, seed = 1)
# prior weights of the predictors in the splits, one per column of dummify_data(X) (x1, x2, x3 and a dummy for each level of x4). By default the data
# change them (sparse = TRUE); sparse = FALSE keeps them as they are
weighted <- bartMachine(X[train, ], y[train], cov_prior_vec = c(3, 3, 1, 1/3, 1/3, 1/3), sparse = FALSE, num_trees = 50, seed = 1)
c(constrained = bart_predict_for_test_data(constrained, X[test, ], y[test])$rmse, weighted = bart_predict_for_test_data(weighted, X[test, ], y[test])$rmse)
linear <- linearity_test(X = X[train, ], y = y[train], num_permutations = 20, plot = FALSE, verbose = FALSE)
linear$pval                                               # small: y depends on X in a way that a linear model misses. Large: a linear model may do
```

## 21. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```r
draws <- bart_machine_get_posterior(fit, X[test, ])$y_hat_posterior_samples     # rows x draws of f(x)
difference <- draws[1, ] - draws[2, ]
quantile(difference, c(0.025, 0.975))                     # a credible interval of f(row 1) - f(row 2)
mean(difference > 0)                                      # the posterior probability that f(row 1) is the larger
several <- bartMachineArr(fit, R = 3)                     # fit and 2 more models of the same data: predictions that depend less on the seed
averaged <- predict_bartMachineArr(several, X[test, ])    # for intervals use num_chains = 4 instead: more draws of one model
weights <- get_projection_weights(fit, X[test[1:3], ])    # new rows x training rows: how much each training row counts in a prediction
order(weights[1, ], decreasing = TRUE)[1:5]               # the training rows that the prediction of the first row leans on most
stopifnot(dim(draws)[1] == length(test), length(averaged) == length(test), dim(weights) == c(3, length(train)))
```

## 22. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```r
set_bart_machine_gpu("auto")                              # or "nvidia", "amd", "intel", "apple"; for all models of the session
bart_machine_gpu_devices()                                # the GPUs found; none without the library
yhat_gpu <- predict(fit, X[test, ])
bart_machine_gpu_status()                                 # the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
set_bart_machine_gpu("off")                               # the default
stopifnot(all.equal(yhat_gpu, predict(fit, X[test, ]), tolerance = 1e-5))
```
