# bartMachine recipes in Julia (the `BartMachine` package, 2.4.0)

The Julia package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. The functions and their arguments have R's names (`bindings/LANGUAGES.md`), with
`num_threads` instead of `set_bart_machine_num_cores()`. Data are any Tables.jl table (a named tuple
of columns, a DataFrame). Every block below is run, in order, by `scripts/dev/run test-lang julia`.

## 0. Setup and example data

```julia
using BartMachine, Random, Statistics

rng = MersenneTwister(1)
n = 200
X = (x1 = rand(rng, n), x2 = rand(rng, n), x3 = rand(rng, n), g = rand(rng, ["a", "b", "c"], n))   # strings become factors, as in R
y = 10 .* sin.(pi .* X.x1 .* X.x2) .+ 20 .* (X.x3 .- 0.5) .^ 2 .+ randn(rng, n)
rows(t, i) = map(c -> c[i], t)                       # the rows i of a named tuple of columns
train, test = 1:150, 151:n
Xtr, Xte = rows(X, train), rows(X, test)
```

## 1. Regression: fit, predict, intervals

```julia
model = bart_machine(Xtr, y[train]; seed = 1, num_threads = 2)    # defaults: 50 trees, 250 burn-in, 1000 samples
println(summary(model))                                         # R's print(), line for line
yhat = predict(model, Xte)
ci = calc_credible_intervals(model, Xte; conf_level = 0.95)              # rows x 2: the interval of f(x)
pi_ = calc_prediction_intervals(model, Xte; conf_level = 0.95)           # rows x 2: the interval of a new y
@assert size(ci) == (length(test), 2) && all(pi_[:, 1] .<= ci[:, 1]) && all(ci[:, 2] .<= pi_[:, 2])
println("test RMSE ", bart_predict_for_test_data(model, Xte, y[test]).rmse)       # the predictions with R's errors of them
```

## 2. Classification

```julia
labels = [v > 0.5 ? "high" : "low" for v in X.x1 .+ 0.2 .* randn(rng, n)]
classifier = bart_machine(Xtr, labels[train]; target = "high", seed = 1)   # predict() gives the probability of the target
p_high = predict(classifier, Xte)
@assert all(0 .<= p_high .<= 1) && Set(predict_class(classifier, Xte)) ⊆ Set(["high", "low"])
level = [v < 1 / 3 ? "low" : v < 2 / 3 ? "mid" : "high" for v in X.x1]       # three classes: a multiclass model (:logit: logistic)
multi = bart_machine(Xtr, level[train]; seed = 1, num_trees = 20)
@assert all(isapprox.(sum(predict(multi, Xte); dims = 2), 1))
println(investigate_var_importance(multi).mean)                                          # which features split; plot_investigate_var_importance draws it
averages = pd_plot(multi, Xtr, "x1", [0.2, 0.8]).averages                    # values x draws x classes; `figure` is R's plot
```

## 3. Tuning by cross-validation

```julia
cv = k_fold_cv(Xtr, y[train]; grid = (num_trees = [20, 50], k = [2, 3]), k_folds = 5, seed = 1)
println("RMSE ", cv.rmse, ", best ", cv.points[cv.best])       # R's k_fold_cv errors of the out-of-fold predictions, one per grid point
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```julia
tuned = bart_machine_cv(Xtr, y[train]; num_trees_cvs = [20, 50], k_cvs = [2, 3], nu_q_cvs = [(3, 0.9)], k_folds = 3, seed = 1)
println(tuned.cv_stats)                                          # a table of the settings tried, best first
@assert num_trees(tuned.model) == tuned.cv_stats.num_trees[1]    # tuned.model is a model of all rows, like any other
searched = bart_machine_cv(Xtr, y[train]; num_trees_cvs = [20, 50], k_cvs = [2, 5], k_folds = 3, search = :random, search_budget = 4, seed = 1)
println(searched.cv_trials.oos_error)                            # also search = :halving or :bayesopt
# choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
by_density = bart_machine_cv(Xtr, y[train]; num_trees_cvs = [20], k_cvs = [2], nu_q_cvs = [(3, 0.9)], sample_k_cvs = [false, true],
                             heteroskedastic_cvs = [false, true], loss_function = :log_density, k_folds = 3, seed = 1)
println(by_density.cv_stats)                                     # for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigate_var_importance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`var_selection_by_permute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `cov_importance_test`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```julia
imp = investigate_var_importance(Xtr, y[train]; num_replicates = 5, seed = 1)       # R's investigate_var_importance
println(imp)
selected = var_selection_by_permute(Xtr, y[train]; num_replicates = 5, num_permutations = 20, seed = 1)
println("selected (local rule): ", selected.local_names)
test_x3 = cov_importance_test(Xtr, y[train]; covariates = ["x3"], num_permutations = 20, seed = 1)   # R's cov_importance_test
println("p-value for x3: ", test_x3.p_value)
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```julia
sel_cv = var_selection_by_permute_cv(Xtr, y[train]; k_folds = 3, num_replicates = 2, num_permutations = 20, seed = 1)   # R's var_selection_by_permute_cv
println(sel_cv.best_method, ": ", sel_cv.important_vars_cv)
println(get_var_props_over_chain(model; type = :trees))
println(split_probabilities(model))
```

## 5. Convergence

```julia
chains = bart_machine(Xtr, y[train]; seed = 1, num_chains = 4)
println(summary(chains; new_data = Xte, new_y = y[test]))    # R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
println(bart_machine_convergence_diagnostics(chains, Xtr).text)    # R's text; a model of three or more classes has it too
```

The assumptions about the noise (R's `check_assumption_*()`), where a small p-value speaks against them, and the numbers of R's `summary()`, `tidy()` and `glance()`:

```julia
println(check_assumption_homoskedasticity(chains, Xtr; num_permutations = 19, seed = 1).table)          # constant variance; a table of Tables.jl
println(check_assumption_independence(chains; groups = Xtr.g, bart_permutations = 19, seed = 1).table)  # also order and coordinates
println(check_assumption_error_normality(chains).table.p_value)
println(summary_values(chains).rmse, " ", glance(chains).r_squared, " ", tidy(chains).term[1])
```

## 6. Partial dependence

```julia
values = quantile(X.x1, [0.1, 0.3, 0.5, 0.7, 0.9])
dependence = pd_plot(model, Xtr, "x1", values).averages        # a row per value, a column per draw
band = [quantile(dependence[i, :], [0.025, 0.975]) for i in eachindex(values)]
@assert size(dependence, 1) == length(values)
```

## 7. R's messages and warnings

```julia
using Test: @test_logs
bart_machine(Xtr, y[train]; seed = 1, num_trees = 10, verbose = true)      # prints what R prints before the sampler starts
unseen = merge(Xte, (; g = fill("d", length(test))))                         # a level that the training data did not have
@test_logs (:warn, r"g_d") predict(model, unseen; verbose = true)            # a warning of Julia's, as every function that predicts gives
```

## 8. Saving and loading (the file R and every other language reads)

```julia
path = joinpath(mktempdir(), "model.bart")
bart_machine_save(model, path)           # in R: bart_machine_load(path)
loaded = bart_machine_load(path)
@assert predict(loaded, Xte) == yhat
```

## 9. Causal effects of a binary treatment

```julia
z = rand(rng, n) .< 1 ./ (1 .+ exp.(-3 .* (X.x1 .- 0.5)))     # treatment, more likely when x1 is large
y_obs = y .+ z .* (1 .+ 2 .* X.x2)                            # effect 1 + 2 x2, average 2
causal = bart_machine_causal(X, z, y_obs; seed = 1, num_trees = 50)
println(summary_values(causal).estimates)                      # ATE, ATT, ATC: estimate, sd, lower, upper, n
effects = predict(causal, Xte)
@assert length(effects.cate_mean) == length(test)
# many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
println(summary_values(bart_machine_causal(X, z, y_obs; sparse_covariates_only = true, seed = 1, num_trees = 50)).estimates)
```

## 10. Survival, competing risks and recurrent events

```julia
time = ceil.(-log.(rand(rng, n)) ./ exp.(-2 .+ X.x1) .* 10)
censor = rand(rng, 5:60, n)
obs_time, event = min.(time, censor), Int.(time .<= censor)
survival = bart_machine_survival(X, obs_time, event; num_time_points = 15, seed = 1, num_trees = 50)
curves = predict(survival, rows(X, test[1:3]))    # survival_mean, rmst_mean, median_estimate, ...
ratio = bart_machine_hazard_ratio(survival, rows(X, 151:175), rows(X, 176:n))    # of two groups of rows: by time, and at last overall
println(last(ratio.mean))
println(keys(curves))
cause = [e == 0 ? 0 : (x > 0.5 ? 1 : 2) for (e, x) in zip(event, X.x2)]
risks = bart_machine_competing_risks(X, obs_time, cause; num_time_points = 15, seed = 1, num_trees = 50)
end_time = rand(rng, 10:30, n)
event_times = [[t for t in 1:e if rand(rng) < 0.05 + 0.2 * X.x1[i]] for (i, e) in enumerate(end_time)]
recurrent = bart_machine_recurrent(X, event_times, end_time; seed = 1, num_trees = 50)
```

## 11. Zeros and positive values: hurdle models

```julia
amount = [rand(rng) < 1 / (1 + exp(-2 * (2x - 1))) ? exp(1 + x2 + 0.5 * randn(rng)) : 0.0 for (x, x2) in zip(X.x1, X.x2)]
hurdle = bart_machine_hurdle(Xtr, amount[train]; seed = 1, num_trees = 50)
hp = predict(hurdle, Xte)                 # E(y | x) with intervals, prob_zero, the positive mean
@assert all(0 .<= hp.prob_zero .<= 1)
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

`pd_plot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interaction_investigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedastic_cvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```julia
grouped = bart_machine_extended(Xtr, y[train]; linear_covariates = ["x2"], random_intercepts = "g", seed = 1, num_trees = 50)
println(vec(mean(get_linear_part(grouped).beta; dims = 1)))        # the coefficient of x2; also random_intercepts and tau_sq
ep = extended_predictions(grouped, Xte)                        # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
@assert all(ep.prediction_lower .<= ep.lower)
aft = bart_machine_extended(X, log.(obs_time); censored = event .== 0, seed = 1, num_trees = 50)      # an accelerated failure time model; y_upper for intervals
@assert size(bart_machine_aft_survival(aft, Xte, [5, 10, 20]).survival_mean) == (3, length(test))
noisy = bart_machine_extended(Xtr, y[train]; heteroskedastic = true, seed = 1, num_trees = 50)   # variance_prior_sd = 0.75 (default 1.5) lets the noise vary less
@assert size(bart_machine_get_sd_posterior(noisy, Xte), 1) == length(test)   # the draws of the standard deviation of the noise
free = bart_machine(Xtr, y[train]; nonparametric_errors = true, seed = 1, num_trees = 50)    # errors of any distribution, the same at every x
@assert length(get_error_density(free).density) == 201                       # their density at grid; the prediction intervals are of the same mixture
ordered = bart_machine_ordinal(Xtr, level[train], ["low", "mid", "high"]; seed = 1, num_trees = 50)   # the levels from the lowest to the highest
@assert all(isapprox.(sum(class_probabilities(ordered, Xte); dims = 2), 1)) && size(get_cutpoints(ordered), 2) == 2
q90 = bart_machine(Xtr, y[train]; quantile = 0.9, seed = 1, num_trees = 50)      # the 0.9 quantile of y instead of its mean; k is 5 by default here
@assert bart_predict_for_test_data(q90, Xte, y[test]).check_loss > 0             # instead of rmse; no prediction intervals:
# models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
```

## 13. A Bayesian causal forest

```julia
forest = bart_machine_bcf(X, z, y_obs; seed = 1, num_trees = 50, num_effect_trees = 20, num_burn_in = 250)   # R's bart_machine_bcf; defaults: 200 and 50 trees, 500
println(summary_values(forest).estimates)                       # ATE, ATT, ATC by mean, sd, lower, upper
@assert length(bcf_effects(forest, Xte).cate_mean) == length(test)
```

## 14. Counts: Poisson and negative binomial models

```julia
years = [1 + 3 * rand(rng) for _ in X.x1]    # the exposure of each row: the time, or the population, that its count is of
claims = [floor(t * exp(x + x2) + rand(rng)) for (t, x, x2) in zip(years, X.x1, X.x2)]
counts = bart_machine_count(Xtr, claims[train]; exposure = years[train], family = :negative_binomial, seed = 1, num_trees = 50)
cp = predict(counts, Xte; exposure = 10)      # of a new count over 10 years: mean, lower, upper, pi_lower, pi_upper, prob_zero
@assert all(cp.pi_lower .<= cp.mean .<= cp.pi_upper)
```

## 15. Checking a model before its numbers are reported

R's checks of 2.4.0. `X` is the training data, which a model does not keep; with `new_data` and `new_y` it is not needed.

A passed `check_calibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic = true`, recipe 12).

```julia
model = bart_machine(Xtr, y[train]; seed = 1, num_trees = 50)
calibration = check_calibration(model, Xtr; seed = 1)              # are the predictive distributions right? small p-values: no
println(calibration)                                               # one line; summary(calibration) is the text that R prints
print(summary(calibration))
println(log_predictive_density(model; new_data = Xte, new_y = y[test]).table)   # to compare models: more is better
simulated = check_posterior_predictive(model, Xtr; statistics = [:max, "range" => v -> maximum(v) - minimum(v)], seed = 1)
@assert simulated.table.statistic == ["max", "range"]
regions = check_systematic_error_regions(model, Xtr; seed = 1)     # where the model errs in one direction
write("regions.png", png_bytes(regions.figure))
lowest_first = sortperm(y[train] .- regions.errors)               # by the predictions of the folds, which are those of the calibration (the same seed)
inside = abs.(calibration.pit .- 0.5) .<= 0.45                     # the share of y inside its 90% interval, by quarter of the prediction, from the lowest:
println([round(mean(inside[quarter]); digits = 2) for quarter in Iterators.partition(lowest_first, cld(length(train), 4))])
@assert length(check_extrapolation(model, Xtr, Xte).table.flagged) == length(test)   # new rows unlike the training data
print(summary(check_causal_assumptions(bart_machine_causal(X, z, y_obs; seed = 1, num_trees = 50), X; seed = 1)))    # overlap, balance, sensitivity
print(summary(check_survival_predictions(bart_machine_survival(X, obs_time, event; seed = 1, num_trees = 50, num_time_points = 10), X; seed = 1)))
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `wait = false` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bart_machine_stop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bart_machine_wait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```julia
build = bart_machine(Xtr, y[train]; num_samples = 1_000_000, num_chains = 2, seed = 1, num_threads = 2, wait = false)
while bart_machine_progress(build; convergence = false).num_samples_completed < 1000    # without the convergence, which takes longer
    sleep(0.01)                                                 # or other work
end
println(build)                                                  # how far it is, as text
so_far = bart_machine_progress(build)                           # also time_remaining_estimate (minutes), convergence (R-hat so far), done
println(so_far.progress, " ", so_far.sampling_error)
bart_machine_stop(build)                                        # enough; leave it out for all draws
early = bart_machine_wait(build)                                # waits for the end, and gives the model
@assert 0 < num_samples(early) < 1_000_000 && length(predict(early, Xte)) == length(test)
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `use_missing_data` a missing value is an error, but in
`bart_machine_bcf`, which has no such option and predicts missing covariates from the others by default.
`missing_indicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```julia
holes = randperm(rng, n)[1:40]
X_missing = merge(X, (; x1 = [i in holes ? missing : X.x1[i] for i in 1:n]))   # NaN is missing too; missing also in a factor
fit_missing = bart_machine(rows(X_missing, train), y[train]; use_missing_data = true, missing_indicators = true, seed = 1, num_trees = 50)
println(feature_names(fit_missing))                            # M_x1 is the indicator
@assert all(isfinite, predict(fit_missing, rows(X_missing, test)))      # new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `response_transform = :log` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```julia
price = exp.(1 .+ 2 .* X.x1 .+ X.x2 .+ 0.3 .* randn(rng, n))
fit_log = bart_machine(Xtr, price[train]; response_transform = :log, seed = 1, num_trees = 50)
of_price = extended_predictions(fit_log, Xte)                  # mean (of price, not of its logarithm), lower, upper, prediction_lower, prediction_upper, sd_mean
@assert all(of_price.mean .> 0) && all(of_price.prediction_lower .> 0)
for transform in (:log, :none)                                 # both errors are on the scale of price
    println(transform, " ", k_fold_cv(X, price; k_folds = 3, response_transform = transform, seed = 1, num_trees = 50).rmse)
end
price_median = predict(fit_log, Xte; summarize_posterior_via = :median)
# with heteroskedastic = true as well always take the median of the draws, also in k_fold_cv and bart_predict_for_test_data: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```julia
pairs = interaction_investigator(Xtr, y[train]; num_replicates = 3, seed = 1)
_, top = findmax(replace(pairs.mean, NaN => -Inf))             # mean: features x features, the upper triangle
println("split on together most often: ", pairs.features[top[1]], " ", pairs.features[top[2]])    # counts, no test; plot_interaction_investigator(pairs) draws them
# x1 and x2 may interact, the others only add up; a group per column gives an additive model
constrained = bart_machine(Xtr, y[train]; interaction_constraints = [["x1", "x2"], ["x3"], ["g"]], seed = 1, num_trees = 50)
# prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
# default the data change them (sparse = true); sparse = false keeps them as they are
weighted = bart_machine(Xtr, y[train]; cov_prior_vec = [3, 3, 1, 1], sparse = false, seed = 1, num_trees = 50)
println([bart_predict_for_test_data(m, Xte, y[test]).rmse for m in (constrained, weighted)])
linear = linearity_test(Xtr, y[train]; num_permutations = 20, seed = 1)
println(linear.p_value)                                        # small: y depends on X in a way that a linear model misses. Large: a linear model may do
@assert 0 < linear.p_value <= 1
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```julia
draws = bart_machine_get_posterior(model, Xte)                 # rows x draws of f(x)
difference = draws[1, :] .- draws[2, :]
println(quantile(difference, [0.025, 0.975]), " ", mean(difference .> 0))    # a credible interval of f(row 1) - f(row 2), and the posterior probability that it is positive
several = bart_machine_arr(Xtr, y[train], 3; seed = 1, num_trees = 50)       # 3 models of the same data: predictions that depend less on the seed
averaged = predict_bart_machine_arr(several, Xte)              # for intervals use num_chains = 4 instead: more draws of one model
weights = get_projection_weights(model, Xtr, rows(Xte, 1:3))   # new rows x training rows: how much each training row counts in a prediction
println(partialsortperm(weights[1, :], 1:5; rev = true))       # the training rows that the prediction of the first row leans on most
@assert size(draws, 1) == length(averaged) == length(test) && size(weights) == (3, length(train))
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```julia
set_bart_machine_gpu("auto")                                   # or "nvidia", "amd", "intel", "apple"; for all models of the process
println(bart_machine_gpu_devices())                            # the GPUs found: empty without the library
yhat_gpu = predict(model, Xte)
println(bart_machine_gpu_status())                             # the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
set_bart_machine_gpu("off")                                    # the default
@assert isapprox(yhat_gpu, predict(model, Xte); rtol = 1e-5)
```
