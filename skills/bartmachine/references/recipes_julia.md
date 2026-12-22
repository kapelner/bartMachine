# bartMachine recipes in Julia (the `BartMachine` package, 2.3.0)

The Julia package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names as keyword arguments,
`prob_rule` for `prob_rule_class`, `num_threads` instead of `set_bart_machine_num_cores()`. Data are any Tables.jl table (a named tuple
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
model = fit(BartModel, Xtr, y[train]; seed = 1, num_threads = 2)    # defaults: 50 trees, 250 burn-in, 1000 samples
println(summary_text(model))                                         # R's print(), line for line
yhat = predict(model, Xte)
ci = credible_intervals(model, Xte; conf_level = 0.95)              # rows x 2: the interval of f(x)
pi_ = prediction_intervals(model, Xte; conf_level = 0.95)           # rows x 2: the interval of a new y
@assert size(ci) == (length(test), 2) && all(pi_[:, 1] .<= ci[:, 1]) && all(ci[:, 2] .<= pi_[:, 2])
println("test RMSE ", regression_errors(y[test], yhat).rmse)
```

## 2. Classification

```julia
labels = [v > 0.5 ? "high" : "low" for v in X.x1 .+ 0.2 .* randn(rng, n)]
classifier = fit(BartModel, Xtr, labels[train]; target = "high", seed = 1)   # predict() gives the probability of the target
p_high = predict(classifier, Xte)
@assert all(0 .<= p_high .<= 1) && Set(predict_classes(classifier, Xte)) ⊆ Set(["high", "low"])
level = [v < 1 / 3 ? "low" : v < 2 / 3 ? "mid" : "high" for v in X.x1]       # three classes: a multiclass model
multi = fit(BartModel, Xtr, level[train]; seed = 1, num_trees = 20)
@assert all(isapprox.(sum(class_probabilities(multi, Xte); dims = 2), 1))
println(var_importance(multi).mean)                                          # which features split; plot_var_importance draws it
averages = partial_dependence(multi, Xtr, "x1", [0.2, 0.8])                  # values x draws x classes; plot_partial_dependence(...; classes) draws it
```

## 3. Tuning by cross-validation

```julia
cv = cross_validate(Xtr, y[train]; grid = (num_trees = [20, 50], k = [2, 3]), folds = 5, seed = 1)
println("RMSE ", cv.rmse, ", best ", cv.points[cv.best])       # R's k_fold_cv errors of the out-of-fold predictions, one per grid point
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```julia
tuned = fit_cv(Xtr, y[train]; num_trees_cvs = [20, 50], k_cvs = [2, 3], nu_q_cvs = [(3, 0.9)], num_folds = 3, seed = 1)
println(tuned.cv_stats)                                          # a table of the settings tried, best first
@assert num_trees(tuned.model) == tuned.cv_stats.num_trees[1]    # tuned.model is a model of all rows, like any other
searched = fit_cv(Xtr, y[train]; num_trees_cvs = [20, 50], k_cvs = [2, 5], num_folds = 3, search = :random, search_budget = 4, seed = 1)
println(searched.cv_trials.oos_error)                            # also search = :halving or :bayesopt
```

## 4. Which predictors matter

```julia
imp = replicate_inclusion(Xtr, y[train]; num_replicates = 5, seed = 1)       # R's investigate_var_importance
println(imp)
selected = select_variables(Xtr, y[train]; num_replicates = 5, num_permutations = 20, seed = 1)
println("selected (local rule): ", selected.local_names)
test_x3 = permutation_test(Xtr, y[train]; columns = ["x3"], num_permutations = 20, seed = 1)   # R's cov_importance_test
println("p-value for x3: ", test_x3.p_value)
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```julia
sel_cv = select_variables_cv(Xtr, y[train]; num_folds = 3, num_replicates = 2, num_permutations = 20, seed = 1)   # R's var_selection_by_permute_cv
println(sel_cv.best_method, ": ", sel_cv.important_vars_cv)
println(inclusion_proportions(model; count_trees = true))
println(split_probabilities(model))
```

## 5. Convergence

```julia
chains = fit(BartModel, Xtr, y[train]; seed = 1, num_chains = 4)
c = convergence(chains)                # R-hat and effective sample sizes
println(c)
c.rhat > 1.05 && println("not converged: raise num_burn_in and num_samples")
println(convergence_diagnostics(chains, Xtr).text)    # R's text; a model of three or more classes has it too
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
dependence = partial_dependence(model, Xtr, "x1", values)      # a row per value, a column per draw
band = [quantile(dependence[i, :], [0.025, 0.975]) for i in eachindex(values)]
@assert size(dependence, 1) == length(values)
```

## 7. R's messages and warnings

```julia
using Test: @test_logs
fit(BartModel, Xtr, y[train]; seed = 1, num_trees = 10, verbose = true)      # prints what R prints before the sampler starts
unseen = merge(Xte, (; g = fill("d", length(test))))                         # a level that the training data did not have
@test_logs (:warn, r"g_d") predict(model, unseen; verbose = true)            # a warning of Julia's, as every function that predicts gives
```

## 8. Saving and loading (the file R and every other language reads)

```julia
path = joinpath(mktempdir(), "model.bart")
write(path, model)                       # in R: bart_machine_load(path)
loaded = load_model(path)
@assert predict(loaded, Xte) == yhat
```

## 9. Causal effects of a binary treatment

```julia
z = rand(rng, n) .< 1 ./ (1 .+ exp.(-3 .* (X.x1 .- 0.5)))     # treatment, more likely when x1 is large
y_obs = y .+ z .* (1 .+ 2 .* X.x2)                            # effect 1 + 2 x2, average 2
causal = fit_causal(X, z, y_obs; seed = 1, num_trees = 50)
println(model_summary(causal).estimates)                      # ATE, ATT, ATC: estimate, sd, lower, upper, n
effects = causal_effects(causal, Xte)
@assert length(effects.cate_mean) == length(test)
```

## 10. Survival, competing risks and recurrent events

```julia
time = ceil.(-log.(rand(rng, n)) ./ exp.(-2 .+ X.x1) .* 10)
censor = rand(rng, 5:60, n)
obs_time, event = min.(time, censor), Int.(time .<= censor)
survival = fit_survival(X, obs_time, event; num_time_points = 15, seed = 1, num_trees = 50)
curves = event_curves(survival, rows(X, test[1:3]))    # survival_mean, rmst_mean, median_estimate, ...
println(keys(curves))
cause = [e == 0 ? 0 : (x > 0.5 ? 1 : 2) for (e, x) in zip(event, X.x2)]
risks = fit_competing_risks(X, obs_time, cause; num_time_points = 15, seed = 1, num_trees = 50)
end_time = rand(rng, 10:30, n)
event_times = [[t for t in 1:e if rand(rng) < 0.05 + 0.2 * X.x1[i]] for (i, e) in enumerate(end_time)]
recurrent = fit_recurrent(X, event_times, end_time; seed = 1, num_trees = 50)
```

## 11. Zeros and positive values: hurdle models

```julia
amount = [rand(rng) < 1 / (1 + exp(-2 * (2x - 1))) ? exp(1 + x2 + 0.5 * randn(rng)) : 0.0 for (x, x2) in zip(X.x1, X.x2)]
hurdle = fit_hurdle(Xtr, amount[train]; seed = 1, num_trees = 50)
hp = hurdle_predictions(hurdle, Xte)                 # E(y | x) with intervals, prob_zero, the positive mean
@assert all(0 .<= hp.prob_zero .<= 1)
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

```julia
grouped = fit_extended(Xtr, y[train]; linear_covariates = ["x2"], random_intercepts = "g", seed = 1, num_trees = 50)
println(vec(mean(linear_part(grouped).beta; dims = 1)))        # the coefficient of x2; also random_intercepts and tau_sq
ep = extended_predictions(grouped, Xte)                        # mean, lower, upper, prediction_lower, prediction_upper, sd_mean
@assert all(ep.prediction_lower .<= ep.lower)
aft = fit_extended(X, log.(obs_time); censored = event .== 0, seed = 1, num_trees = 50)      # an accelerated failure time model
@assert size(aft_survival(aft, Xte, [5, 10, 20]).survival_mean) == (3, length(test))
ordered = fit_ordinal(Xtr, level[train], ["low", "mid", "high"]; seed = 1, num_trees = 50)   # the levels from the lowest to the highest
@assert all(isapprox.(sum(class_probabilities(ordered, Xte); dims = 2), 1)) && size(cutpoints(ordered), 2) == 2
```

## 13. A Bayesian causal forest

```julia
forest = fit_bcf(X, z, y_obs; seed = 1, num_trees = 50, num_effect_trees = 20, num_burn_in = 250)   # R's bart_machine_bcf; defaults: 200 and 50 trees, 500
println(model_summary(forest).estimates)                       # ATE, ATT, ATC by mean, sd, lower, upper
@assert length(causal_effects(forest, Xte).cate_mean) == length(test)
```
