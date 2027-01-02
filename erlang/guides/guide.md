# Guide

The code of this guide, with its numbers, is the test `test/bartmachine_guide_tests.erl`: what is printed here is what the code gives. With a `seed`
and `num_chains` it is the same on every machine. The examples are in Erlang; a section at the end shows the same in Elixir.

## What BART is

Bayesian additive regression trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus noise. A prior
keeps each tree small, and a Markov chain Monte Carlo sampler draws sums of trees from their posterior distribution. Each draw is a whole model:
their average is the prediction, and their spread says how uncertain it is. So BART gives credible intervals for the mean response and prediction
intervals for new responses without further work, finds interactions and nonlinear effects by itself, and needs little tuning. For two classes, the
same sum of trees models the probability through a probit link.

This application is a NIF over the C++ engine of the R package [bartMachine](https://github.com/kapelner/bartMachine) (Kapelner and Bleich 2016).

## Installing

`{deps, [bartmachine]}.` in `rebar.config`, or `{:bartmachine, "~> 2.4"}` in `mix.exs`. The build compiles the engine with `make` and a C++17
compiler, which takes a few minutes. Erlang/OTP 27 or later.

## Data

A table is a list of `{Name, Values}`, or a map from names to values; names are binaries or atoms. A column of numbers is numbers; a column of
binaries or atoms is a factor, whose levels are sorted by their bytes. The atoms `nan`, `nil`, `undefined` and `null` are missing values, `infinity` and
`neg_infinity` numbers.

The data of this guide are 200 rows made without a random number generator. The response depends on `x1` and `x2` together, on `x3` in a curve and
on the region; `x4` has no effect.

```erlang
Part = fun(I, By) -> X = I * By, X - trunc(X) end,
Rows = lists:seq(1, 200),
X1 = [Part(I, 0.6180339887) || I <- Rows],
X2 = [Part(I, 0.7548776662) || I <- Rows],
X3 = [Part(I, 0.5698402910) || I <- Rows],
X4 = [Part(I, 0.4142135623) || I <- Rows],
Region = [lists:nth(I rem 3 + 1, [<<"north">>, <<"south">>, <<"east">>]) || I <- Rows],
Noise = fun(I) -> 0.6 * (Part(I, 0.3247179572) + Part(I, 0.2207440846) + Part(I, 0.8191725134) - 1.5) end,
South = fun(I) -> case I rem 3 of 1 -> 2.0; _ -> 0.0 end end,
Y = [10.0 * Part(I, 0.6180339887) * Part(I, 0.7548776662) + 20.0 * (Part(I, 0.5698402910) - 0.5) * (Part(I, 0.5698402910) - 0.5)
     + South(I) + Noise(I) || I <- Rows],
X = [{x1, X1}, {x2, X2}, {x3, X3}, {x4, X4}, {region, Region}].
%% Y = [6.6817, 3.9375, 3.4946, ...]
```

## A regression

```erlang
Options = #{num_chains => 4, seed => 1, num_threads => 1},
{ok, Model} = bartmachine:bart_machine(X, Y, Options),
{ok, Info} = bartmachine:info(Model).
%% #{num_trees => 50, num_samples => 0, classification => false,
%%   features => [<<"x1">>, <<"x2">>, <<"x3">>, <<"x4">>, <<"region_east">>, <<"region_north">>, <<"region_south">>], ...}

{ok, Fitted} = bartmachine:predict(Model, X).                  % bartmachine:regression_errors(Y, Fitted): rmse 0.161, as R computes it

New = [{x1, [0.5, 0.9]}, {x2, [0.5, 0.9]}, {x3, [0.5, 0.1]}, {x4, [0.5, 0.5]}, {region, [<<"south">>, <<"east">>]}],
{ok, Mean} = bartmachine:predict(Model, New).                  % [4.51, 11.25]
{ok, Credible} = bartmachine:calc_credible_intervals(Model, New).   % [{3.96, 5.10}, ...]: where the mean is, with 95% probability
{ok, Future} = bartmachine:calc_prediction_intervals(Model, New).   % [{3.66, 5.38}, ...]: where a new response will be
{ok, [Row1, Row2]} = bartmachine:bart_machine_get_posterior(Model, New).        % 1000 draws for each row; in none of them is row 1 above row 2
{ok, SigSqs} = bartmachine:get_sigsqs(Model).                      % math:sqrt(bartmachine:mean(SigSqs)): 0.32; the noise has 0.3
```

The model is for regression because `Y` is numbers. New data are matched to the training data by the names of the columns, in any order. The
option `conf_level` changes the 95%.

### Has the sampler converged?

```erlang
{ok, Convergence} = bartmachine:convergence(Model).
%% #{rhat => 1.080, ess_bulk => 33, ess_tail => 424} (rounded)
```

This is the R-hat of sigma^2, which moves slowly in BART: values well above 1.01 are common, and are no reason by themselves for a longer burn-in, which can predict better or worse.
`bartmachine:summary/1` gives that of f(x), and with `new_data` and `new_y` the error on held-out data, by which to compare settings. A longer burn-in and thinning may bring R-hat down:

```erlang
{ok, Longer} = bartmachine:bart_machine(X, Y, Options#{num_burn_in => 3000, thin => 5}),
bartmachine:convergence(Longer).      % rhat 1.199, ess_bulk 15, ess_tail 81
bartmachine:predict(Longer, New).     % [4.64, 11.26]
```

These data have very little noise, which makes the chains of sigma^2 slow: R-hat stays above the usual limit of 1.05 with the default burn-in of
250 iterations and also with 3000 and thinning, where these few seeded chains happen to agree even less. The predictions moved little, as is common. Look at R-hat before trusting intervals;
the figure `sigsqs` of `bartmachine:plot_convergence_diagnostics(Model)` shows the chains.

`bartmachine:bart_machine_convergence_diagnostics/3` is R's `bart_machine_convergence_diagnostics()`: R-hat, the effective sample sizes and Geweke's z-scores
of sigma^2, of the number of leaves and of f(x) at rows of the training data, numbers equal to R's. A model does not keep its training data, so
they are given again:

```erlang
{ok, Diagnostics} = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{num_rows => 20, max_rows_shown => 3}),
bartmachine:print_convergence_diagnostics(Diagnostics).
%% bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
%% 4 chains of 250 post burn-in draws each, all started from stumps
%%   sigsq        R-hat   1.080  ESS bulk      33  ESS tail     424  Geweke max|z|  9.24  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
%%   num_leaves   R-hat   1.242  ESS bulk      13  ESS tail      35  Geweke max|z|  2.27  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
%%   f(x) at 20 training rows (response scale; 4 chains of 250 draws):
%%     R-hat: median 1.277, max 1.814;  ESS bulk: min 6;  ESS tail: min 13
%%     20 of 20 rows with R-hat > 1.01: 64 (1.814), 11 (1.765), 43 (1.580), ...
%%   ...
#{results := #{rhat := RHats, converged := [Converged]}} = Diagnostics.   % 22 R-hats: sigma^2, the leaves, the 20 rows; Converged 0.0
```

## Classification

A response of binaries or atoms has classes, of which there must be two. The model predicts the probability of one: by default of the second when
their texts are sorted (`<<"yes">>`, `true`), here of the one asked for with `target`.

```erlang
Labels = [case V > 6 of true -> <<"high">>; false -> <<"low">> end || V <- Y],
{ok, Classifier} = bartmachine:bart_machine(X, Labels, Options#{target => <<"high">>}),
bartmachine:classes(Classifier).                 % {<<"low">>, <<"high">>}
bartmachine:predict(Classifier, New).            % {ok, [0.034, 0.999]}
bartmachine:predict_class(Classifier, New).    % {ok, [<<"low">>, <<"high">>]}
{ok, InSample} = bartmachine:predict(Classifier, X),
bartmachine:classification_errors([case L of <<"high">> -> 1.0; _ -> 0.0 end || L <- Labels], InSample, 0.5).
%% counts [[A, B], [C, D]] with A + D = 199 of the 200 right, as R's summary computes them
```

## Missing values

Missing values need no imputation. With `use_missing_data` the trees send them to the left or the right of a split; with `missing_indicators` they
can also split on whether a value is missing.

```erlang
Holes = [case I rem 10 of 1 -> nil; _ -> V end || {I, V} <- lists:zip(Rows, X3)],
XHoles = [{x1, X1}, {x2, X2}, {x3, Holes}, {region, Region}],
bartmachine:bart_machine(XHoles, Y, Options).
%% {error, {invalid, <<"the data have missing values: set use_missing_data">>}}
{ok, Tolerant} = bartmachine:bart_machine(XHoles, Y, Options#{use_missing_data => true, missing_indicators => true}),
bartmachine:feature_names(Tolerant).
%% {ok, [<<"x1">>, <<"x2">>, <<"x3">>, <<"region_east">>, <<"region_north">>, <<"region_south">>, <<"M_x3">>]}
bartmachine:predict(Tolerant, [{x1, [0.5]}, {x2, [0.5]}, {x3, [nil]}, {region, [nil]}]).    % {ok, [5.01]}
```

A level of a factor that the training data did not have is not a missing value: it is none of the known levels.

## Which variables matter

```erlang
bartmachine:get_var_props_over_chain(Model).
%% the share of every feature among the splits: x1 0.315, x2 0.297, x3 0.331, x4 0.005, region_east 0.011, region_north 0.007, region_south 0.034
{ok, Pairs} = bartmachine:interaction_counts(Model).
%% trees that split on x2 below x1 or the other way round: 10408; on x1 and x4: 97

%% a test: does the model fit worse when a column is permuted? With 19 permutations the smallest p-value is 1 / 20.
Small = Options#{num_trees => 20, num_samples => 200, num_permutations => 19},
bartmachine:cov_importance_test(X, Y, Small#{covariates => [x3]}).   % fit (pseudo R^2) 0.991, p_value 0.05
bartmachine:cov_importance_test(X, Y, Small#{covariates => [x4]}).   % p_value 0.70

%% which features are used more often than in models of a permuted response?
{ok, Selected} = bartmachine:var_selection_by_permute(X, Y, Options#{num_samples => 200, num_replicates => 5, num_permutations => 39}).
%% #{local => [<<"x1">>, <<"x2">>, <<"x3">>], global_max => [<<"x1">>, <<"x2">>, <<"x3">>], ...}: the three features that matter. The models
%% of the selection always have uniform split probabilities, whatever sparse says (the sparse prior raised the cutoffs until nothing was taken)
```

`investigate_var_importance/3` and `interaction_investigator/3` repeat the counts over several models, to see how stable they are.

A permutation test can stop early, as R's `stop_alpha` lets it: once so many permuted models fit at least as well as the model that its p-value must
be above `stop_alpha`, further permutations cannot change the verdict. `bartmachine:linearity_test/3` is R's `linearity_test()`: the test of all
columns for a model of the residuals of a linear model (`ols_residuals/2`), whose fit is better than chance if the response is not linear in the
data. Its null draws are not permutations but sign flips of the residuals (each scaled by its leverage, then projected on the design again), so
that it keeps its level when the noise has unequal variances:

```erlang
bartmachine:cov_importance_test(X, Y, Small#{covariates => [x4], stop_alpha => 0.2}).   % 6 permutations done, p_value 0.71
bartmachine:linearity_test(X, Y, Small).                                          % fit 0.974, p_value 0.05: Y is not linear in X
```

## The trees and their nodes

R's functions on the nodes of the trees take the training data again, as a model does not keep them: `extract_raw_node_data/3` is R's `extract_raw_node_data()`,
a row per node of every tree of a posterior sample (from 1, as R's `g`); `get_projection_weights/3` R's `get_projection_weights()`, the weights that
the training responses get in a prediction; `leaves/2` the leaf of every row in every tree and `node_prediction_training_data_indices/3` R's
`node_prediction_training_data_indices()`; `dummify_data/1,2` R's `dummify_data()`:

```erlang
{ok, Single} = bartmachine:bart_machine(X, Y, Options#{num_trees => 20, num_samples => 200, num_chains => 1}),
{ok, #{is_leaf := IsLeaf, num_records := Records}} = bartmachine:extract_raw_node_data(Single, X, 1).
%% 92 nodes, 56 of them leaves, which hold the 200 training rows 4000 times: each row once in each of the 20 trees
{ok, [Weights | _]} = bartmachine:get_projection_weights(Single, X, New).   % 200 weights, adding up to 1
{ok, #{names := Names, matrix := Matrix}} = bartmachine:dummify_data(X).
%% Names: x1, x2, x3, x4, region_east, region_north, region_south; Matrix: 200 rows
```

## Cross-validation

```erlang
{ok, #{predictions := Predictions, points := Points, rmse := Rmse, best := Best}} =
    bartmachine:k_fold_cv(X, Y, Options#{num_samples => 200, grid => #{k => [2, 3], num_trees => [20, 50]}, k_folds => 5}).
%% Points: [#{k => 2, num_trees => 20}, #{k => 2, num_trees => 50}, #{k => 3, num_trees => 20}, #{k => 3, num_trees => 50}]
%% Predictions: for each point the out-of-fold predictions at the 200 rows. Rmse, that of each: 0.504, 0.486, 0.526, 0.455. Best: 4, the last
```

Out of sample the error is about 0.5, against 0.16 on the training data: always judge a model by rows it has not seen.

`bart_machine_cv/3` is R's `bartMachineCV()`: it tries settings in the same way and builds the model of all rows with the best one, a model like any other. With
`verbose => true` it prints R's lines about them:

```erlang
{ok, #{model := Tuned, cv_stats := #{num_trees := [Trees | _], k := [K | _], oos_error := Errors}}} =
    bartmachine:bart_machine_cv(X, Y, Options#{num_samples => 200, num_trees_cvs => [20, 50], k_cvs => [2, 3], nu_q_cvs => [{3, 0.9}], verbose => true}).
%% cv_stats: the settings in the order of their errors, the chosen one first
```

A grid grows quickly; `search => random`, `halving` or `bayesopt` searches between the smallest and the largest values instead, with the work of
`search_budget` settings, and `cv_trials` lists its trials. `var_selection_by_permute_cv/3` chooses in this way among the rules of `var_selection_by_permute/3`.

## Partial dependence

```erlang
{ok, #{averages := Dependence, figure := Curve}} = bartmachine:pd_plot(Model, X, x3, [0.1, 0.3, 0.5, 0.7, 0.9]).
%% Curve: R's plot, a figure (see Plots). Dependence: for each value 1000 draws of the average prediction. Their mean, and the 25th and 975th of the sorted draws:
%% 6.32 (5.66 to 7.03), 4.07 (3.60 to 4.43), 3.20 (3.00 to 3.37), 3.87 (3.50 to 4.22), 6.56 (5.87 to 7.12)
```

The curve is the parabola `20 (x3 - 0.5)^2` that the data were made with.

## Plots

The BEAM has no screen to plot on, so the plots of the R package come as pictures: a `plot_...` function returns a figure, of which
`figure_png/2` gives a PNG file (compressed with OTP's `zlib`), `figure_rgba/2` the pixels and `figure_json/1` a description.

```erlang
{ok, Intervals} = bartmachine:calc_credible_intervals(Model, X),
{ok, Figure} = bartmachine:plot_y_vs_yhat(Y, Fitted, #{intervals => Intervals}),
{ok, Png} = bartmachine:figure_png(Figure, #{width => 800, height => 600}),
ok = file:write_file("fit.png", Png).
```

There are `plot_check_assumption_error_normality/1`, `plot_check_assumption_homoskedasticity/3`, `plot_y_vs_yhat/3`, `plot_convergence_diagnostics/1` (four figures of the sampler),
`plot_sigsqs_histogram/2`, `plot_investigate_var_importance/2`, `plot_interaction_investigator/2`,
`plot_rmse_by_num_trees/1`, `plot_cov_importance_test/2` and `plot_var_selection_by_permute/2`. In Livebook, `Kino.Image.new(png, :png)` shows a figure.

## Is the model any good? The checks

The checks of R's bartMachine 2.4 say whether a model can be trusted beyond its errors. Each takes the model, the data that it was fitted to, and a map of options:
`check_calibration/3` (are the prediction intervals, or the probabilities, right?), `log_predictive_density/3` (which of several models of the same data predicts
best?), `check_posterior_predictive/3` (do simulated responses look like the real ones?), `check_systematic_error_regions/3` (where does the model err in one
direction?), `check_extrapolation/4` (which new rows are unlike the training data?), `check_survival_predictions/3` and `check_causal_assumptions/3`.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

```erlang
{ok, Calibration} = bartmachine:check_calibration(Model, X, #{k_folds => 3, seed => 1}),   % each fold is predicted by a model of the others
bartmachine:print(Calibration),                                                            % what R prints; a small p-value speaks against the calibration
#{table := #{p_value := _}, coverage := #{level := _}, figure := _} = Calibration,         % tables are maps of columns
Statistics = [mean, {largest, fun lists:max/1}],                                           % R's, and a function of your own
{ok, Simulated} = bartmachine:check_posterior_predictive(Model, X, #{statistics => Statistics, num_draws => 100, seed => 1}),
#{table := #{statistic := [<<"mean">>, <<"largest">>]}} = Simulated.
```

With the options `new_data` and `new_y` the checks are of new data, and the training data may be `undefined`, as for a model from a file, which has none.

## Saving, and sharing with other languages

```erlang
ok = bartmachine:bart_machine_save(Model, "model.bart"),
{ok, Loaded} = bartmachine:bart_machine_load("model.bart").       % predicts exactly what Model predicts
```

The file is the engine's own format, which the packages for every language read (R: `bart_machine_load()`). `to_binary/1` and `from_binary/1` do
the same in memory. A model is a reference to memory of the NIF: it cannot be sent to another node or stored with `term_to_binary/1`; send its
binary. The file has the names of the two classes of a classification model. Two things are not in it: the training data, and the record of the sampler, which the figures `sigsqs` and `mh_acceptance` of `plot_convergence_diagnostics/1` need.

`bart_machine_save/2` writes version 2 of the model file (compact trees), or for a classification version 3; `bart_machine_save(Model, Path, 1)` and `to_binary(Model, 1)` write version 1, the layout of
bartMachine 2.2, for programs that read only that, without names of classes (give them to `set_classes/3` after loading). `bart_machine_load/1` reads all of them, and a model file of any kind, the models of the next two
sections included, and `kind_of/1` names the kind of a binary.

## Causal effects, survival, hurdle models and counts

The models of R's `bart_machine_causal()`, `bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`,
`bart_machine_hurdle()` and `bart_machine_count()` are built from the same forests: `bart_machine_causal/4`, `bart_machine_survival/4`, `bart_machine_competing_risks/4`, `bart_machine_recurrent/4`,
`bart_machine_hurdle/3` and `bart_machine_count/3` (Poisson or negative binomial counts with exposures: `#{family => negative_binomial, exposure => Years}`, and
`predict(Model, New, #{exposure => 10})` for a new count over 10 years). Each takes the covariates as a table, its responses and one map of options: those of `default_options/0` for every forest it builds
and those of `default_wrapper_options/0` for its own. Results are maps from R's names to lists (a matrix is a list of rows). The test
`bartmachine_guide_tests:models_test_/0` runs this code.

```erlang
%% causal effects of a treatment that adds 2 to the response
Treatment = [case V > 0.5 of true -> 1; false -> 0 end || V <- X4],
Shifted = [V + 2 * T || {V, T} <- lists:zip(Y, Treatment)],
Opts = #{num_chains => 2, seed => 1, num_threads => 1},
{ok, Causal} = bartmachine:bart_machine_causal(X, Treatment, Shifted, Opts),
{ok, #{estimates := [[Ate, _Sd, Lower, Upper] | _]}} = bartmachine:summary_values(Causal),   % rows ATE, ATT, ATC
true = abs(Ate - 2) < 0.5 andalso Lower < Ate andalso Ate < Upper,
{ok, #{cate_mean := [_, _]}} = bartmachine:predict(Causal, New, #{}),

%% survival, with 8 times on the grid; the curves have a row per time and a column per row of New
{ok, Survival} = bartmachine:bart_machine_survival(X, Time, Event, Opts#{num_time_points => 8}),
{ok, #{times := Times, survival_mean := Curves}} = bartmachine:predict(Survival, New, #{}),
{8, 2} = {length(Times), length(hd(Curves))},
{ok, #{mean := Ratios}} = bartmachine:bart_machine_hazard_ratio(Survival, New, New, #{}),      % each time and all together: 9

%% a hurdle model, saved and read back
{ok, Hurdle} = bartmachine:bart_machine_hurdle(X, Spend, Opts),
ok = bartmachine:bart_machine_save(Hurdle, "hurdle.bart"),                                 % in a folder you may write to
{ok, Loaded} = bartmachine:bart_machine_load("hurdle.bart"),
hurdle = bartmachine:kind(Loaded),
{ok, #{prob_zero := [_, _]}} = bartmachine:predict(Loaded, New, #{}).
```

Recurrent events take a list of event times per subject and the end of its follow-up (`bart_machine_recurrent/4`; `predict/5` predicts for new
subjects with their histories); competing risks a cause 1, ..., C per event and 0 for censoring. What only fitting gives is in `fit_results/1`,
not in the file. These models are saved as version 3 of the model file, which R's `bart_machine_save()` writes too. Fits run on dirty CPU
schedulers and end when the caller dies, as every fit does.

## Three or more classes

`bart_machine/3` with more than two classes gives a multiclass model, as R's `bartMachine()` does: the multinomial probit with independent utilities unless
the option `multiclass_method` says otherwise (`probit`, `logit`, `sequential`; see `default_multiclass_options/0` and `bart_machine_multiclass/3`). The file holds the class
labels.

```erlang
Level = [if V < 3 -> <<"low">>; V < 6 -> <<"middle">>; true -> <<"high">> end || V <- Y],
{ok, Multi} = bartmachine:bart_machine(X, Level, Opts),
multiclass_probit_independent = bartmachine:kind(Multi),
{ok, [Row1, _]} = bartmachine:predict(Multi, New),   % a probability per class: high, low, middle
{ok, [_, <<"high">>]} = bartmachine:predict_class(Multi, New),
{ok, Sequential} = bartmachine:bart_machine_multiclass(X, Level, Opts#{multiclass_method => sequential, class_order => [<<"low">>, <<"middle">>, <<"high">>]}),
{ok, #{class_order := [<<"low">>, <<"middle">>, <<"high">>]}} = bartmachine:multiclass_info(Sequential).
```

## Long calls on the BEAM

- Everything that computes runs on a **dirty CPU scheduler**, so the other processes of the node go on. A node has as many dirty CPU schedulers as
  logical processors (`+SDcpu`); each call that computes holds one until it returns. Many fits at once therefore queue for them.
- The engine has **threads of its own** (OpenMP), `num_threads` of them per call, by default one per logical processor. They are not schedulers and
  the BEAM does not count them: ten fits at once with the default use ten times the processors. On a node that serves other work, set
  `num_threads => 1` or 2. Idle OpenMP threads spin for a moment before they sleep; the environment variable `OMP_WAIT_POLICY=passive` stops that.
  Each call does its work on a fresh operating-system thread, on which the dirty scheduler waits, because dirty schedulers have small stacks.
- **Stopping.** A call ends with `{error, interrupted}`, within about 0.1 seconds, when the process that made it dies (a monitor in the NIF sees
  it), so killing a process frees its dirty scheduler; or when a flag is raised:

  ```erlang
  Flag = bartmachine:new_stop(),
  {ok, _} = timer:apply_after(5000, bartmachine, stop, [Flag]),        % a time limit
  bartmachine:bart_machine(X, Y, Options#{stop => Flag}).
  ```

- **Progress.** With `progress => Pid`, the process `Pid` gets `{bartmachine_progress, Caller, Share}` now and then, `Share` going from 0 to 1. The
  calling process is busy until the call returns, so give another process, or read the messages afterwards.
- Models and figures are **freed by the garbage collector** when no process has them any more.
- Results are lists, which for the 1000 draws of many rows are large: `bart_machine_get_posterior/3` of 10,000 rows is 10 million floats.

## From Elixir

```elixir
x = %{"x1" => x1, "x2" => x2, "region" => region}        # or a keyword list: [x1: x1, x2: x2, region: region]
{:ok, model} = :bartmachine.bart_machine(x, y, %{seed: 1, num_chains: 4})
{:ok, mean} = :bartmachine.predict(model, %{"x1" => [0.5], "x2" => [0.5], "region" => ["south"]})
{:ok, [{lower, upper}]} = :bartmachine.calc_prediction_intervals(model, %{"x1" => [0.5], "x2" => [0.5], "region" => ["south"]}, %{conf_level: 0.9})

case :bartmachine.bart_machine(x, y, %{num_trees: 0}) do
  {:error, {:invalid, message}} -> IO.puts(message)
end

{:ok, %{sigsqs: figure}} = :bartmachine.plot_convergence_diagnostics(model)
{:ok, png} = :bartmachine.figure_png(figure, %{width: 800, height: 600})
File.write!("sigsqs.png", png)
```

Elixir's strings are binaries and `nil` is a missing value, so data frames turned into maps of lists work as they are. (The Elixir code was not run:
see TESTED.md.)

## Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*, 70(4),
1-40. doi:10.18637/jss.v070.i04
