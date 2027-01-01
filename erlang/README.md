# bartmachine for Erlang and Elixir

Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with credible and prediction intervals, the importance of variables, variable selection, partial dependence and more. A NIF over the C++
engine of the R package [bartMachine](https://github.com/kapelner/bartMachine); a model with a seed is the same, bit for bit, in every language that
the engine has a package for.

```erlang
%% rebar.config
{deps, [bartmachine]}.
```

```erlang
X = [{<<"area">>, Areas}, {<<"city">>, Cities}],
{ok, Model} = bartmachine:bart_machine(X, Prices, #{seed => 1, num_chains => 4}),
ok = bartmachine:print(Model),                    % R's print() of the model; summary/1 gives it as a binary
{ok, Means} = bartmachine:predict(Model, NewHomes),
{ok, Intervals} = bartmachine:calc_prediction_intervals(Model, NewHomes),
ok = bartmachine:bart_machine_save(Model, "homes.bart").      % read by R, Python, Julia, ... too
```

```elixir
# mix.exs: {:bartmachine, "~> 2.4"}
x = %{"area" => areas, "city" => cities}
{:ok, model} = :bartmachine.bart_machine(x, prices, %{seed: 1, num_chains: 4})
{:ok, means} = :bartmachine.predict(model, new_homes)
```

The models of bartMachine 2.3.0 built on the same forests (`bart_machine_causal/4`, `bart_machine_survival/4`, `bart_machine_competing_risks/4`, `bart_machine_recurrent/4`,
`bart_machine_hurdle/3`, `bart_machine_count/3`, as R's `bart_machine_causal()`, ...) give their results as maps by R's names, and `bart_machine/3` with three or more classes gives a
multiclass model, as R's `bartMachine()` does (`bart_machine_multiclass/3` for the other methods). `bart_machine_load/1` reads a model file of any kind.

```erlang
{ok, Causal} = bartmachine:bart_machine_causal(X, Treatment, Y, #{seed => 1, num_chains => 2}),
{ok, #{estimates := [Ate, Att, Atc]}} = bartmachine:summary_values(Causal), % each [Mean, Sd, Lower, Upper]
{ok, Survival} = bartmachine:bart_machine_survival(X, Time, Event, #{num_time_points => 8}),
{ok, #{survival_mean := Curves, rmst_mean := Rmst}} = bartmachine:predict(Survival, NewRows, #{}).
```

The build compiles the engine with `make` (see `c_src/Makefile`): it needs make, a C++17 compiler and nothing else, and takes a few minutes.
The [guide](guides/guide.md) goes through everything, and the [vignette](guides/vignette.md) is the counterpart of R's, with its numbers.

Models whose sampler does more than the trees, as R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`,
`quantile`, `nonparametric_errors` or an ordered factor, and Bayesian causal forests (`bart_machine_bcf()`):

```erlang
{ok, Grouped} = bartmachine:bart_machine_extended(X, Y, #{linear_covariates => [age], random_intercepts => school}),
{ok, #{mean := Mean, sd_mean := Noise}} = bartmachine:predict(Grouped, NewRows, #{}),    % and intervals; get_linear_part/1
{ok, Chains} = bartmachine:bart_machine_convergence_diagnostics(Grouped, X),                                   % f(x) with the linear part and the intercepts
{ok, Q90} = bartmachine:bart_machine(X, Y, #{quantile => 0.9}),                                                % the 0.9 quantile of y instead of its mean
{ok, Skewed} = bartmachine:bart_machine(X, Y, #{nonparametric_errors => true}),                                % errors that are not normal; error_prior
{ok, #{grid := At, density := Density}} = bartmachine:get_error_density(Skewed),
{ok, Aft} = bartmachine:bart_machine_extended(X, LogTime, #{censored => Censored}),                            % bart_machine_aft_survival/4
{ok, Ordered} = bartmachine:bart_machine_ordinal(X, Grade, [low, mid, high], #{}),                             % class_probs, get_cutpoints/1
{ok, #{averages := Shown}} = bartmachine:pd_plot(Ordered, X, age, [30, 50, 70]),                                 % the probability of every level
{ok, #{model := Tuned}} = bartmachine:bart_machine_cv(X, Grade, #{levels => [low, mid, high]}),                  % and the others that take `levels`
{ok, Forest} = bartmachine:bart_machine_bcf(X, Treatment, Y, #{}),                                             % summary_values/1
{ok, #{cate_mean := Effects}} = bartmachine:bcf_effects(Forest, NewRows, #{}).
```

Models built in the background, as R's `wait = FALSE`: `bart_machine/3` and the other functions that build a model, `bart_machine_cv/3` among them, give a build at once with
`wait => false`, and threads of the engine build the model.

```erlang
{ok, Build} = bartmachine:bart_machine(X, Y, #{num_samples => 100000, num_chains => 4, seed => 1, wait => false}),
{ok, #{progress := Share}} = bartmachine:bart_machine_progress(Build),   % also num_samples_completed, convergence, sampling_error; bartmachine:print(Build)
{ok, #{draws := Draws}} = bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => 1,   % plots the draws of every chain until they are done; undefined: once
    on_plot => fun(#{figure := Figure}) -> {ok, Png} = bartmachine:figure_png(Figure, #{}), file:write_file("build.png", Png) end}),
ok = bartmachine:bart_machine_stop(Build),                               % enough: use the draws that there are
{ok, Early} = bartmachine:bart_machine_wait(Build).                      % or bart_machine_wait(Build, Timeout)
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in there is none, and
waiting gives an error. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and
`bart_machine_cv/3` its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. The build ends when no process
refers to it any more. The convergence and the sampling error are those of the models of `bart_machine/3` (up to two classes), `bart_machine_extended/3` and `bart_machine_ordinal/4`; they can
take a second or two, so a loop that polls asks with `convergence => false`. `bart_machine_watch/2` is for the same models. (The flag of `new_stop/0`, in contrast, gives a fit up.)

With the option `levels`, the values of an ordinal response from the lowest to the highest, `k_fold_cv/3`, `bart_machine_cv/3`, `cov_importance_test/3`,
`investigate_var_importance/3`, `interaction_investigator/3`, `var_selection_by_permute/3` and `var_selection_by_permute_cv/3` do what R does with an ordered factor, also with
`linear_covariates` and `random_intercepts`. They compare models by the ranked probability score (`rps`), which is aware of the order of the levels.

## Tuning, selection and messages, as in R

| R | Here |
|---|---|
| `k_fold_cv()` | `k_fold_cv/3` (`grid`, `k_folds`, `folds_vec`, `loss_function`, `prob_rule_class`, `heteroskedastic`): out-of-fold predictions, R's errors, the folds and `best` |
| `bartMachineCV()` | `bart_machine_cv/3` (`num_trees_cvs`, `k_cvs`, `nu_q_cvs`, `sample_k_cvs`, `sparse_cvs`, `heteroskedastic_cvs`, ..., `search => bayesopt`, `search_budget`): `#{model, cv_stats, folds, cv_trials}` |
| `var_selection_by_permute_cv()` | `var_selection_by_permute_cv/3`: `#{best_method, important_vars_cv, error_by_method, folds, ...}` |
| `get_var_counts_over_chain(type = "trees")` | `get_var_counts_over_chain(Model, #{type => trees})`, `get_var_props_over_chain(Model, #{type => trees})` |
| `fit$split_probs`, `fit$split_concentrations` | `split_probabilities/1`, `split_concentrations/1` |
| `get_projection_weights(regression_kludge = TRUE)` | `get_projection_weights(Model, X, New, #{regression_kludge => true, y => Y})` |
| `check_assumption_homoskedasticity()`, `check_assumption_independence()`, `check_assumption_error_normality()` | `check_assumption_homoskedasticity/3`, `check_assumption_independence/2` (`order`, `groups`, `coordinates`), `check_assumption_error_normality/2` (also of `bart_machine_extended/3`); the first and the last give R's plot as `figure`, unless `plot => false` |
| `check_calibration()`, `log_predictive_density()`, `check_posterior_predictive()`, `check_systematic_error_regions()`, `check_extrapolation()` | `check_calibration/3`, `log_predictive_density/3`, `check_posterior_predictive/3` (`statistics`: names, or functions of yours), `check_systematic_error_regions/3`, `check_extrapolation/4` |
| `check_survival_predictions()`, `check_causal_assumptions()` | `check_survival_predictions/3`, `check_causal_assumptions/3` |
| `print()` of these checks, and their plots | `print/1`, `check_text/2`; `figure` or `figures` of the map, `plot_check_calibration/1`, ... |
| the list of `summary()`, `glance()`, `tidy()`, `augment()` | `summary_values/1`, `glance/1`, `tidy/2`, `augment/2` |
| of a multiclass model: `pd_plot()`, `investigate_var_importance()`, `cov_importance_test()` | `pd_plot/5`, `investigate_var_importance/2`, `cov_importance_test/3`, and `plot_investigate_var_importance/2`, `plot_cov_importance_test/2` (`multiclass => true`) |
| `bart_predict_for_test_data()`, `bart_machine_get_sd_posterior()` | `bart_predict_for_test_data/4`, `bart_machine_get_sd_posterior/2` of a heteroskedastic model |
| `plot_convergence_diagnostics()` | `plot_convergence_diagnostics/1`: the four figures |
| `bart_machine_build_info()` | `bart_machine_build_info/0` |
| `verbose = TRUE` | `verbose => true` prints R's messages; R's warnings, such as unknown features of new data, go to `logger`. Off by default |
| `print_tree_illustrations = TRUE` | `print_tree_illustrations => true` draws the trees of a new model to PNG files in the working directory, one per posterior sample. Off by default |

## Indexing

Every index the package takes or returns is from 1, as `lists:nth/2` and `element/2` count: posterior samples (`extract_raw_node_data(Model, X, 1)`), the
trees, nodes, daughters and split features of `extract_raw_node_data/3` (the root of the first tree is tree 1, node 1), the leaf numbers of `leaves/2`, the
rows of `bart_machine_convergence_diagnostics/3` (`rows`, `row`, `chains_f`), the fold labels of `k_fold_cv/3` (1, ..., k) and its `best` (a point of the
grid), the `class` of the diagnostics of a multiclass model and of the predictions of an ordinal one, the subjects of the
person-time records (`record_subject`) and the positions in the grid of times (`record_time`). `nan` marks none (the `left` and `split_feature` of
a leaf). The depth of a node is a count, not an index: 0 at the root. Positions within a binary (`node_prediction_training_data_indices/3`) are offsets, which `binary:at/2`
counts from 0.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## In a checkout of the repository

```sh
python3 bindings/vendor.py erlang/c_src/engine      # the engine's sources, which are git-ignored
cd erlang && rebar3 eunit
```

To cite: Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4). doi:10.18637/jss.v070.i04

MIT license. The headers of Eigen (MPL 2.0) and Boost (BSL 1.0) in `c_src/engine/include` keep theirs: see `c_src/engine/LICENSES`.
