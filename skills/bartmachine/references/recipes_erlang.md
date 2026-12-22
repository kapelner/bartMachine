# bartMachine recipes in Erlang (the `bartmachine` application, 2.3.0)

The Erlang application runs the engine of R's bartMachine in a NIF: for the same data, options and seed it gives R's numbers bit for bit, and its
model files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names as keys of a map of options,
`prob_rule` for `prob_rule_class`, `num_threads` instead of `set_bart_machine_num_cores()`. Data are a list of `{Name, Values}` or a map of columns,
and every function returns `{ok, Result}` or `{error, Reason}`. Every block below is run, in order, by `scripts/dev/run test-lang erlang` as the
expressions of the shell (`file:eval/1`); in Elixir the calls are the same, `:bartmachine.fit(x, y, %{seed: 1})`.

## 0. Setup and example data

```erlang
_ = rand:seed(exsss, 1),
N = 200,
Uniform = fun() -> [rand:uniform() || _ <- lists:seq(1, N)] end,
[X1, X2, X3] = [Uniform(), Uniform(), Uniform()],
G = [lists:nth(rand:uniform(3), [a, b, c]) || _ <- lists:seq(1, N)],                % atoms and binaries become factors, as in R
X = [{x1, X1}, {x2, X2}, {x3, X3}, {g, G}],
Y = [10 * math:sin(math:pi() * A * B) + 20 * math:pow(C - 0.5, 2) + rand:normal() || {A, B, C} <- lists:zip3(X1, X2, X3)],
Rows = fun(Table, From, Count) -> [{Name, lists:sublist(Values, From, Count)} || {Name, Values} <- Table] end,
{Xtr, Xte} = {Rows(X, 1, 150), Rows(X, 151, 50)},
{Ytr, Yte} = lists:split(150, Y).
```

## 1. Regression: fit, predict, intervals

```erlang
{ok, Model} = bartmachine:fit(Xtr, Ytr, #{seed => 1, num_threads => 2}),            % defaults: 50 trees, 250 burn-in, 1000 samples
bartmachine:print(Model),                                                           % R's print(), line for line
{ok, Yhat} = bartmachine:predict(Model, Xte),
{ok, Ci} = bartmachine:credible_intervals(Model, Xte, #{conf_level => 0.95}),       % for every row {Lower, Upper} of f(x)
{ok, Pi} = bartmachine:prediction_intervals(Model, Xte, #{conf_level => 0.95}),     % for every row {Lower, Upper} of a new y
true = lists:all(fun({{L1, U1}, {L2, U2}}) -> L2 =< L1 andalso U1 =< U2 end, lists:zip(Ci, Pi)),
{ok, #{rmse := TestRmse}} = bartmachine:regression_errors(Yte, Yhat),
io:format("test RMSE ~.3f~n", [TestRmse]).
```

## 2. Classification

```erlang
Labels = [case V + 0.2 * rand:normal() > 0.5 of true -> high; false -> low end || V <- X1],
{ok, Classifier} = bartmachine:fit(Xtr, lists:sublist(Labels, 150), #{target => high, seed => 1}),   % predict/2 gives the probability of the target
{ok, P} = bartmachine:predict(Classifier, Xte),
{ok, Classes} = bartmachine:predict_classes(Classifier, Xte, #{prob_rule => 0.5}),
true = lists:all(fun(V) -> V >= 0 andalso V =< 1 end, P) andalso lists:usort(Classes) -- [high, low] =:= [],
%% more than two classes: a multiclass model
Three = [if V < 1 / 3 -> low; V < 2 / 3 -> mid; true -> high end || V <- X1],
{ok, Multi} = bartmachine:fit(Xtr, lists:sublist(Three, 150), #{seed => 1, num_trees => 20}),
{ok, #{mean := Probabilities}} = bartmachine:class_probabilities(Multi, Xte, #{}),
true = lists:all(fun(Row) -> abs(lists:sum(Row) - 1) < 1.0e-9 end, Probabilities),
{ok, #{features := MultiFeatures, mean := MultiShares}} = bartmachine:var_importance(Multi),    % by_forest: by forest (class) and feature
{ok, ByClass} = bartmachine:partial_dependence(Multi, Xtr, x1, [0.2, 0.5, 0.8]),                % [{Class, for every value the draws}]
{ok, _} = bartmachine:plot_partial_dependence([0.2, 0.5, 0.8], ByClass, x1, #{}),
{ok, #{p_value := OfX1}} = bartmachine:permutation_test(Xtr, lists:sublist(Three, 150),         % the fits are Brier scores
                                                        #{seed => 1, num_trees => 20, columns => [x1], num_permutations => 9}),
true = length(MultiFeatures) =:= length(MultiShares) andalso length(ByClass) =:= 3 andalso OfX1 =< 1.
```

## 3. Tuning by cross-validation

```erlang
{ok, #{points := Points, rmse := CvRmse, best := Best}} =
    bartmachine:cross_validate(Xtr, Ytr, #{grid => #{num_trees => [20, 50], k => [2, 3]}, folds => 5, seed => 1}),
io:format("RMSE ~p, best ~p~n", [CvRmse, lists:nth(Best, Points)]).                 % R's k_fold_cv errors, one per point of the grid
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```erlang
{ok, #{model := Tuned, cv_stats := #{num_trees := [BestTrees | _]} = Stats}} =
    bartmachine:fit_cv(Xtr, Ytr, #{num_trees_cvs => [20, 50], k_cvs => [2, 3], nu_q_cvs => [{3, 0.9}], num_folds => 3, seed => 1}),
io:format("~p~n", [Stats]),                                                         % a map of columns: the settings tried, best first
{ok, #{num_trees := TunedTrees}} = bartmachine:info(Tuned),                         % a model of all rows, like any other
true = TunedTrees == BestTrees,
{ok, #{cv_trials := #{oos_error := TrialErrors}}} =
    bartmachine:fit_cv(Xtr, Ytr, #{num_trees_cvs => [20, 50], k_cvs => [2, 5], num_folds => 3, search => random, search_budget => 4, seed => 1}),
io:format("~p~n", [TrialErrors]).                                                   % also search => halving and bayesopt
```

## 4. Which predictors matter

```erlang
{ok, Importance} = bartmachine:replicate_inclusion(Xtr, Ytr, #{num_replicates => 5, seed => 1}),    % R's investigate_var_importance
io:format("~p~n", [lists:zip(maps:get(features, Importance), maps:get(mean, Importance))]),
{ok, #{local := Selected}} = bartmachine:select_variables(Xtr, Ytr, #{num_replicates => 5, num_permutations => 20, seed => 1}),
io:format("selected (local rule): ~p~n", [Selected]),
{ok, #{p_value := PValue}} = bartmachine:permutation_test(Xtr, Ytr, #{columns => [x3], num_permutations => 20, seed => 1}),   % R's cov_importance_test
io:format("p-value for x3: ~p~n", [PValue]).
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```erlang
{ok, #{best_method := Rule, important_vars_cv := Important}} =                      % R's var_selection_by_permute_cv
    bartmachine:select_variables_cv(Xtr, Ytr, #{num_folds => 3, num_replicates => 2, num_permutations => 20, seed => 1}),
io:format("~p: ~p~n", [Rule, Important]),
{ok, ByTrees} = bartmachine:inclusion_proportions(Model, #{count_trees => true}),
{ok, SplitProbabilities} = bartmachine:split_probabilities(Model),
io:format("~p~n~p~n", [ByTrees, SplitProbabilities]).
```

## 5. Convergence

```erlang
{ok, Chains} = bartmachine:fit(Xtr, Ytr, #{seed => 1, num_chains => 4}),
{ok, #{rhat := Rhat}} = bartmachine:convergence(Chains),                            % also ess_bulk and ess_tail
Rhat > 1.05 andalso io:format("not converged: raise num_burn_in and num_samples~n"),
{ok, Diagnostics} = bartmachine:convergence_diagnostics(Chains, Xtr),               % of a model of three or more classes too
bartmachine:print_convergence_diagnostics(Diagnostics),                             % R's text
{ok, Glance} = bartmachine:glance(Chains),                                             % size, fit and convergence; summary_values/1: R's summary() list
{ok, #{tests := Constant}} = bartmachine:check_assumption_homoskedasticity(Chains, Xtr, #{num_permutations => 19, seed => 1}),     % small p_value: heteroskedastic
InTime = lists:seq(1, maps:get(nobs, Glance)),                                         % rows in time; also groups and coordinates
{ok, #{tests := Along}} = bartmachine:check_assumption_independence(Chains, #{order => InTime, tests => [ljung_box, durbin_watson]}),
{ok, #{tests := Normal}} = bartmachine:check_assumption_error_normality(Chains),
io:format("~p~n~p~n", [Glance, Constant ++ Along ++ Normal]).
```

## 6. Partial dependence

```erlang
{ok, Dependence} = bartmachine:partial_dependence(Model, Xtr, x1, [0.1, 0.3, 0.5, 0.7, 0.9]),       % for every value the posterior draws
Bands = [begin S = lists:sort(Draws), {lists:nth(25, S), bartmachine:mean(Draws), lists:nth(975, S)} end || Draws <- Dependence],
5 = length(Bands).
```

## 7. R's messages and warnings

```erlang
{ok, _} = bartmachine:fit(Xtr, Ytr, #{seed => 1, num_trees => 10, verbose => true}),                % prints what R prints before the sampler starts
Unseen = lists:keyreplace(g, 1, Xte, {g, lists:duplicate(50, d)}),                  % a level that the training data did not have
{ok, _} = bartmachine:predict(Model, Unseen, #{verbose => true}).                   % a warning of logger names g_d
```

## 8. Saving and loading (the file R and every other language reads)

```erlang
Path = filename:join(os:getenv("TMPDIR", "/tmp"), "bartmachine_recipe.bart"),
ok = bartmachine:save(Model, Path),                                                 % in R: bart_machine_load(path)
{ok, Loaded} = bartmachine:load(Path),
{ok, Yhat} = bartmachine:predict(Loaded, Xte),
ok = file:delete(Path).
```

## 9. Causal effects of a binary treatment

```erlang
Z = [case rand:uniform() < 1 / (1 + math:exp(-3 * (V - 0.5))) of true -> 1; false -> 0 end || V <- X1],      % more likely when x1 is large
Observed = [A + T * (1 + 2 * B) || {A, T, B} <- lists:zip3(Y, Z, X2)],              % effect 1 + 2 x2, average 2
{ok, Causal} = bartmachine:fit_causal(X, Z, Observed, #{seed => 1, num_trees => 50}),
{ok, #{estimates := [Ate, _Att, _Atc]}} = bartmachine:wrapper_summary(Causal),      % each [Mean, Sd, Lower, Upper]
io:format("ATE ~p~n", [Ate]),
{ok, #{cate_mean := Effects}} = bartmachine:causal_effects(Causal, Xte, #{}),
50 = length(Effects).
```

## 10. Survival, competing risks and recurrent events

```erlang
Time = [ceil(-math:log(1 - rand:uniform()) / math:exp(-2 + V) * 10) + 1 || V <- X1],
Censor = [4 + rand:uniform(55) || _ <- X1],
ObservedTime = [min(T, C) || {T, C} <- lists:zip(Time, Censor)],
Event = [case T =< C of true -> 1; false -> 0 end || {T, C} <- lists:zip(Time, Censor)],
{ok, Survival} = bartmachine:fit_survival(X, ObservedTime, Event, #{num_time_points => 15, seed => 1, num_trees => 50}),
{ok, #{survival_mean := Curves, rmst_mean := _}} = bartmachine:event_curves(Survival, Rows(X, 151, 3), #{}),    % a row per time, a column per row
3 = length(hd(Curves)),
{ok, #{mean := _}} = bartmachine:hazard_ratio(Survival, Rows(X, 151, 25), Rows(X, 176, 25), #{}),
Cause = [E * (case V > 0.5 of true -> 1; false -> 2 end) || {E, V} <- lists:zip(Event, X2)],
{ok, _Risks} = bartmachine:fit_competing_risks(X, ObservedTime, Cause, #{num_time_points => 15, seed => 1, num_trees => 50}),
EndTime = [9 + rand:uniform(20) || _ <- X1],
EventTimes = [[T || T <- lists:seq(1, E), rand:uniform() < 0.05 + 0.2 * V] || {E, V} <- lists:zip(EndTime, X1)],
{ok, Recurrent} = bartmachine:fit_recurrent(X, EventTimes, EndTime, #{seed => 1, num_trees => 50}),
{ok, #{expected_mean := Expected}} =                                                % new rows need their histories
    bartmachine:recurrent_events(Recurrent, Xte, lists:nthtail(150, EventTimes), lists:nthtail(150, EndTime), #{}),
50 = length(Expected).
```

## 11. Zeros and positive values: hurdle models

```erlang
Amount = [case rand:uniform() < 1 / (1 + math:exp(-2 * (2 * A - 1))) of true -> math:exp(1 + B + 0.5 * rand:normal()); false -> 0.0 end
          || {A, B} <- lists:zip(X1, X2)],
{ok, Hurdle} = bartmachine:fit_hurdle(Xtr, lists:sublist(Amount, 150), #{seed => 1, num_trees => 50}),
{ok, #{mean := _, prob_zero := Zero}} = bartmachine:hurdle_predictions(Hurdle, Xte, #{}),        % E(y | x) with intervals, prob_zero, the positive mean
true = lists:all(fun(V) -> V >= 0 andalso V =< 1 end, Zero).
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

```erlang
{ok, Grouped} = bartmachine:fit_extended(Xtr, Ytr, #{linear_covariates => [x2], random_intercepts => g, seed => 1, num_trees => 50}),
{ok, #{beta := Beta, random_intercepts := _, tau_sq := _}} = bartmachine:linear_part(Grouped),
io:format("coefficient of x2: ~.2f~n", [bartmachine:mean(lists:append(Beta))]),
{ok, #{lower := Lower, prediction_lower := PredictionLower, sd_mean := _}} = bartmachine:extended_predictions(Grouped, Xte, #{}),
true = lists:all(fun({A, B}) -> A =< B end, lists:zip(PredictionLower, Lower)),
{ok, Aft} = bartmachine:fit_extended(X, [math:log(T) || T <- ObservedTime],         % an accelerated failure time model
                                     #{censored => [E =:= 0 || E <- Event], seed => 1, num_trees => 50}),
{ok, #{survival_mean := AftCurves}} = bartmachine:aft_survival(Aft, Xte, [5, 10, 20], #{}),
3 = length(AftCurves),
{ok, Ordered} = bartmachine:fit_ordinal(Xtr, lists:sublist(Three, 150), [low, mid, high], #{seed => 1, num_trees => 50}),   % from the lowest level
{ok, #{class_probs := LevelProbabilities}} = bartmachine:extended_predictions(Ordered, Xte, #{}),
true = lists:all(fun(Row) -> abs(lists:sum(Row) - 1) < 1.0e-9 end, LevelProbabilities).
```

## 13. A Bayesian causal forest

```erlang
{ok, Forest} = bartmachine:fit_bcf(X, Z, Observed,                                  % R's bart_machine_bcf; defaults: 200 and 50 trees, 500
                                   #{seed => 1, num_trees => 50, num_effect_trees => 20, num_burn_in => 250}),
{ok, #{estimates := [ForestAte | _]}} = bartmachine:bcf_summary(Forest),            % rows ATE, ATT, ATC, each [Mean, Sd, Lower, Upper]
io:format("ATE ~p~n", [ForestAte]),
{ok, #{cate_mean := ForestEffects}} = bartmachine:bcf_effects(Forest, Xte, #{}),
50 = length(ForestEffects).
```
