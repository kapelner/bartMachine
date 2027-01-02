# bartMachine recipes in Erlang (the `bartmachine` application, 2.4.0)

The Erlang application runs the engine of R's bartMachine in a NIF: for the same data, options and seed it gives R's numbers bit for bit, and its
model files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names as keys of a map of options,
with `num_threads` instead of `set_bart_machine_num_cores()`. Data are a list of `{Name, Values}` or a map of columns,
and every function returns `{ok, Result}` or `{error, Reason}`. Every block below is run, in order, by `scripts/dev/run test-lang erlang` as the
expressions of the shell (`file:eval/1`); in Elixir the calls are the same, `:bartmachine.bart_machine(x, y, %{seed: 1})`.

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
{ok, Model} = bartmachine:bart_machine(Xtr, Ytr, #{seed => 1, num_threads => 2}),            % defaults: 50 trees, 250 burn-in, 1000 samples
bartmachine:print(Model),                                                           % R's print(), line for line
{ok, Yhat} = bartmachine:predict(Model, Xte),
{ok, Ci} = bartmachine:calc_credible_intervals(Model, Xte, #{conf_level => 0.95}),       % for every row {Lower, Upper} of f(x)
{ok, Pi} = bartmachine:calc_prediction_intervals(Model, Xte, #{conf_level => 0.95}),     % for every row {Lower, Upper} of a new y
true = lists:all(fun({{L1, U1}, {L2, U2}}) -> L2 =< L1 andalso U1 =< U2 end, lists:zip(Ci, Pi)),
{ok, #{rmse := TestRmse}} = bartmachine:regression_errors(Yte, Yhat),
io:format("test RMSE ~.3f~n", [TestRmse]).
```

## 2. Classification

```erlang
Labels = [case V + 0.2 * rand:normal() > 0.5 of true -> high; false -> low end || V <- X1],
{ok, Classifier} = bartmachine:bart_machine(Xtr, lists:sublist(Labels, 150), #{target => high, seed => 1}),   % predict/2 gives the probability of the target
{ok, P} = bartmachine:predict(Classifier, Xte),
{ok, Classes} = bartmachine:predict_class(Classifier, Xte, #{prob_rule_class => 0.5}),
true = lists:all(fun(V) -> V >= 0 andalso V =< 1 end, P) andalso lists:usort(Classes) -- [high, low] =:= [],
%% more than two classes: a multiclass model; its multiclass method logit is multinomial logistic regression
Three = [if V < 1 / 3 -> low; V < 2 / 3 -> mid; true -> high end || V <- X1],
{ok, Multi} = bartmachine:bart_machine(Xtr, lists:sublist(Three, 150), #{seed => 1, num_trees => 20}),
{ok, Probabilities} = bartmachine:predict(Multi, Xte),                              % for every row a probability per class
true = lists:all(fun(Row) -> abs(lists:sum(Row) - 1) < 1.0e-9 end, Probabilities),
{ok, #{features := MultiFeatures, mean := MultiShares}} = bartmachine:investigate_var_importance(Multi),    % by_forest: by forest (class) and feature
{ok, #{averages := ByClass, figure := _Panels}} = bartmachine:pd_plot(Multi, Xtr, x1, [0.2, 0.5, 0.8]),                % [{Class, for every value the draws}]
{ok, #{p_value := OfX1}} = bartmachine:cov_importance_test(Xtr, lists:sublist(Three, 150),         % the fits are Brier scores
                                                        #{seed => 1, num_trees => 20, covariates => [x1], num_permutations => 9}),
true = length(MultiFeatures) =:= length(MultiShares) andalso length(ByClass) =:= 3 andalso OfX1 =< 1.
```

## 3. Tuning by cross-validation

```erlang
{ok, #{points := Points, rmse := CvRmse, best := Best}} =
    bartmachine:k_fold_cv(Xtr, Ytr, #{grid => #{num_trees => [20, 50], k => [2, 3]}, k_folds => 5, seed => 1}),
io:format("RMSE ~p, best ~p~n", [CvRmse, lists:nth(Best, Points)]).                 % R's k_fold_cv errors, one per point of the grid
```

R's `bartMachineCV()` also builds the model with the best setting, and can search between the values instead of trying them all:

```erlang
{ok, #{model := Tuned, cv_stats := #{num_trees := [BestTrees | _]} = Stats}} =
    bartmachine:bart_machine_cv(Xtr, Ytr, #{num_trees_cvs => [20, 50], k_cvs => [2, 3], nu_q_cvs => [{3, 0.9}], k_folds => 3, seed => 1}),
io:format("~p~n", [Stats]),                                                         % a map of columns: the settings tried, best first
{ok, #{num_trees := TunedTrees}} = bartmachine:info(Tuned),                         % a model of all rows, like any other
true = TunedTrees == BestTrees,
{ok, #{cv_trials := #{oos_error := TrialErrors}}} =
    bartmachine:bart_machine_cv(Xtr, Ytr, #{num_trees_cvs => [20, 50], k_cvs => [2, 5], k_folds => 3, search => random, search_budget => 4, seed => 1}),
io:format("~p~n", [TrialErrors]),                                                   % also search => halving and bayesopt
% choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
{ok, #{cv_stats := DensityStats}} = bartmachine:bart_machine_cv(Xtr, Ytr, #{num_trees_cvs => [20], k_cvs => [2], nu_q_cvs => [{3, 0.9}],
    sample_k_cvs => [false, true], heteroskedastic_cvs => [false, true], loss_function => log_density, k_folds => 3, seed => 1}),
io:format("~p~n", [DensityStats]).                                                  % for prediction intervals: its RMSE can be worse
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigate_var_importance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`var_selection_by_permute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `cov_importance_test`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```erlang
{ok, Importance} = bartmachine:investigate_var_importance(Xtr, Ytr, #{num_replicates => 5, seed => 1}),    % R's investigate_var_importance
io:format("~p~n", [lists:zip(maps:get(features, Importance), maps:get(mean, Importance))]),
{ok, #{local := Selected}} = bartmachine:var_selection_by_permute(Xtr, Ytr, #{num_replicates => 5, num_permutations => 20, seed => 1}),
io:format("selected (local rule): ~p~n", [Selected]),
{ok, #{p_value := PValue}} = bartmachine:cov_importance_test(Xtr, Ytr, #{covariates => [x3], num_permutations => 20, seed => 1}),   % R's cov_importance_test
io:format("p-value for x3: ~p~n", [PValue]).
```

Which of the three rules to trust, by cross-validation; the share of trees (not splits) that use a feature; the sparse prior's split probabilities:

```erlang
{ok, #{best_method := Rule, important_vars_cv := Important}} =                      % R's var_selection_by_permute_cv
    bartmachine:var_selection_by_permute_cv(Xtr, Ytr, #{k_folds => 3, num_replicates => 2, num_permutations => 20, seed => 1}),
io:format("~p: ~p~n", [Rule, Important]),
{ok, ByTrees} = bartmachine:get_var_props_over_chain(Model, #{type => trees}),
{ok, SplitProbabilities} = bartmachine:split_probabilities(Model),
io:format("~p~n~p~n", [ByTrees, SplitProbabilities]).
```

## 5. Convergence

```erlang
{ok, Chains} = bartmachine:bart_machine(Xtr, Ytr, #{seed => 1, num_chains => 4}),
{ok, Summary} = bartmachine:summary(Chains, #{new_data => Xte, new_y => Yte}),        % R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
io:put_chars(Summary),
{ok, Diagnostics} = bartmachine:bart_machine_convergence_diagnostics(Chains, Xtr),               % of a model of three or more classes too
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
{ok, #{averages := Dependence, figure := _Curve}} = bartmachine:pd_plot(Model, Xtr, x1, [0.1, 0.3, 0.5, 0.7, 0.9]),       % for every value the posterior draws
Bands = [begin S = lists:sort(Draws), {lists:nth(25, S), bartmachine:mean(Draws), lists:nth(975, S)} end || Draws <- Dependence],
5 = length(Bands).
```

## 7. R's messages and warnings

```erlang
{ok, _} = bartmachine:bart_machine(Xtr, Ytr, #{seed => 1, num_trees => 10, verbose => true}),                % prints what R prints before the sampler starts
Unseen = lists:keyreplace(g, 1, Xte, {g, lists:duplicate(50, d)}),                  % a level that the training data did not have
{ok, _} = bartmachine:predict(Model, Unseen, #{verbose => true}).                   % a warning of logger names g_d
```

## 8. Saving and loading (the file R and every other language reads)

```erlang
Path = filename:join(os:getenv("TMPDIR", "/tmp"), "bartmachine_recipe.bart"),
ok = bartmachine:bart_machine_save(Model, Path),                                                 % in R: bart_machine_load(path)
{ok, Loaded} = bartmachine:bart_machine_load(Path),
{ok, Yhat} = bartmachine:predict(Loaded, Xte),
ok = file:delete(Path).
```

## 9. Causal effects of a binary treatment

```erlang
Z = [case rand:uniform() < 1 / (1 + math:exp(-3 * (V - 0.5))) of true -> 1; false -> 0 end || V <- X1],      % more likely when x1 is large
Observed = [A + T * (1 + 2 * B) || {A, T, B} <- lists:zip3(Y, Z, X2)],              % effect 1 + 2 x2, average 2
{ok, Causal} = bartmachine:bart_machine_causal(X, Z, Observed, #{seed => 1, num_trees => 50}),
{ok, #{estimates := [Ate, _Att, _Atc]}} = bartmachine:summary_values(Causal),      % each [Mean, Sd, Lower, Upper]
io:format("ATE ~p~n", [Ate]),
{ok, #{cate_mean := Effects}} = bartmachine:predict(Causal, Xte, #{}),
50 = length(Effects),
% many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
{ok, Sparser} = bartmachine:bart_machine_causal(X, Z, Observed, #{sparse_covariates_only => true, seed => 1, num_trees => 50}),
{ok, #{estimates := SparserEstimates}} = bartmachine:summary_values(Sparser),
io:format("~p~n", [SparserEstimates]).
```

## 10. Survival, competing risks and recurrent events

```erlang
Time = [ceil(-math:log(1 - rand:uniform()) / math:exp(-2 + V) * 10) + 1 || V <- X1],
Censor = [4 + rand:uniform(55) || _ <- X1],
ObservedTime = [min(T, C) || {T, C} <- lists:zip(Time, Censor)],
Event = [case T =< C of true -> 1; false -> 0 end || {T, C} <- lists:zip(Time, Censor)],
{ok, Survival} = bartmachine:bart_machine_survival(X, ObservedTime, Event, #{num_time_points => 15, seed => 1, num_trees => 50}),
{ok, #{survival_mean := Curves, rmst_mean := _}} = bartmachine:predict(Survival, Rows(X, 151, 3), #{}),    % a row per time, a column per row
3 = length(hd(Curves)),
{ok, #{mean := _}} = bartmachine:bart_machine_hazard_ratio(Survival, Rows(X, 151, 25), Rows(X, 176, 25), #{}),
Cause = [E * (case V > 0.5 of true -> 1; false -> 2 end) || {E, V} <- lists:zip(Event, X2)],
{ok, _Risks} = bartmachine:bart_machine_competing_risks(X, ObservedTime, Cause, #{num_time_points => 15, seed => 1, num_trees => 50}),
EndTime = [9 + rand:uniform(20) || _ <- X1],
EventTimes = [[T || T <- lists:seq(1, E), rand:uniform() < 0.05 + 0.2 * V] || {E, V} <- lists:zip(EndTime, X1)],
{ok, Recurrent} = bartmachine:bart_machine_recurrent(X, EventTimes, EndTime, #{seed => 1, num_trees => 50}),
{ok, #{expected_mean := Expected}} =                                                % new rows need their histories
    bartmachine:predict(Recurrent, Xte, lists:nthtail(150, EventTimes), lists:nthtail(150, EndTime), #{}),
50 = length(Expected).
```

## 11. Zeros and positive values: hurdle models

```erlang
Amount = [case rand:uniform() < 1 / (1 + math:exp(-2 * (2 * A - 1))) of true -> math:exp(1 + B + 0.5 * rand:normal()); false -> 0.0 end
          || {A, B} <- lists:zip(X1, X2)],
{ok, Hurdle} = bartmachine:bart_machine_hurdle(Xtr, lists:sublist(Amount, 150), #{seed => 1, num_trees => 50}),
{ok, #{mean := _, prob_zero := Zero}} = bartmachine:predict(Hurdle, Xte, #{}),        % E(y | x) with intervals, prob_zero, the positive mean
true = lists:all(fun(V) -> V >= 0 andalso V =< 1 end, Zero).
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

R's `linear_covariates`, `random_intercepts`, `censored` / `y_upper` and `heteroskedastic` of `bartMachine()`, which can be combined, and its ordered factors:

`pd_plot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interaction_investigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedastic_cvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```erlang
{ok, Grouped} = bartmachine:bart_machine_extended(Xtr, Ytr, #{linear_covariates => [x2], random_intercepts => g, seed => 1, num_trees => 50}),
{ok, #{beta := Beta, random_intercepts := _, tau_sq := _}} = bartmachine:get_linear_part(Grouped),
io:format("coefficient of x2: ~.2f~n", [bartmachine:mean(lists:append(Beta))]),
{ok, #{lower := Lower, prediction_lower := PredictionLower, sd_mean := _}} = bartmachine:predict(Grouped, Xte, #{}),
true = lists:all(fun({A, B}) -> A =< B end, lists:zip(PredictionLower, Lower)),
{ok, Aft} = bartmachine:bart_machine_extended(X, [math:log(T) || T <- ObservedTime],         % an accelerated failure time model; y_upper for intervals
                                     #{censored => [E =:= 0 || E <- Event], seed => 1, num_trees => 50}),
{ok, #{survival_mean := AftCurves}} = bartmachine:bart_machine_aft_survival(Aft, Xte, [5, 10, 20], #{}),
3 = length(AftCurves),
{ok, Noisy} = bartmachine:bart_machine_extended(Xtr, Ytr, #{heteroskedastic => true, seed => 1, num_trees => 50}),   % variance_prior_sd => 0.75 (default 1.5): varies less
{ok, [NoiseDraws | _]} = bartmachine:bart_machine_get_sd_posterior(Noisy, Xte),      % for every row the draws of the noise's standard deviation
io:format("noise at the first row ~.2f~n", [bartmachine:mean(NoiseDraws)]),
{ok, Free} = bartmachine:bart_machine(Xtr, Ytr, #{nonparametric_errors => true, seed => 1, num_trees => 50}),    % errors of any distribution, the same at every x
{ok, #{density := ErrorDensity}} = bartmachine:get_error_density(Free),                % at grid; the prediction intervals are of the same mixture
201 = length(ErrorDensity),
{ok, Ordered} = bartmachine:bart_machine_ordinal(Xtr, lists:sublist(Three, 150), [low, mid, high], #{seed => 1, num_trees => 50}),   % from the lowest level
{ok, #{class_probs := LevelProbabilities}} = bartmachine:predict(Ordered, Xte, #{}),
true = lists:all(fun(Row) -> abs(lists:sum(Row) - 1) < 1.0e-9 end, LevelProbabilities),
{ok, Q90} = bartmachine:bart_machine(Xtr, Ytr, #{quantile => 0.9, seed => 1, num_trees => 50}),      % the 0.9 quantile of y instead of its mean; k is 5 by default here
{ok, #{check_loss := CheckLoss}} = bartmachine:bart_predict_for_test_data(Q90, Xte, Yte),            % instead of rmse; no prediction intervals:
% models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
true = CheckLoss > 0.
```

## 13. A Bayesian causal forest

```erlang
{ok, Forest} = bartmachine:bart_machine_bcf(X, Z, Observed,                                  % R's bart_machine_bcf; defaults: 200 and 50 trees, 500
                                   #{seed => 1, num_trees => 50, num_effect_trees => 20, num_burn_in => 250}),
{ok, #{estimates := [ForestAte | _]}} = bartmachine:summary_values(Forest),            % rows ATE, ATT, ATC, each [Mean, Sd, Lower, Upper]
io:format("ATE ~p~n", [ForestAte]),
{ok, #{cate_mean := ForestEffects}} = bartmachine:bcf_effects(Forest, Xte, #{}),
50 = length(ForestEffects).
```

## 14. Counts: Poisson and negative binomial models

```erlang
Years = [1 + 3 * rand:uniform() || _ <- lists:seq(1, 150)],                           % the exposure: the time, or the population, of a count
Claims = [math:floor(T * math:exp(A + B) + rand:uniform()) || {T, A, B} <- lists:zip3(Years, lists:sublist(X1, 150), lists:sublist(X2, 150))],
{ok, Counts} = bartmachine:bart_machine_count(Xtr, Claims, #{seed => 1, num_trees => 50, family => negative_binomial, exposure => Years}),
{ok, #{mean := MeanCounts, pi_upper := Most}} = bartmachine:predict(Counts, Xte, #{exposure => 10}),   % of a new count over 10 years
true = lists:all(fun({M, U}) -> M =< U end, lists:zip(MeanCounts, Most)).
```

## 15. Checking a model before its numbers are reported

A passed `check_calibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic => true`, recipe 12).

```erlang
OfNew = #{new_data => Xte, new_y => Yte, seed => 1},                                   % without new data: cross-validation
{ok, Calibration} = bartmachine:check_calibration(Model, Xtr, OfNew),
bartmachine:print(Calibration),                                                        % R's text; small p-values: the prediction intervals are wrong
{ok, #{table := #{log_density := [_]}}} = bartmachine:log_predictive_density(Model, Xtr, OfNew),    % to compare models: larger is better
Statistics = [mean, {largest, fun lists:max/1}],                                       % R's, and a function of your own
{ok, Simulated} = bartmachine:check_posterior_predictive(Model, Xtr, #{statistics => Statistics, num_draws => 200, seed => 1}),
{ok, Regions} = bartmachine:check_systematic_error_regions(Model, Xtr, OfNew),
#{pit := Pit} = Calibration,
#{errors := RegionErrors} = Regions,
LowestFirst = lists:sort(lists:zip3([A - B || {A, B} <- lists:zip(Yte, RegionErrors)], Pit, lists:seq(1, 50))),         % by the prediction
[begin                                                                                 % the share of y inside its 90% interval, by quarter of the prediction, from the lowest
     Quarter = lists:sublist(LowestFirst, From, 13),
     io:format("~.2f ", [length([P || {_, P, _} <- Quarter, abs(P - 0.5) =< 0.45]) / length(Quarter)])
 end || From <- [1, 14, 27, 40]],
{ok, #{table := #{flagged := Unlike}}} = bartmachine:check_extrapolation(Model, Xtr, Xte),    % rows unlike the training data
io:format("~ts~n~ts~n~p~n", [maps:get(text, Simulated), maps:get(text, Regions), Unlike]),
{ok, OfSurvival} = bartmachine:check_survival_predictions(Survival, X, #{new_data => X, new_time => ObservedTime, new_event => Event}),    % better: other data
{ok, OfEffects} = bartmachine:check_causal_assumptions(Causal, X, #{propensity => model}),
bartmachine:print(OfSurvival), bartmachine:print(OfEffects),                           % overlap, balance, sensitivity to an unobserved confounder
{ok, _} = bartmachine:figure_png(maps:get(balance, maps:get(figures, OfEffects)), #{}).
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `wait => false` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bart_machine_stop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bart_machine_wait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.

```erlang
{ok, Build} = bartmachine:bart_machine(Xtr, Ytr, #{num_samples => 1000000, num_chains => 2, seed => 1, num_threads => 2, wait => false}),
Until = fun Loop(Wanted) ->                                                              % without the convergence, which takes longer
            {ok, #{num_samples_completed := Done}} = bartmachine:bart_machine_progress(Build, #{convergence => false}),
            Done >= Wanted orelse begin timer:sleep(10), Loop(Wanted) end                % or other work
        end,
Until(1000),
bartmachine:print(Build),                                                                % how far it is, as text
{ok, #{progress := Share, sampling_error := OfMean}} = bartmachine:bart_machine_progress(Build),    % also time_remaining_estimate (minutes), convergence, done
io:format("~p ~p~n", [Share, OfMean]),
ok = bartmachine:bart_machine_stop(Build),                                               % enough; leave it out for all draws
{ok, Early} = bartmachine:bart_machine_wait(Build),                                      % waits for the end, and gives the model
{ok, #{num_samples := Kept}} = bartmachine:info(Early),
{ok, EarlyYhat} = bartmachine:predict(Early, Xte),
true = Kept > 0 andalso Kept < 1000000 andalso length(EarlyYhat) =:= 50.
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `use_missing_data` a missing value is an error, but in
`bart_machine_bcf`, which has no such option and predicts missing covariates from the others by default.
`missing_indicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```erlang
Holed = [case rand:uniform() < 0.2 of true -> undefined; false -> V end || V <- X1],  % undefined, nil, null and nan are missing, also in a factor
HoledX = [{x1, Holed}, {x2, X2}, {g, G}],
{ok, OfMissing} = bartmachine:bart_machine(Rows(HoledX, 1, 150), Ytr, #{use_missing_data => true, missing_indicators => true, seed => 1, num_trees => 50}),
{ok, MissingFeatures} = bartmachine:feature_names(OfMissing),
io:format("~p~n", [MissingFeatures]),                                               % M_x1 is the indicator
{ok, MissingYhat} = bartmachine:predict(OfMissing, Rows(HoledX, 151, 50)),          % new data may have missing values too
true = lists:all(fun is_float/1, MissingYhat).
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `response_transform => log` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```erlang
Price = [math:exp(1 + 2 * A + B + 0.3 * rand:normal()) || {A, B} <- lists:zip(X1, X2)],
{ok, OfLog} = bartmachine:bart_machine(Xtr, lists:sublist(Price, 150), #{response_transform => log, seed => 1, num_trees => 50}),
{ok, #{mean := PriceMean, prediction_lower := PriceLower}} = bartmachine:predict(OfLog, Xte, #{}),   % the mean of price, not of its logarithm; also lower, upper, ...
true = lists:min(PriceMean) > 0 andalso lists:min(PriceLower) > 0,
[begin                                                                              % both errors are on the scale of price
     {ok, #{rmse := PriceRmse}} = bartmachine:k_fold_cv(X, Price, #{response_transform => Transform, k_folds => 3, seed => 1, num_trees => 50}),
     io:format("~p ~p~n", [Transform, PriceRmse])
 end || Transform <- [log, none]],
{ok, #{y_hat := PriceMedian}} = bartmachine:predict(OfLog, Xte, #{summarize_posterior_via => median}),
true = lists:min(PriceMedian) > 0.
% with heteroskedastic => true as well always take the median of the draws, also in k_fold_cv and bart_predict_for_test_data: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```erlang
{ok, #{features := PairFeatures, mean := PairMeans}} = bartmachine:interaction_investigator(Xtr, Ytr, #{num_replicates => 3, seed => 1}),
PairCounts = [{V, A, B} || {A, Row} <- lists:zip(PairFeatures, PairMeans), {B, V} <- lists:zip(PairFeatures, Row), is_number(V)],   % the upper triangle; the rest is nan
io:format("~p~n", [lists:sublist(lists:reverse(lists:sort(PairCounts)), 3)]),       % the pairs that are split on together most often. Counts, no test
% x1 and x2 may interact, the others only add up; a group per column gives an additive model
{ok, Constrained} = bartmachine:bart_machine(Xtr, Ytr, #{interaction_constraints => [[x1, x2], [x3], [g]], seed => 1, num_trees => 50}),
% prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
% default the data change them (sparse => true); sparse => false keeps them as they are
{ok, Weighted} = bartmachine:bart_machine(Xtr, Ytr, #{cov_prior_vec => [3, 3, 1, 1], sparse => false, seed => 1, num_trees => 50}),
[begin
     {ok, #{rmse := PriorRmse}} = bartmachine:bart_predict_for_test_data(M, Xte, Yte),
     io:format("test RMSE ~p~n", [PriorRmse])
 end || M <- [Constrained, Weighted]],
{ok, #{p_value := LinearP}} = bartmachine:linearity_test(Xtr, Ytr, #{num_permutations => 20, seed => 1}),
io:format("~p~n", [LinearP]),                                                       % small: y depends on x in a way that a linear model misses. Large: a linear model may do
true = LinearP > 0 andalso LinearP =< 1.
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```erlang
{ok, [Draws1, Draws2 | _] = AllDraws} = bartmachine:bart_machine_get_posterior(Model, Xte),      % for every row the draws of f(x)
Differences = lists:sort([A - B || {A, B} <- lists:zip(Draws1, Draws2)]),
DrawCount = length(Differences),
io:format("~p ~p~n", [lists:nth(ceil(P * DrawCount), Differences) || P <- [0.025, 0.975]]),      % a credible interval of f(row 1) - f(row 2)
io:format("~p~n", [length([D || D <- Differences, D > 0]) / DrawCount]),            % the posterior probability that f(row 1) is the larger
{ok, Several} = bartmachine:bart_machine_arr(Xtr, Ytr, 3, #{seed => 1, num_trees => 50}),        % 3 models of the same data: predictions that depend less on the seed
{ok, Averaged} = bartmachine:predict_bart_machine_arr(Several, Xte),                % for intervals use num_chains => 4 instead: more draws of one model
{ok, [OfFirst | _] = RowWeights} = bartmachine:get_projection_weights(Model, Xtr, Rows(X, 151, 3)),    % for every new row how much each training row counts
io:format("~p~n", [lists:sublist(lists:reverse(lists:sort(lists:zip(OfFirst, lists:seq(1, 150)))), 5)]),   % {weight, training row} that the first leans on most
{50, 50, 3, 150} = {length(AllDraws), length(Averaged), length(RowWeights), length(OfFirst)}.
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```erlang
ok = bartmachine:set_bart_machine_gpu(auto),                                        % or nvidia, amd, intel, apple; for all models of the node
io:format("~p~n", [bartmachine:bart_machine_gpu_devices()]),                        % the GPUs found: empty without the library
{ok, YhatGpu} = bartmachine:predict(Model, Xte),
io:format("~ts~n", [bartmachine:bart_machine_gpu_status()]),                        % the GPU that the last prediction used, or CPU and why: no library, no GPU, too few rows ...
ok = bartmachine:set_bart_machine_gpu(off),                                         % the default
{ok, YhatCpu} = bartmachine:predict(Model, Xte),
true = lists:all(fun({A, B}) -> abs(A - B) < 1.0e-4 end, lists:zip(YhatGpu, YhatCpu)).
```
