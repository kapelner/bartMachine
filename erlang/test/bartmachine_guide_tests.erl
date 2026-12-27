-module(bartmachine_guide_tests).
-include_lib("eunit/include/eunit.hrl").

%% The code and the numbers of guides/guide.md. If one of them changes, change the guide too.

part(I, By) -> X = I * By, X - trunc(X).

data() ->
    Rows = lists:seq(1, 200),
    X1 = [part(I, 0.6180339887) || I <- Rows],
    X2 = [part(I, 0.7548776662) || I <- Rows],
    X3 = [part(I, 0.5698402910) || I <- Rows],
    X4 = [part(I, 0.4142135623) || I <- Rows],
    Region = [lists:nth(I rem 3 + 1, [<<"north">>, <<"south">>, <<"east">>]) || I <- Rows],
    Noise = fun(I) -> 0.6 * (part(I, 0.3247179572) + part(I, 0.2207440846) + part(I, 0.8191725134) - 1.5) end,
    South = fun(I) -> case I rem 3 of 1 -> 2.0; _ -> 0.0 end end,
    Y = [10.0 * part(I, 0.6180339887) * part(I, 0.7548776662) + 20.0 * (part(I, 0.5698402910) - 0.5) * (part(I, 0.5698402910) - 0.5)
         + South(I) + Noise(I) || I <- Rows],
    {[{x1, X1}, {x2, X2}, {x3, X3}, {x4, X4}, {region, Region}], Y}.

new() -> [{x1, [0.5, 0.9]}, {x2, [0.5, 0.9]}, {x3, [0.5, 0.1]}, {x4, [0.5, 0.5]}, {region, [<<"south">>, <<"east">>]}].
options() -> #{num_chains => 4, seed => 1, num_threads => 1}.
f(Digits, V) -> float_to_list(V, [{decimals, Digits}]).
fs(Digits, Vs) -> [f(Digits, V) || V <- Vs].
%% the RMSE of a prediction for the response, as R computes it
rmse(Prediction, Y) -> {ok, #{rmse := R}} = bartmachine:regression_errors(Y, Prediction), R.

guide_test_() ->
    {timeout, 600, fun() ->
        {X, Y} = data(),
        ?assertEqual(["6.6817", "3.9375", "3.4946"], fs(4, lists:sublist(Y, 3))),

        %% a regression
        {ok, Model} = bartmachine:bart_machine(X, Y, options()),
        {ok, #{num_trees := 50, num_samples := 1000, features := Features}} = bartmachine:info(Model),
        ?assertEqual([<<"x1">>, <<"x2">>, <<"x3">>, <<"x4">>, <<"region_east">>, <<"region_north">>, <<"region_south">>], Features),
        {ok, Fitted} = bartmachine:predict(Model, X),
        ?assertEqual("0.161", f(3, rmse(Fitted, Y))),
        {ok, Mean} = bartmachine:predict(Model, new()),
        ?assertEqual(["4.51", "11.25"], fs(2, Mean)),
        {ok, [{CL, CU} | _]} = bartmachine:calc_credible_intervals(Model, new()),
        ?assertEqual(["3.96", "5.10"], fs(2, [CL, CU])),
        {ok, [{PL, PU} | _]} = bartmachine:calc_prediction_intervals(Model, new()),
        ?assertEqual(["3.66", "5.38"], fs(2, [PL, PU])),
        {ok, [Row1, Row2]} = bartmachine:bart_machine_get_posterior(Model, new()),
        ?assertEqual({1000, 0}, {length(Row1), length([ok || {A, B} <- lists:zip(Row1, Row2), A > B])}),
        {ok, SigSqs} = bartmachine:get_sigsqs(Model),
        ?assertEqual("0.32", f(2, math:sqrt(bartmachine:mean(SigSqs)))),
        {ok, #{rhat := RHat, ess_bulk := Bulk, ess_tail := Tail}} = bartmachine:convergence(Model),
        ?assertEqual(["1.080", "33", "424"], [f(3, RHat), f(0, Bulk), f(0, Tail)]),
        {ok, Longer} = bartmachine:bart_machine(X, Y, (options())#{num_burn_in => 3000, thin => 5}),
        {ok, #{rhat := RHat2, ess_bulk := Bulk2, ess_tail := Tail2}} = bartmachine:convergence(Longer),
        ?assertEqual(["1.199", "15", "81"], [f(3, RHat2), f(0, Bulk2), f(0, Tail2)]),
        {ok, Mean2} = bartmachine:predict(Longer, new()),
        ?assertEqual(["4.64", "11.26"], fs(2, Mean2)),
        {ok, #{text := Text, results := #{rhat := RHats, converged := [Converged]}}} =
            bartmachine:bart_machine_convergence_diagnostics(Model, X, #{num_rows => 20, max_rows_shown => 3}),
        ?assertEqual({22, +0.0}, {length(RHats), Converged}),
        [_, _, Sigsq, Leaves, _, RowsRHat, Flagged | _] = binary:split(Text, <<"\n">>, [global]),
        ?assertEqual({<<"  sigsq        R-hat   1.080  ESS bulk      33  ESS tail     424  Geweke max|z|  9.24  <-- R-hat > 1.01  <-- Geweke |z| > 1.96">>,
                      <<"  num_leaves   R-hat   1.242  ESS bulk      13  ESS tail      35  Geweke max|z|  2.27  <-- R-hat > 1.01  <-- Geweke |z| > 1.96">>,
                      <<"    R-hat: median 1.277, max 1.814;  ESS bulk: min 6;  ESS tail: min 13">>,
                      <<"    20 of 20 rows with R-hat > 1.01: 64 (1.814), 11 (1.765), 43 (1.580), ...">>}, {Sigsq, Leaves, RowsRHat, Flagged}),

        %% classification
        Labels = [case V > 6 of true -> <<"high">>; false -> <<"low">> end || V <- Y],
        {ok, Classifier} = bartmachine:bart_machine(X, Labels, (options())#{target => <<"high">>}),
        ?assertEqual({<<"low">>, <<"high">>}, bartmachine:classes(Classifier)),
        {ok, P} = bartmachine:predict(Classifier, new()),
        ?assertEqual(["0.034", "0.999"], fs(3, P)),
        ?assertEqual({ok, [<<"low">>, <<"high">>]}, bartmachine:predict_class(Classifier, new())),
        %% the confusion matrix as R's summary computes it: 1 for the class whose probability the model predicts
        {ok, InSample} = bartmachine:predict(Classifier, X),
        {ok, #{counts := [[Right1, _], [_, Right2]]}} =
            bartmachine:classification_errors([case L of <<"high">> -> 1.0; _ -> 0.0 end || L <- Labels], InSample, 0.5),
        ?assertEqual(199, Right1 + Right2),

        %% missing values
        {_, X3} = lists:keyfind(x3, 1, X),
        Holes = [case I rem 10 of 1 -> nil; _ -> V end || {I, V} <- lists:zip(lists:seq(1, 200), X3)],
        XHoles = lists:keydelete(x4, 1, lists:keyreplace(x3, 1, X, {x3, Holes})),
        ?assertEqual({error, {invalid, <<"the data have missing values: set use_missing_data">>}}, bartmachine:bart_machine(XHoles, Y, options())),
        {ok, Tolerant} = bartmachine:bart_machine(XHoles, Y, (options())#{use_missing_data => true, missing_indicators => true}),
        ?assertEqual({ok, [<<"x1">>, <<"x2">>, <<"x3">>, <<"region_east">>, <<"region_north">>, <<"region_south">>, <<"M_x3">>]},
                     bartmachine:feature_names(Tolerant)),
        {ok, Unknown} = bartmachine:predict(Tolerant, [{x1, [0.5]}, {x2, [0.5]}, {x3, [nil]}, {region, [nil]}]),
        ?assertEqual(["5.01"], fs(2, Unknown)),

        %% which variables matter
        {ok, Shares} = bartmachine:get_var_props_over_chain(Model),
        ?assertEqual(["0.315", "0.297", "0.331", "0.005", "0.011", "0.007", "0.034"], fs(3, [S || {_, S} <- Shares])),
        {ok, [[_, X1X2, _, X1X4 | _] | _]} = bartmachine:interaction_counts(Model),
        ?assertEqual({10408, 97}, {X1X2, X1X4}),
        Small = (options())#{num_trees => 20, num_samples => 200, num_permutations => 19},
        {ok, #{fit := Fit, p_value := P3}} = bartmachine:cov_importance_test(X, Y, Small#{covariates => [x3]}),
        {ok, #{p_value := P4}} = bartmachine:cov_importance_test(X, Y, Small#{covariates => [x4]}),
        ?assertEqual(["0.991", "0.05", "0.70"], [f(3, Fit), f(2, P3), f(2, P4)]),
        {ok, #{permuted_fits := Done, p_value := Stopped}} = bartmachine:cov_importance_test(X, Y, Small#{covariates => [x4], stop_alpha => 0.2}),
        ?assertEqual({6, "0.71"}, {length(Done), f(2, Stopped)}),
        {ok, #{fit := LinearFit, p_value := Linear}} = bartmachine:linearity_test(X, Y, Small),
        ?assertEqual(["0.974", "0.05"], [f(3, LinearFit), f(2, Linear)]),

        %% the trees and their nodes
        {ok, Single} = bartmachine:bart_machine(X, Y, (options())#{num_trees => 20, num_samples => 200, num_chains => 1}),
        {ok, #{is_leaf := IsLeaf, num_records := Records}} = bartmachine:extract_raw_node_data(Single, X, 1),
        ?assertEqual({92, 56, 4000.0}, {length(IsLeaf), length([L || L <- IsLeaf, L == 1]), lists:sum([R || {R, L} <- lists:zip(Records, IsLeaf), L == 1])}),
        {ok, [Weights | _]} = bartmachine:get_projection_weights(Single, X, new()),
        ?assertEqual({200, "1.000000"}, {length(Weights), f(6, lists:sum(Weights))}),
        {ok, #{names := MatrixNames, matrix := Matrix}} = bartmachine:dummify_data(X),
        ?assertEqual({[<<"x1">>, <<"x2">>, <<"x3">>, <<"x4">>, <<"region_east">>, <<"region_north">>, <<"region_south">>], 200},
                     {MatrixNames, length(Matrix)}),
        {ok, #{local := Local, global_max := Max}} =
            bartmachine:var_selection_by_permute(X, Y, (options())#{num_samples => 200, num_replicates => 5, num_permutations => 39}),
        ?assertEqual({[<<"x1">>, <<"x2">>, <<"x3">>], [<<"x1">>, <<"x2">>, <<"x3">>]}, {Local, Max}),

        %% cross-validation
        {ok, #{predictions := Predictions, points := Points, rmse := Rmse, best := 4}} =
            bartmachine:k_fold_cv(X, Y, (options())#{num_samples => 200, grid => #{k => [2, 3], num_trees => [20, 50]}, k_folds => 5}),
        ?assertEqual([#{k => 2, num_trees => 20}, #{k => 2, num_trees => 50}, #{k => 3, num_trees => 20}, #{k => 3, num_trees => 50}], Points),
        ?assertEqual({4, ["0.504", "0.486", "0.526", "0.455"]}, {length(Predictions), [f(3, V) || V <- Rmse]}),
        {ok, #{model := Tuned, cv_stats := #{num_trees := [Trees | _], oos_error := Errors}}} =
            bartmachine:bart_machine_cv(X, Y, (options())#{num_samples => 200, num_trees_cvs => [20, 50], k_cvs => [2, 3], nu_q_cvs => [{3, 0.9}], verbose => true}),
        ?assertEqual(Rmse, [E || E <- Rmse, lists:member(E, Errors)]),  % the same folds and settings: the same errors
        ?assertMatch({ok, #{num_trees := T}} when T == Trees, bartmachine:info(Tuned)),

        %% partial dependence
        {ok, #{averages := Dependence}} = bartmachine:pd_plot(Model, X, x3, [0.1, 0.3, 0.5, 0.7, 0.9]),
        ?assertEqual([["6.32", "5.66", "7.03"], ["4.07", "3.60", "4.43"], ["3.20", "3.00", "3.37"], ["3.87", "3.50", "4.22"], ["6.56", "5.87", "7.12"]],
                     [begin S = lists:sort(Draws), fs(2, [bartmachine:mean(Draws), lists:nth(25, S), lists:nth(975, S)]) end || Draws <- Dependence]),

        %% files and plots
        {ok, Bytes} = bartmachine:to_binary(Model),
        {ok, Loaded} = bartmachine:from_binary(Bytes),
        ?assert(bartmachine:predict(Loaded, X) =:= {ok, Fitted}),
        {ok, Intervals} = bartmachine:calc_credible_intervals(Model, X),
        {ok, Figure} = bartmachine:plot_y_vs_yhat(Y, Fitted, #{intervals => Intervals}),
        {ok, <<137, "PNG", _/binary>>} = bartmachine:figure_png(Figure, #{width => 800, height => 600})
    end}.

%% The code of the sections on the models built on the fits and on three or more classes
models_test_() ->
    {timeout, 600, fun() ->
        {X, Y} = data(),
        New = new(),
        {_, X1} = lists:keyfind(x1, 1, X),
        {_, X2} = lists:keyfind(x2, 1, X),
        {_, X4} = lists:keyfind(x4, 1, X),
        Rows = lists:seq(0, 199),
        Time = [-math:log(1 - part(I + 1, 0.3247179572)) / math:exp(2 * V) + 0.01 || {I, V} <- lists:zip(Rows, X1)],
        Event = [case part(I + 1, 0.2207440846) < 0.8 of true -> 1; false -> 0 end || I <- Rows],
        Spend = [case A < 0.4 of true -> 0.0; false -> math:exp(B + 0.5) end || {A, B} <- lists:zip(X1, X2)],

        Treatment = [case V > 0.5 of true -> 1; false -> 0 end || V <- X4],
        Shifted = [V + 2 * T || {V, T} <- lists:zip(Y, Treatment)],
        Opts = #{num_chains => 2, seed => 1, num_threads => 1},
        {ok, Causal} = bartmachine:bart_machine_causal(X, Treatment, Shifted, Opts),
        {ok, #{estimates := [[Ate, _Sd, Lower, Upper] | _]}} = bartmachine:summary_values(Causal),
        true = abs(Ate - 2) < 0.5 andalso Lower < Ate andalso Ate < Upper,
        {ok, #{cate_mean := [_, _]}} = bartmachine:predict(Causal, New, #{}),

        {ok, Survival} = bartmachine:bart_machine_survival(X, Time, Event, Opts#{num_time_points => 8}),
        {ok, #{times := Times, survival_mean := Curves}} = bartmachine:predict(Survival, New, #{}),
        {8, 2} = {length(Times), length(hd(Curves))},
        {ok, #{mean := Ratios}} = bartmachine:bart_machine_hazard_ratio(Survival, New, New, #{}),
        ?assertEqual(9, length(Ratios)),

        Path = filename:join(os:getenv("TMPDIR", "/tmp"), "bartmachine_guide_hurdle.bart"),
        {ok, Hurdle} = bartmachine:bart_machine_hurdle(X, Spend, Opts),
        ok = bartmachine:bart_machine_save(Hurdle, Path),
        {ok, Loaded} = bartmachine:bart_machine_load(Path),
        hurdle = bartmachine:kind(Loaded),
        {ok, #{prob_zero := [_, _]}} = bartmachine:predict(Loaded, New, #{}),
        file:delete(Path),

        Level = [if V < 3 -> <<"low">>; V < 6 -> <<"middle">>; true -> <<"high">> end || V <- Y],
        {ok, Multi} = bartmachine:bart_machine(X, Level, Opts),
        multiclass_probit_independent = bartmachine:kind(Multi),
        {ok, [Row1, _]} = bartmachine:predict(Multi, New),
        ?assert(abs(lists:sum(Row1) - 1) < 1.0e-9),
        {ok, [_, <<"high">>]} = bartmachine:predict_class(Multi, New),
        {ok, Sequential} = bartmachine:bart_machine_multiclass(X, Level, Opts#{multiclass_method => sequential, class_order => [<<"low">>, <<"middle">>, <<"high">>]}),
        {ok, #{class_order := [<<"low">>, <<"middle">>, <<"high">>]}} = bartmachine:multiclass_info(Sequential)
    end}.
