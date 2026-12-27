-module(bartmachine_reduce_tests).
-include_lib("eunit/include/eunit.hrl").

%% The engine's reduction, which gives R's sums and means bit for bit, and the averages of the application that use it

reduce_test() ->
    %% 3 x 3 as a list of rows; the last column is all nan
    X = [[1.0, 0.1, nan], [nan, 0.2, nan], [2.5, 0.3, nan]],
    {ok, [M1, M2, M3]} = bartmachine:reduce(X, #{skip_nan => true}),
    ?assert(M1 =:= (1.0 + 2.5) / 2),
    ?assert(M2 =:= (0.1 + 0.2 + 0.3) / 3),
    ?assertEqual(nan, M3),
    ?assert(bartmachine:reduce(X, #{over => rows, mean => false, skip_nan => true}) =:= {ok, [1.0 + 0.1, 0.2, 2.5 + 0.3]}),
    ?assertEqual({ok, [nan, nan, nan]}, bartmachine:reduce(X, #{over => rows, mean => false})),
    ?assert(bartmachine:mean([0.1, 0.2, 0.3]) =:= (0.1 + 0.2 + 0.3) / 3),
    ?assertEqual(nan, bartmachine:mean([])),
    ?assertMatch({error, {invalid, _}}, bartmachine:reduce([[1.0], [1.0, 2.0]], #{})),
    ?assertMatch({error, {invalid, _}}, bartmachine:reduce(X, #{over => diagonal})).

averages_test_() ->
    {timeout, 300, fun() ->
        Is = lists:seq(0, 59),
        X = [{x, [I / 60 || I <- Is]}, {z, [((I * 7) rem 11) / 11 || I <- Is]}],
        Y = [3 * I / 60 + ((I * 7) rem 11) / 11 || I <- Is],
        {ok, #{shares := Shares, mean := Mean}} =
            bartmachine:investigate_var_importance(X, Y, #{num_replicates => 3, num_trees => 10, num_burn_in => 20, num_samples => 50, num_chains => 1,
                                                    seed => 1, num_threads => 1}),
        ?assert({ok, Mean} =:= bartmachine:reduce(Shares, #{})),
        %% keep_leaf_y_avg changes no draw, and the file never holds the averages
        Small = #{num_trees => 10, num_burn_in => 20, num_samples => 50, num_chains => 1, seed => 1, num_threads => 1},
        ?assertEqual(false, maps:get(keep_leaf_y_avg, bartmachine:default_options())),
        {ok, Usual} = bartmachine:bart_machine(X, Y, Small),
        {ok, Kept} = bartmachine:bart_machine(X, Y, Small#{keep_leaf_y_avg => true}),
        ?assert(bartmachine:to_binary(Usual) =:= bartmachine:to_binary(Kept))
    end}.

%% The engine's errors (checked against the engine's formulas: sums in index order, divided once; bartMachine/src/bart_diagnostics.cpp)
errors_test() ->
    Y = [1.0, 2.0, 4.0, 3.5], P = [1.5, 2.0, 3.0, 3.0],
    {ok, #{l1 := L1, l2 := L2, rmse := Rmse, pseudo_rsq := PseudoRsq}} = bartmachine:regression_errors(Y, P),
    Mean = (((1.0 + 2.0) + 4.0) + 3.5) / 4,
    Total = lists:foldl(fun(V, Acc) -> Acc + (V - Mean) * (V - Mean) end, 0.0, Y),
    ?assert({L1, L2} =:= {2.0, 1.5}),
    ?assert(Rmse =:= math:sqrt(1.5 / 4)),
    ?assert(PseudoRsq =:= 1 - 1.5 / Total),
    Yc = [1.0, 0.0, 1.0, 0.0, 1.0], Prob = [0.9, 0.2, 0.4, 0.7, 0.6],
    {ok, #{counts := Counts, misclassified := Mis, brier := Brier, log_loss := LogLoss}} = bartmachine:classification_errors(Yc, Prob, 0.5),
    Squares = lists:foldl(fun({A, B}, Acc) -> Acc + (B - A) * (B - A) end, 0.0, lists:zip(Yc, Prob)),
    ?assertEqual([[2, 1], [1, 1]], Counts),
    ?assert(Mis =:= 2 / 5),
    ?assert(Brier =:= Squares / 5),
    ?assert(LogLoss > 0),
    ?assertMatch({error, {invalid, _}}, bartmachine:regression_errors(Y, [1.0])).

%% R's average of the predictions of a bartMachineArr (checked against the engine's formula: the predictions added in the order of the models,
%% from 0, divided once by their number; bartMachine/src/bart_summaries.cpp)
average_prediction_test_() ->
    {timeout, 300, fun() ->
        Is = lists:seq(0, 59),
        X = [{x, [I / 60 || I <- Is]}, {z, [((I * 7) rem 11) / 11 || I <- Is]}],
        Y = [3 * I / 60 + ((I * 7) rem 11) / 11 || I <- Is],
        Small = #{num_trees => 10, num_burn_in => 20, num_samples => 50, num_chains => 1, num_threads => 1},
        {ok, A} = bartmachine:bart_machine(X, Y, Small#{seed => 1}),
        {ok, B} = bartmachine:bart_machine(X, Y, Small#{seed => 2}),
        {ok, PA} = bartmachine:predict(A, X),
        {ok, PB} = bartmachine:predict(B, X),
        ?assert(bartmachine:predict_bart_machine_arr([A, A], X) =:= {ok, PA}),
        ?assert(bartmachine:predict_bart_machine_arr([A, B], X) =:= {ok, [(0.0 + P + Q) / 2 || {P, Q} <- lists:zip(PA, PB)]}),
        %% mismatched models: other columns, or a classification beside a regression; and no models
        {ok, Other} = bartmachine:bart_machine([hd(X)], Y, Small#{seed => 1}),
        ?assertMatch({error, {invalid, _}}, bartmachine:predict_bart_machine_arr([A, Other], X)),
        {ok, Classifier} = bartmachine:bart_machine(X, [case V > 2 of true -> high; false -> low end || V <- Y], Small#{seed => 1}),
        ?assertMatch({error, {invalid, _}}, bartmachine:predict_bart_machine_arr([A, Classifier], X)),
        ?assertMatch({error, {invalid, _}}, bartmachine:predict_bart_machine_arr([], X))
    end}.
