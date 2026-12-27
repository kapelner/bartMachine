-module(bartmachine_nodes_tests).
-include_lib("eunit/include/eunit.hrl").

%% The functions of 2.3.0 for convergence diagnostics, the linearity test, the early stop of permutation tests, the nodes and the model matrix,
%% against bindings/reference (what R gives: make_convergence_reference.R, make_nodes_reference.R), number for number with =:=

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 600, fun() -> Body end}).

path(Parts) -> filename:join([?REFERENCE | Parts]).

%% the decimals of the files (%.17g, nan); binary_to_float/1 wants a decimal point
number(<<"nan">>) -> nan;
number(<<>>) -> nan;
number(Text) ->
    try binary_to_float(Text)
    catch error:badarg ->
        case binary:split(Text, <<"e">>) of
            [Mantissa, Exponent] -> binary_to_float(<<Mantissa/binary, ".0e", Exponent/binary>>);
            _ -> float(binary_to_integer(Text))
        end
    end.

%% a file of lines "<name> <numbers>", in its order
lines(Parts) ->
    {ok, Bin} = file:read_file(path(Parts)),
    [begin [Name | Values] = binary:split(Line, <<" ">>, [global]), {Name, [number(V) || V <- Values]} end
     || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])].

plus_one(nan) -> nan;
plus_one(V) -> V + 1.

%% the same numbers, NaN (nan) included
same(A, B) -> length(A) =:= length(B) andalso lists:all(fun({X, Y}) -> X == Y end, lists:zip(A, B)).

csv(Parts) ->
    {ok, Bin} = file:read_file(path(Parts)),
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(Bin, <<"\n">>, [global, trim_all])],
    maps:from_list([{H, [lists:nth(J, R) || R <- Rows]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)]).

data(Kind, Rows) ->
    D = csv([Kind, "data.csv"]),
    Take = fun(Name) -> lists:sublist(maps:get(Name, D), Rows) end,
    X = [{<<"x1">>, [number(V) || V <- Take(<<"x1">>)]}, {<<"x2">>, [number(V) || V <- Take(<<"x2">>)]},
         {<<"group">>, [case G of <<>> -> nil; _ -> G end || G <- Take(<<"group">>)]}],
    {X, [number(V) || V <- Take(<<"y">>)], Take(<<"y">>)}.

options(Kind) ->
    C = Kind =:= "classification",
    #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 2, seed => case C of true -> 12; false -> 11 end,
      use_missing_data => C, missing_indicators => C, num_threads => 2}.

fit(Kind, More) ->
    {X, Y, Labels} = data(Kind, 60),
    {ok, M} = bartmachine:bart_machine(X, case Kind of "classification" -> Labels; _ -> Y end, maps:merge(options(Kind), More)),
    M.

flat(Map) -> fun(Key) -> V = maps:get(Key, Map), case V of [L | _] when is_list(L) -> lists:append(transpose(V)); _ -> V end end.

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

same_diagnostics(Kind, File, {ok, #{results := Results, text := Text}}) ->
    Expected = lines([Kind, File ++ "_values.txt"]),
    ?assertEqual(length(Expected), map_size(Results)),
    Get = flat(Results),
    [?assert({File, Name, same(Get(binary_to_atom(Name)), Values)} =:= {File, Name, true}) || {Name, Values} <- Expected],
    ?assertEqual(file:read_file(path([Kind, File ++ ".txt"])), {ok, Text}).

convergence_test_() ->
    [?T(begin
            {X, _, _} = data(Kind, 60),
            Model = fit(Kind, #{}),
            {ok, #{results := #{converged := [+0.0]}}} = D = bartmachine:bart_machine_convergence_diagnostics(Model, X),
            same_diagnostics(Kind, "convergence_fit", D),
            case Kind of
                "regression" ->
                    Rows = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{rows => [5, 1, 60, 22, 37], rhat_threshold => 1.05, geweke_frac1 => 0.2,
                                                                           geweke_frac2 => 0.4, geweke_z_threshold => 1, max_rows_shown => 1}),
                    same_diagnostics(Kind, "convergence_rows", Rows),
                    %% rows from 1 in and out, as the reference (R) has them: 60 is the last row
                    {ok, #{results := #{row := RowOf, rows := RowsOut, chains_f := ChainsF}}} = Rows,
                    ?assertEqual([1, 5, 22, 37, 60], lists:sort([round(R) || R <- RowOf, R =/= nan])),
                    ?assertEqual([1, 5, 22, 37, 60], lists:sort([round(R) || R <- RowsOut])),
                    ?assertEqual(1, round(lists:min(ChainsF))),
                    Uneven = fit(Kind, #{num_chains => 3, thin => 2, dispersed_starts => true}),
                    same_diagnostics(Kind, "convergence_uneven", bartmachine:bart_machine_convergence_diagnostics(Uneven, X, #{num_rows => 7}));
                _ -> ok
            end,
            %% refusals: a row beyond the data, f(x) without the training data, thresholds out of range, an unknown option
            {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{rows => [61]}),
            {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, undefined),
            {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, undefined, #{num_rows => 0, geweke_frac1 => 0.6}),
            {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, undefined, #{num_rows => 0, rhat_threshold => 0.99}),
            {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{nothing => 1}),
            {ok, Loaded} = bartmachine:bart_machine_load(path([Kind, "model.bart"])),
            same_diagnostics(Kind, "convergence_loaded", bartmachine:bart_machine_convergence_diagnostics(Loaded, undefined, #{num_rows => 0}))
        end) || Kind <- ["regression", "classification"]].

nodes_test_() ->
    [?T(check_nodes(Kind)) || Kind <- ["regression", "classification"]].

check_nodes(Kind) ->
    K = 9,  % the rows of new data
    Expected = maps:from_list(lines(["nodes", Kind ++ ".txt"])),
    E = fun(Name) -> maps:get(Name, Expected) end,
    {X, Y, _} = data(Kind, 60),
    {FirstK, _, _} = data(Kind, K),
    {ok, Residuals} = bartmachine:ols_residuals(X, Y),
    ?assert(same(Residuals, E(<<"ols_residuals">>))),
    {ok, #{names := Names, matrix := Matrix}} = bartmachine:dummify_data(X),
    ?assertEqual([<<"x1">>, <<"x2">>, <<"group_blue">>, <<"group_green">>, <<"group_red">>], Names),
    ?assert(same(lists:append(transpose(Matrix)), E(<<"model_matrix">>))),
    C = Kind =:= "classification",
    {ok, #{names := WithNames, matrix := WithOptions}} = bartmachine:dummify_data(X, #{use_missing_data => C, missing_indicators => C}),
    ?assertEqual(length(WithNames), length(hd(WithOptions))),
    ?assert(same([hd(Row) || Row <- WithOptions], element(2, lists:keyfind(<<"x1">>, 1, X)))),

    Model = fit(Kind, #{keep_leaf_y_avg => true}),
    {ok, #{num_samples := G, num_trees := M, features := ModelFeatures}} = bartmachine:info(Model),
    N = 60,
    {ok, Weights} = bartmachine:get_projection_weights(Model, X, FirstK),
    ?assertEqual({K, N}, {length(Weights), length(hd(Weights))}),
    ?assert(same(lists:append(transpose(Weights)), E(<<"projection_weights">>))),
    {ok, All} = bartmachine:get_projection_weights(Model, X, undefined),
    ?assertEqual(lists:sublist(All, K), Weights),

    {ok, Same} = bartmachine:node_prediction_training_data_indices(Model, X, FirstK),
    ?assertEqual(K * G * M * N, byte_size(Same)),
    At = fun(S, Sample, T, I) -> binary:at(Same, S + K * (Sample + G * (T + M * I))) end,
    Counts = [float(lists:sum([At(S, Sample, T, I) || I <- lists:seq(0, N - 1)])) || T <- lists:seq(0, M - 1), Sample <- lists:seq(0, G - 1),
              S <- lists:seq(0, K - 1)],
    ?assert(same(Counts, E(<<"same_leaf_counts">>))),
    FirstTwo = [float(At(S, Sample, T, I)) || I <- lists:seq(0, N - 1), T <- lists:seq(0, M - 1), Sample <- [0, 1], S <- lists:seq(0, K - 1)],
    ?assert(same(FirstTwo, E(<<"same_leaf_samples_1_2">>))),
    {ok, Leaves} = bartmachine:leaves(Model, X),
    {ok, LeavesK} = bartmachine:leaves(Model, FirstK),
    LT = list_to_tuple(Leaves),
    LK = list_to_tuple(LeavesK),
    ?assert(lists:all(fun({S, Sample, T, I}) ->
                          (element(1 + S + K * (Sample + G * T), LK) =:= element(1 + I + N * (Sample + G * T), LT)) =:= (At(S, Sample, T, I) =:= 1)
                      end, [{S, Sample, T, I} || S <- lists:seq(0, K - 1), Sample <- lists:seq(0, G - 1), T <- lists:seq(0, M - 1), I <- [0, 7, 59]])),

    %% this package numbers trees, nodes and features from 1; the reference files (the engine's) from 0
    FromZero = [tree, node, left, split_feature],
    Shift = fun(Column, Values) -> case lists:member(Column, FromZero) of true -> [plus_one(V) || V <- Values]; false -> Values end end,
    lists:foreach(fun(Sample) ->
                      {ok, Nodes} = bartmachine:extract_raw_node_data(Model, X, Sample),
                      ?assertEqual(13, map_size(Nodes)),
                      [?assert({Column, same(Values, Shift(Column, E(<<"nodes_", (integer_to_binary(Sample))/binary, ".",
                                                                     (atom_to_binary(Column))/binary>>)))} =:=
                               {Column, true}) || Column := Values <- Nodes],
                      #{tree := Trees, node := NodeOf, depth := Depths, is_leaf := IsLeaf, split_feature := Features} = Nodes,
                      ?assertEqual({1.0, 1.0, 0.0, float(M)}, {hd(Trees), hd(NodeOf), hd(Depths), lists:max(Trees)}),
                      ?assert(lists:all(fun(F) -> F =:= nan orelse (F >= 1 andalso F =< length(ModelFeatures)) end, Features)),
                      %% the leaves of leaves/2 are the leaf nodes of extract_raw_node_data/3
                      LeafNodes = [{round(T), round(Nd)} || {T, Nd, 1.0} <- lists:zip3(Trees, NodeOf, IsLeaf)],
                      ?assert(lists:all(fun({I, T}) -> lists:member({T, element(1 + I + N * ((Sample - 1) + G * (T - 1)), LT)}, LeafNodes) end,
                                        [{I, T} || I <- lists:seq(0, N - 1), T <- lists:seq(1, M)])),
                      {ok, #{num_records := Records, posterior_variance := Variance, leaf_value := Values}} = bartmachine:extract_raw_node_data(Model, undefined, Sample),
                      ?assert(lists:all(fun(V) -> V =:= nan end, Records ++ Variance)),
                      ?assert(same(Values, maps:get(leaf_value, Nodes)))
                  end, [1, 40]),
    {error, {invalid, _}} = bartmachine:extract_raw_node_data(Model, FirstK, 1),
    {error, {invalid, _}} = bartmachine:extract_raw_node_data(Model, X, G + 1),

    %% a model from bytes has the trees, without y_avg and the record of sigma^2 and k
    {ok, Bytes} = bartmachine:to_binary(Model),
    {ok, Loaded} = bartmachine:from_binary(Bytes),
    {ok, #{num_records := LoadedRecords, leaf_value := LoadedValues, y_avg := YAvg, posterior_variance := LoadedVariance}} =
        bartmachine:extract_raw_node_data(Loaded, X, 40),
    ?assert(same(LoadedRecords, E(<<"nodes_40.num_records">>)) andalso same(LoadedValues, E(<<"nodes_40.leaf_value">>))),
    {ok, #{node := LoadedNodes}} = bartmachine:extract_raw_node_data(Loaded, X, 40),
    ?assert(same(LoadedNodes, [plus_one(V) || V <- E(<<"nodes_40.node">>)])),
    ?assert(lists:all(fun(V) -> V =:= nan end, YAvg ++ LoadedVariance)),
    {ok, LoadedWeights} = bartmachine:get_projection_weights(Loaded, X, FirstK),
    ?assertEqual(Weights, LoadedWeights),

    %% cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2)
    case maps:find(<<"permutation.fit">>, Expected) of
        {ok, Fit} ->
            {ok, StopAfter} = bartmachine:permutation_stop_after(0.2, 19),
            ?assertEqual(E(<<"permutation.stop_after">>), [float(StopAfter)]),
            lists:foreach(fun(Threads) ->
                              {ok, #{fit := F, permuted_fits := Fits, p_value := P}} =
                                  bartmachine:cov_importance_test(X, Y, maps:merge(options(Kind), #{covariates => [<<"x2">>], num_permutations => 19,
                                                                                                  stop_alpha => 0.2, num_threads => Threads})),
                              ?assertEqual({Fit, E(<<"permutation.permuted_fits">>), E(<<"permutation.p_value">>)}, {[F], Fits, [P]})
                          end, [1, 3]);
        error -> ok
    end.

stop_after_test() ->
    ?assertEqual({ok, 0}, bartmachine:permutation_stop_after(undefined, 19)),
    ?assertEqual({ok, 1}, bartmachine:permutation_stop_after(0, 19)),
    ?assertEqual({ok, 5}, bartmachine:permutation_stop_after(0.05, 99)),
    ?assertMatch({error, {invalid, _}}, bartmachine:permutation_stop_after(1.5, 19)).

%% linearity_test(X = x1, x2, g of wrappers/data.csv, y = end_time, stop_alpha = 0.2), which stops early
linearity_test_() ->
    ?T(begin
           D = csv(["wrappers", "data.csv"]),
           Numbers = fun(Name) -> [number(V) || V <- maps:get(Name, D)] end,
           X = [{x1, Numbers(<<"x1">>)}, {x2, Numbers(<<"x2">>)}, {g, maps:get(<<"g">>, D)}],
           EndTime = Numbers(<<"end_time">>),
           Expected = maps:from_list(lines(["nodes", "linearity.txt"])),
           {ok, Residuals} = bartmachine:ols_residuals(X, EndTime),
           ?assert(same(Residuals, maps:get(<<"ols_residuals">>, Expected))),
           lists:foreach(fun(Threads) ->
                             {ok, #{fit := F, permuted_fits := Fits, p_value := P}} =
                                 bartmachine:linearity_test(X, EndTime, #{num_permutations => 19, stop_alpha => 0.2, num_trees => 10, num_burn_in => 50,
                                                                          num_samples => 100, num_chains => 2, seed => 11, num_threads => Threads}),
                             ?assert(length(Fits) < 19),
                             ?assertEqual({maps:get(<<"permutation.fit">>, Expected), maps:get(<<"permutation.permuted_fits">>, Expected),
                                           maps:get(<<"permutation.p_value">>, Expected)}, {[F], Fits, [P]})
                         end, [1, 4])
       end).
