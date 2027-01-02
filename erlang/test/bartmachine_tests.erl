-module(bartmachine_tests).
-include_lib("eunit/include/eunit.hrl").
-export([reference_data/1, fit_reference/2]).  % for bartmachine_checks_tests

-define(REFERENCE, "../bindings/reference").
-define(N, 120).
-define(SMALL, #{num_trees => 10, num_burn_in => 50, num_samples => 60, num_chains => 2, seed => 3, num_threads => 1}).
-define(T(Body), {timeout, 300, fun() -> Body end}).

%% ---- the reference models, which every language reproduces exactly

read(Name, File) ->
    {ok, Bin} = file:read_file(filename:join([?REFERENCE, Name, File])),
    [Header | Lines] = [binary:split(Line, <<",">>, [global]) || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])],
    {Header, maps:from_list([{H, [lists:nth(J, Line) || Line <- Lines]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)])}.

%% the files have round-trip decimals (shortest or %.17g); binary_to_float/1 wants a decimal point
number(<<>>) -> nan;
number(Text) ->
    try binary_to_float(Text)
    catch error:badarg ->
        case binary:split(Text, <<"e">>) of
            [Mantissa, Exponent] -> binary_to_float(<<Mantissa/binary, ".0e", Exponent/binary>>);
            _ -> float(binary_to_integer(Text))
        end
    end.
numbers(Texts) -> [number(T) || T <- Texts].

reference_data(Name) ->
    {_, D} = read(Name, "data.csv"),
    X = [{<<"x1">>, numbers(maps:get(<<"x1">>, D))}, {<<"x2">>, numbers(maps:get(<<"x2">>, D))},
         {<<"group">>, [case G of <<>> -> nil; _ -> G end || G <- maps:get(<<"group">>, D)]}],
    Y = case Name of "regression" -> numbers(maps:get(<<"y">>, D)); _ -> maps:get(<<"y">>, D) end,
    {X, Y}.

fit_reference(Name, Threads) ->
    {X, Y} = reference_data(Name),
    {ok, Model} = bartmachine:bart_machine(X, Y, reference_options(Name, Threads)),
    Model.

reference_options(Name, Threads) ->
    {ok, Text} = file:read_file(filename:join([?REFERENCE, Name, "options.txt"])),
    Options = lists:foldl(fun(Line, Acc) ->
                              [Key, Value] = binary:split(Line, <<"=">>),
                              case Key of
                                  <<"classification">> -> Acc;
                                  _ when Key =:= <<"use_missing_data">>; Key =:= <<"missing_indicators">>; Key =:= <<"sparse">> ->
                                      Acc#{binary_to_atom(Key) => Value =:= <<"1">>};
                                  <<"sample_k">> -> Acc#{sample_k => case Value of <<"-1">> -> undefined; <<"1">> -> true; _ -> false end};
                                  _ -> Acc#{binary_to_atom(Key) => binary_to_integer(Value)}
                              end
                          end, #{num_threads => Threads}, binary:split(Text, <<"\n">>, [global, trim_all])),
    Options.

check_reference(Name, Model) ->
    {X, _} = reference_data(Name),
    {ok, #{classification := Classification}} = bartmachine:info(Model),
    {Header, Expected} = read(Name, "predictions.csv"),
    {ok, Mean} = bartmachine:predict(Model, X),
    {ok, Credible} = bartmachine:calc_credible_intervals(Model, X),
    Found0 = #{<<"mean">> => Mean, <<"credible_lower">> => [L || {L, _} <- Credible], <<"credible_upper">> => [U || {_, U} <- Credible]},
    Found = case Classification of
                true -> Found0;
                false ->
                    {ok, Future} = bartmachine:calc_prediction_intervals(Model, X),
                    Found0#{<<"prediction_lower">> => [L || {L, _} <- Future], <<"prediction_upper">> => [U || {_, U} <- Future]}
            end,
    ?assertEqual(lists:sort(Header), lists:sort(maps:keys(Found))),
    [?assert(maps:get(H, Found) =:= numbers(maps:get(H, Expected))) || H <- Header],
    {ok, [FirstRow | _]} = bartmachine:bart_machine_get_posterior(Model, X),
    {_, Draws} = read(Name, "posterior_row1.csv"),
    ?assert(FirstRow =:= numbers(maps:get(<<"draw">>, Draws))),
    {Features, Counts} = read(Name, "split_counts.csv"),
    ?assertEqual({ok, Features}, bartmachine:feature_names(Model)),
    {ok, ByDraw} = bartmachine:get_var_counts_over_chain(Model),
    ?assertEqual([[binary_to_integer(lists:nth(G, maps:get(F, Counts))) || F <- Features] || G <- lists:seq(1, 100)], ByDraw),
    case Classification of
        true -> ?assertMatch({error, {invalid, _}}, bartmachine:get_sigsqs(Model));
        false ->
            {_, SigSqs} = read(Name, "sigsqs.csv"),
            ?assert(bartmachine:get_sigsqs(Model) =:= {ok, numbers(maps:get(<<"sigsq">>, SigSqs))})
    end.

reference_test_() ->
    [{Name, ?T(begin
        File = filename:join([?REFERENCE, Name, "model.bart"]),
        {ok, Bytes} = file:read_file(File),
        [begin
             Model = fit_reference(Name, Threads),
             check_reference(Name, Model),
             ?assert(bartmachine:to_binary(Model) =:= {ok, Bytes})
         end || Threads <- [1, 4]],
        {ok, Loaded} = bartmachine:bart_machine_load(File),
        check_reference(Name, Loaded),
        ?assert(bartmachine:to_binary(Loaded) =:= {ok, Bytes}),
        ?assertEqual({ok, [{<<"x1">>, []}, {<<"x2">>, []}, {<<"group">>, [<<"blue">>, <<"green">>, <<"red">>]}]}, bartmachine:training_columns(Loaded)),
        Name =:= "classification" andalso
            begin
                ?assertEqual({<<"0">>, <<"1">>}, bartmachine:classes(fit_reference(Name, 1))),
                ?assertEqual({<<"0">>, <<"1">>}, bartmachine:classes(Loaded)),
                {ok, Without} = file:read_file(filename:join([?REFERENCE, Name, "model_v2.bart"])),
                {ok, Unnamed} = bartmachine:from_binary(Without),
                check_reference(Name, Unnamed),
                ?assert({undefined, {ok, Without}} =:= {bartmachine:classes(Unnamed), bartmachine:to_binary(Unnamed)}),
                {ok, Named} = bartmachine:set_classes(Unnamed, <<"0">>, <<"1">>),
                ?assert(bartmachine:to_binary(Named) =:= {ok, Bytes})
            end
    end)} || Name <- ["regression", "classification"]].

%% R's print() of the reference fit (1 thread) and of the file, with the build time masked
reference_summary_test_() ->
    [{Name, ?T(begin
        Mask = fun(Text) -> re:replace(Text, "built in [0-9.]+ (secs|mins)", "built in TIME", [{return, binary}]) end,
        Expected = fun(File) -> {ok, Bin} = file:read_file(filename:join([?REFERENCE, Name, File])), Mask(Bin) end,
        Model = fit_reference(Name, 1),
        {ok, Fitted} = bartmachine:summary(Model),
        ?assertEqual(Expected("summary_fit.txt"), Mask(Fitted)),
        ?assertEqual({ok, 60}, bartmachine:num_rows(Model)),
        case Name of
            "classification" ->
                {ok, Rule} = bartmachine:summary(Model, #{classes => {<<"0">>, <<"1">>}, prob_rule_class => 0.7}),
                ?assertEqual(Expected("summary_fit_prob_rule_0.7.txt"), Mask(Rule));
            _ -> ok
        end,
        {ok, Loaded} = bartmachine:bart_machine_load(filename:join([?REFERENCE, Name, "model.bart"])),
        ?assertEqual({ok, 0}, bartmachine:num_rows(Loaded)),
        {ok, FromFile} = bartmachine:summary(Loaded),
        ?assertEqual(Expected("summary_loaded.txt"), Mask(FromFile)),
        ?assertMatch({error, {invalid, _}}, bartmachine:summary(Model, #{prob_rule_class => high}))
    end)} || Name <- ["regression", "classification"]].

%% R's bartMachineArr(fit, R = 3), averaged as R's predict() of it does
reference_array_test_() ->
    [{Name, ?T(begin
        {X, Y} = reference_data(Name),
        {_, Expected} = read(Name, "array_predictions.csv"),
        {ok, Bytes} = file:read_file(filename:join([?REFERENCE, Name, "model.bart"])),
        [begin
             Options = reference_options(Name, Threads),
             {ok, [First | _] = Arr} = bartmachine:bart_machine_arr(X, Y, 3, Options),
             ?assertEqual(3, length(Arr)),
             ?assert(bartmachine:to_binary(First) =:= {ok, Bytes}),
             ?assert(bartmachine:predict_bart_machine_arr(Arr, X) =:= {ok, numbers(maps:get(<<"mean">>, Expected))}),
             {ok, Replicates} = bartmachine:replicates(X, Y, 2, Options),
             ?assert([bartmachine:to_binary(M) || M <- Replicates] =:= [bartmachine:to_binary(M) || M <- tl(Arr)])
         end || Threads <- [1, 4]],
        ?assertMatch({error, {invalid, _}}, bartmachine:replicates(X, Y, 0, reference_options(Name, 1)))
    end)} || Name <- ["regression", "classification"]].

%% ---- every function at least once, and what must be an error

part(I, By) -> X = I * By, X - trunc(X).

data() ->
    Is = lists:seq(1, ?N),
    X1 = [part(I, 0.6180339887) || I <- Is],
    X2 = [part(I, 0.7548776662) || I <- Is],
    Group = [lists:nth(1 + I rem 3, [a, b, c]) || I <- Is],
    Y = [5 * A + (case G of b -> 3; _ -> 0 end) + 0.2 * (part(I, 0.3247179572) - 0.5) || {I, A, G} <- lists:zip3(Is, X1, Group)],
    {[{x1, X1}, {x2, X2}, {group, Group}], Y}.

labels(Y) -> [case V > 4 of true -> <<"high">>; false -> <<"low">> end || V <- Y].

message({error, {invalid, Message}}) -> Message.
has(Result, Part) -> ?assertNotEqual(nomatch, binary:match(message(Result), Part)).

defaults_test() ->
    #{num_trees := 50, k := undefined, alpha := 0.95, seed := undefined, sig_sq_est := undefined, s_sq_y := ols, num_threads := Threads} = bartmachine:default_options(),
    ?assert(Threads >= 1),
    ?assert(length(binary:split(bartmachine:engine_version(), <<".">>, [global])) >= 3).

model_test_() ->
    ?T(begin
        {X, Y} = data(),
        {ok, Model} = bartmachine:bart_machine(X, Y, ?SMALL),
        {ok, Info} = bartmachine:info(Model),
        ?assertMatch(#{num_trees := 10, num_samples := 60, classification := false, num_iterations := 80, num_chains := 2, num_burn_in := 50}, Info),
        ?assertEqual({ok, [<<"x1">>, <<"x2">>, <<"group_a">>, <<"group_b">>, <<"group_c">>]}, bartmachine:feature_names(Model)),
        {ok, Mean} = bartmachine:predict(Model, X),
        ?assert(math:sqrt(lists:sum([(M - V) * (M - V) || {M, V} <- lists:zip(Mean, Y)]) / ?N) < 0.5),
        {ok, Draws} = bartmachine:bart_machine_get_posterior(Model, X),
        ?assertEqual({?N, 60}, {length(Draws), length(hd(Draws))}),
        ?assert(abs(lists:sum(lists:nth(7, Draws)) / 60 - lists:nth(7, Mean)) < 1.0e-9),
        {ok, Credible} = bartmachine:calc_credible_intervals(Model, X, #{conf_level => 0.9}),
        ?assert(lists:all(fun({{L, U}, M}) -> L =< M andalso M =< U end, lists:zip(Credible, Mean))),
        {ok, Exact} = bartmachine:calc_prediction_intervals(Model, X, #{conf_level => 0.9}),
        {ok, Simulated} = bartmachine:calc_prediction_intervals(Model, X, #{conf_level => 0.9, num_draws_per_row => 5000}),
        ?assert(Exact =/= Simulated),
        ?assert(lists:all(fun({{A, B}, {C, D}}) -> abs(A - C) < 0.3 andalso abs(B - D) < 0.3 end, lists:zip(Exact, Simulated))),
        has(bartmachine:calc_credible_intervals(Model, X, #{conf_level => 1.5}), <<"conf_level">>),
        {ok, Shares} = bartmachine:get_var_props_over_chain(Model),
        ?assert(abs(lists:sum([S || {_, S} <- Shares]) - 1) < 1.0e-12),
        ?assertMatch([{<<"x1">>, _} | _], Shares),
        {ok, Pairs} = bartmachine:interaction_counts(Model),
        ?assertEqual(0, hd(lists:nth(2, Pairs))),
        ?assert(lists:sum(lists:append(Pairs)) > 0),
        {ok, #{rhat := RHat, ess_bulk := Bulk, ess_tail := Tail}} = bartmachine:convergence(Model),
        ?assert(RHat > 0.9 andalso Bulk > 0 andalso Tail > 0),
        {ok, #{values := [0.1, 0.9], averages := [Low, High], figure := Curve}} = bartmachine:pd_plot(Model, X, x1, [0.1, 0.9]),
        {ok, CurveJson} = bartmachine:figure_json(Curve),
        ?assertNotEqual(nomatch, binary:match(CurveJson, <<"x1">>)),
        ?assertEqual({ok, #{values => [0.1, 0.9], averages => [Low, High]}}, bartmachine:pd_plot(Model, X, 1, [0.1, 0.9], #{plot => false})),  % x1 is the first
        {ok, #{figure := Narrow}} = bartmachine:pd_plot(Model, X, x1, [0.1, 0.9], #{conf_level => 0.5}),
        ?assertNotEqual({ok, CurveJson}, bartmachine:figure_json(Narrow)),
        [has(bartmachine:pd_plot(Model, X, J, [0.1]), <<"no feature">>) || J <- [0, 99]],
        Change = (lists:sum(High) - lists:sum(Low)) / 60,
        ?assert(Change > 3 andalso Change < 5),
        has(bartmachine:pd_plot(Model, X, <<"x3">>, [0.1]), <<"x3">>),
        has(bartmachine:pd_plot(Model, X, x1, []), <<"values">>),
        {ok, #{depths := Depths, num_nodes := Nodes}} = bartmachine:tree_shapes(Model),
        ?assertEqual({60, 10}, {length(Depths), length(hd(Depths))}),
        ?assert(lists:all(fun({D, Count}) -> Count rem 2 =:= 1 andalso Count >= 2 * D + 1 end, lists:zip(lists:append(Depths), lists:append(Nodes)))),
        {ok, [Chain1, Chain2]} = bartmachine:sigsq_record(Model),
        ?assertEqual({81, 81}, {length(Chain1), length(Chain2)}),
        {ok, Kept} = bartmachine:get_sigsqs(Model),
        %% draw j of a chain is kept in iteration num_burn_in + j (from 0, without thinning): the last iteration is run and never kept
        ?assert(Kept =:= lists:sublist(Chain1, 51, 30) ++ lists:sublist(Chain2, 51, 30)),
        {ok, Accepted} = bartmachine:acceptance_record(Model),
        ?assert(lists:all(fun(A) -> A >= 0 andalso A =< 1 end, lists:append(Accepted)))
    end).

options_test_() ->
    ?T(begin
        {X, Y} = data(),
        Bytes = fun(Changes) -> {ok, M} = bartmachine:bart_machine(X, Y, maps:merge(?SMALL, Changes)), {ok, B} = bartmachine:to_binary(M), B end,
        Usual = Bytes(#{}),
        ?assert(Usual =:= Bytes(#{})),
        Groups = [[x1], [<<"x2">>, group]],
        [?assert({Change, Bytes(Change) =/= Usual} =:= {Change, true})
         || Change <- [#{num_trees => 11}, #{num_burn_in => 51}, #{num_samples => 62}, #{alpha => 0.5}, #{beta => 1}, #{k => 3}, #{q => 0.99}, #{nu => 10},
                       #{mh_prob_steps => [0.2, 0.2, 0.6]}, #{num_chains => 3}, #{thin => 2}, #{num_cuts => 10}, #{dispersed_starts => true},
                       #{change_any_node => true}, #{sample_k => true}, #{sparse => false}, #{num_warm_start => 3}, #{factor_orders => 4},
                       #{s_sq_y => variance}, #{s_sq_y => ols_df}, #{sig_sq_est => 2}, #{seed => 4}, #{use_missing_data => true}, #{cov_prior_vec => [5, 1, 1]},
                       #{interaction_constraints => Groups}]],
        {ok, Constrained} = bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{interaction_constraints => Groups})),
        {ok, [[_ | WithX1] | _]} = bartmachine:interaction_counts(Constrained),
        ?assertEqual(0, lists:sum(WithX1)),
        Holes = [{x1, [nan | tl(element(2, hd(X)))]}],
        {ok, M1} = bartmachine:bart_machine(Holes, Y, maps:merge(?SMALL, #{use_missing_data => true, missing_indicators => true})),
        ?assertEqual({ok, [<<"x1">>, <<"M_x1">>]}, bartmachine:feature_names(M1))
    end).

again(Model) -> {ok, Bytes} = bartmachine:to_binary(Model), {ok, Loaded} = bartmachine:from_binary(Bytes), Loaded.

classes_test_() ->
    ?T(begin
        {X, Y} = data(),
        Labels = labels(Y),
        {ok, Model} = bartmachine:bart_machine(X, Labels, ?SMALL),
        ?assertEqual({<<"high">>, <<"low">>}, bartmachine:classes(Model)),
        {ok, P} = bartmachine:predict(Model, X),
        ?assert(lists:all(fun(V) -> V >= 0 andalso V =< 1 end, P)),
        {ok, Predicted} = bartmachine:predict_class(Model, X),
        ?assert(length([ok || {A, A} <- lists:zip(Predicted, Labels)]) > 100),
        {ok, High} = bartmachine:bart_machine(X, Labels, maps:merge(?SMALL, #{target => <<"high">>})),
        ?assertEqual({<<"low">>, <<"high">>}, bartmachine:classes(High)),
        {ok, Q} = bartmachine:predict(High, X),
        ?assert(length([ok || {A, B} <- lists:zip(P, Q), (A > 0.5) =/= (B > 0.5)]) > 100),
        %% atoms as classes, also true and false
        {ok, Flags} = bartmachine:bart_machine(X, [L =:= <<"low">> || L <- Labels], ?SMALL),
        ?assertEqual({false, true}, bartmachine:classes(Flags)),
        ?assert(bartmachine:predict(Flags, X) =:= {ok, P}),
        has(bartmachine:get_sigsqs(Model), <<"sigma">>),
        has(bartmachine:calc_prediction_intervals(Model, X), <<"classification">>),
        {ok, Bytes} = bartmachine:to_binary(Model),
        %% the file has the names, as texts
        {ok, Loaded} = bartmachine:from_binary(Bytes),
        ?assertEqual({<<"high">>, <<"low">>}, bartmachine:classes(Loaded)),
        ?assertEqual({ok, Predicted}, bartmachine:predict_class(Loaded, X)),
        ?assertEqual({ok, Bytes}, bartmachine:to_binary(Loaded)),
        ?assertEqual({<<"low">>, <<"high">>}, bartmachine:classes(again(High))),
        ?assertEqual({<<"false">>, <<"true">>}, bartmachine:classes(again(Flags))),
        {ok, Typed} = bartmachine:set_classes(again(Flags), false, true),
        ?assertEqual({false, true}, bartmachine:classes(Typed)),
        {ok, Odd} = bartmachine:bart_machine(X, [case L of <<"low">> -> <<"是 🌳"/utf8>>; _ -> <<>> end || L <- Labels], ?SMALL),
        ?assertEqual({<<>>, <<"是 🌳"/utf8>>}, bartmachine:classes(again(Odd))),
        %% names that contradict it
        has(bartmachine:set_classes(Loaded, <<"low">>, <<"high">>), <<"in the other order">>),
        has(bartmachine:set_classes(Loaded, a, b), <<"the classes of the model are \"low\"">>),
        %% files without names: versions 1 and 2
        {ok, Without} = bartmachine:to_binary(Model, 2),
        [begin
             {ok, Plain} = bartmachine:to_binary(Model, Version),
             {ok, Unnamed} = bartmachine:from_binary(Plain),
             ?assertEqual(undefined, bartmachine:classes(Unnamed)),
             ?assertEqual({{ok, Plain}, {ok, Without}}, {bartmachine:to_binary(Unnamed, Version), bartmachine:to_binary(Unnamed)}),
             has(bartmachine:predict_class(Unnamed, X), <<"set_classes">>),
             {ok, Named} = bartmachine:set_classes(Unnamed, <<"high">>, <<"low">>),
             ?assertEqual({ok, Predicted}, bartmachine:predict_class(Named, X)),
             ?assertEqual({ok, Bytes}, bartmachine:to_binary(Named)),
             ?assertEqual({ok, Without}, bartmachine:to_binary(Unnamed))  % which is not changed
         end || Version <- [1, 2]],
        %% damaged names: "low" and "high" end the file
        Head = binary:part(Bytes, 0, byte_size(Bytes) - 31),
        Damaged = fun(Names) ->
                      bartmachine:from_binary(iolist_to_binary([Head, <<(length(Names)):64/little>> | [[<<(byte_size(V)):64/little>>, V] || V <- Names]]))
                  end,
        {ok, Swapped} = Damaged([<<"b">>, <<"a">>]),
        ?assertEqual({<<"a">>, <<"b">>}, bartmachine:classes(Swapped)),
        [has(Damaged(Names), <<"label">>)
         || Names <- [[], [<<"a">>], [<<"a">>, <<"b">>, <<"c">>], [<<"a">>, <<"a">>], [<<"a">>, <<255>>], [<<"a", 0, "b">>, <<"a">>]]],
        %% three classes: a multiclass model, as in R; with a target, a refusal
        {ok, Multi} = bartmachine:bart_machine(X, element(2, lists:nth(3, X)), ?SMALL),
        ?assertEqual(multiclass_probit_independent, bartmachine:kind(Multi)),
        has(bartmachine:bart_machine(X, element(2, lists:nth(3, X)), maps:merge(?SMALL, #{target => a})), <<"has 3">>),
        has(bartmachine:bart_machine(X, Labels, maps:merge(?SMALL, #{target => z})), <<"no row has the class">>),
        has(bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{target => z})), <<"target">>),
        {ok, Regression} = bartmachine:bart_machine(X, Y, ?SMALL),
        has(bartmachine:set_classes(Regression, a, b), <<"no classes">>)
    end).

files_test_() ->
    ?T(begin
        {X, Y} = data(),
        {ok, Model} = bartmachine:bart_machine(X, Y, ?SMALL),
        Path = filename:join(os:getenv("TMPDIR", "/tmp"), "bartmachine_eunit_" ++ os:getpid() ++ ".bart"),
        ok = bartmachine:bart_machine_save(Model, Path),
        {ok, Loaded} = bartmachine:bart_machine_load(Path),
        ?assert(bartmachine:bart_machine_get_posterior(Loaded, X) =:= bartmachine:bart_machine_get_posterior(bartmachine:set_num_threads(Model, 2), X)),
        ?assertMatch({ok, #{num_iterations := 0}}, bartmachine:info(Loaded)),
        ?assertMatch({error, _}, bartmachine:sigsq_record(Loaded)),
        ok = file:delete(Path),
        ?assertEqual({error, enoent}, bartmachine:bart_machine_load(Path)),
        {ok, Bytes} = bartmachine:to_binary(Model),
        has(bartmachine:from_binary(binary:part(Bytes, 0, byte_size(Bytes) - 1)), <<"cut short">>),
        has(bartmachine:from_binary(<<"something else">>), <<"not a file">>),
        has(bartmachine:from_binary(<<>>), <<"not a file">>),
        has(bartmachine:from_binary(not_a_binary), <<"binary">>),
        has(bartmachine:to_binary(not_a_model), <<"not a model">>)
    end).

new_data_test_() ->
    ?T(begin
        {[{x1, X1}, {x2, X2}, {group, Group}] = X, Y} = data(),
        {ok, Model} = bartmachine:bart_machine(X, Y, ?SMALL),
        {ok, Mean} = bartmachine:predict(Model, X),
        %% another order, a column more, a map, names and levels as binaries
        ?assertEqual({ok, Mean}, bartmachine:predict(Model, [{group, Group}, {z, Y}, {x2, X2}, {x1, X1}])),
        ?assertEqual({ok, Mean}, bartmachine:predict(Model, #{<<"x1">> => X1, x2 => X2, <<"group">> => [atom_to_binary(G) || G <- Group]})),
        ?assertMatch({ok, [_, _]}, bartmachine:predict(Model, [{x1, [1, 2]}, {x2, [0.5, 1]}, {group, [a, <<"b">>]}])),
        has(bartmachine:predict(Model, [{x1, X1}]), <<"no column">>),
        has(bartmachine:predict(Model, [{x1, X1}, {x2, X2}, {group, X2}]), <<"factor">>),
        has(bartmachine:predict(Model, [{x1, [nan]}, {x2, [0.5]}, {group, [a]}]), <<"use_missing_data">>),
        has(bartmachine:predict(Model, []), <<"table">>),
        has(bartmachine:predict(Model, [{x1, []}]), <<"rows">>),
        has(bartmachine:predict(Model, [{x1, [1, a]}]), <<"numbers only">>),
        has(bartmachine:predict(Model, [{x1, [1]}, {x1, [2]}]), <<"same name">>),
        has(bartmachine:predict(Model, [{x1, [1]}, {x2, [2, 3]}]), <<"different lengths">>),
        has(bartmachine:predict(Model, [{"x1", [1]}]), <<"binaries or atoms">>),
        has(bartmachine:predict(Model, X, #{conf_level => 0.9}), <<"no option">>),
        has(bartmachine:predict(not_a_model, X), <<"not a model">>)
    end).

missing_and_unseen_levels_test_() ->
    ?T(begin
        {[{x1, X1}, _, {group, Group0}], Y} = data(),
        Group = [case I rem 7 of 0 -> nil; _ -> G end || {I, G} <- lists:zip(lists:seq(1, ?N), Group0)],
        X = [{x1, X1}, {group, Group}],
        has(bartmachine:bart_machine(X, Y, ?SMALL), <<"use_missing_data">>),
        [begin
             {ok, Model} = bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{use_missing_data => true, missing_indicators => Indicators})),
             At = fun(Values) -> {ok, Draws} = bartmachine:bart_machine_get_posterior(Model, [{x1, [0.1, 0.3, 0.5, 0.7]}, {group, Values}]), Draws end,
             Missing = At([nil, nil, nil, nil]),
             ?assert(Missing =:= At([undefined, null, nan, nil])),
             %% a missing value predicts the same whatever levels the new data list
             [_, M2, _, M4] = Missing,
             ?assertMatch([_, M2, _, M4], At([a, nil, c, nil])),
             ?assertMatch([_, M2, _, M4], At([z, nil, b, nil])),
             %% an unseen level is not a missing value, and all unseen levels are alike
             Unseen = At([z, z, z, z]),
             ?assert(Unseen =/= Missing),
             ?assert(Unseen =:= At([v, w, v, w])),
             ?assert(Unseen =/= At([b, b, b, b])),
             %% a column of numbers in which everything is missing
             ?assertMatch({ok, [_, _]}, bartmachine:predict(Model, [{x1, [nil, nil]}, {group, [a, b]}]))
         end || Indicators <- [false, true]]
    end).

many_models_test_() ->
    ?T(begin
        {X, Y} = data(),
        Folds = [1 + I rem 4 || I <- lists:seq(1, ?N)],
        With = fun(Changes) -> maps:merge(?SMALL, Changes) end,
        {ok, #{predictions := Grid, points := Points}} = bartmachine:k_fold_cv(X, Y, With(#{grid => #{k => [2, 5], num_trees => [5, 10]}, folds_vec => Folds})),
        ?assertEqual([#{k => 2, num_trees => 5}, #{k => 2, num_trees => 10}, #{k => 5, num_trees => 5}, #{k => 5, num_trees => 10}], Points),
        ?assertEqual({4, ?N}, {length(Grid), length(hd(Grid))}),
        {ok, #{predictions := [Alone]}} = bartmachine:k_fold_cv(X, Y, With(#{folds_vec => Folds})),
        {ok, #{predictions := [Set]}} = bartmachine:k_fold_cv(X, Y, With(#{folds_vec => Folds, k => 5, num_trees => 5})),
        ?assert(lists:nth(2, Grid) =:= Alone),
        ?assert(lists:nth(3, Grid) =:= Set),
        %% a grid of its points: the same predictions as those points of a product
        {ok, #{predictions := Listed}} = bartmachine:k_fold_cv(X, Y, With(#{grid => [#{k => 5, num_trees => 10}, #{k => 2, num_trees => 10}],
                                                                                folds_vec => Folds})),
        ?assert(Listed =:= [lists:nth(4, Grid), lists:nth(2, Grid)]),
        has(bartmachine:k_fold_cv(X, Y, With(#{grid => [#{k => 5}, #{num_trees => 10}]})), <<"same settings">>),
        {ok, #{predictions := [A, B]}} = bartmachine:k_fold_cv(X, Y, With(#{grid => #{q => [0.9, 0.99], nu => [3.0], alpha => [0.95]}, k_folds => 3})),
        ?assert(A =/= B),
        {ok, #{predictions := [P]}} = bartmachine:k_fold_cv(X, labels(Y), With(#{k_folds => 3})),
        ?assert(lists:all(fun(V) -> V >= 0 andalso V =< 1 end, P)),
        has(bartmachine:k_fold_cv(X, Y, With(#{k_folds => 1})), <<"num_folds">>),
        has(bartmachine:k_fold_cv(X, Y, With(#{folds_vec => [1, 2]})), <<"fold">>),
        %% fold labels are from 1
        {error, {invalid, _}} = bartmachine:k_fold_cv(X, Y, With(#{folds_vec => [F - 1 || F <- Folds]})),
        has(bartmachine:k_fold_cv(X, Y, With(#{grid => #{beta => [1]}})), <<"grid">>),

        {ok, #{p_value := PValue, fit := Fit, permuted_fits := Fits}} = bartmachine:cov_importance_test(X, Y, With(#{covariates => [x1], num_permutations => 19})),
        ?assert(abs(PValue - 0.05) < 1.0e-12 andalso Fit > 0.9 andalso length(Fits) =:= 19),
        {ok, #{p_value := PAll, fit := Wrong}} = bartmachine:cov_importance_test(X, labels(Y), With(#{num_permutations => 19})),
        ?assert(abs(PAll - 0.05) < 1.0e-12 andalso Wrong < 0.2),
        has(bartmachine:cov_importance_test(X, Y, With(#{covariates => [x9]})), <<"x9">>),
        has(bartmachine:cov_importance_test(X, Y, With(#{num_permutations => 0})), <<"permutation">>),

        Selection = #{num_replicates => 2, num_permutations => 19, num_trees => 10},
        {ok, Selected} = bartmachine:var_selection_by_permute(X, Y, With(Selection)),
        #{features := Features, inclusion := Inclusion, local := Local, global_max := Max, local_cutoffs := Cutoffs} = Selected,
        %% the alpha of the selection is not that of the prior, which goes into the map options
        {ok, #{inclusion := OtherPrior}} = bartmachine:var_selection_by_permute(X, Y, With(Selection#{options => #{alpha => 0.5}})),
        ?assertNotEqual(Inclusion, OtherPrior),
        ?assertEqual({ok, Selected}, bartmachine:var_selection_by_permute(X, Y, With(Selection#{alpha => 0.05, options => #{alpha => 0.95}}))),
        ?assertEqual([<<"x1">>, <<"x2">>, <<"group_a">>, <<"group_b">>, <<"group_c">>], Features),
        ?assert(abs(lists:sum(Inclusion) - 1) < 1.0e-9),
        ?assert(lists:member(<<"x1">>, Local) andalso not lists:member(<<"x2">>, Max)),
        ?assertEqual(Local, [F || {F, I, C} <- lists:zip3(Features, Inclusion, Cutoffs), I > C]),

        {ok, #{features := Features, shares := Shares, mean := Mean, sd := SD}} = bartmachine:investigate_var_importance(X, Y, With(#{num_replicates => 3})),
        ?assertEqual(bartmachine:investigate_var_importance(X, Y, (With(#{}))#{num_trees => 20}),  % R's defaults: 5 models of 20 trees
                     bartmachine:investigate_var_importance(X, Y, maps:remove(num_trees, With(#{})))),
        ?assertEqual({3, 5, 5, 5}, {length(Shares), length(hd(Shares)), length(Mean), length(SD)}),
        ?assert(abs(lists:sum(hd(Shares)) - 1) < 1.0e-9),
        {ok, #{mean := [[_, M12 | _], [M21 | _] | _]}} = bartmachine:interaction_investigator(X, Y, With(#{num_replicates => 3})),
        ?assert(M12 >= 0),
        ?assertEqual(nan, M21),
        Numbers = [{x1, element(2, hd(X))}, {x2, element(2, lists:nth(2, X))}],
        {ok, #{rmse := [R2, R10], in_sample := true}} = bartmachine:rmse_by_num_trees(Numbers, Y, With(#{num_trees => [2, 10], num_replicates => 3, in_sample => true})),
        ?assertEqual(bartmachine:rmse_by_num_trees(Numbers, Y, With(#{num_trees => [5, 10, 20, 30, 40, 50, 100, 150, 200], num_replicates => 4, holdout_share => 0.3})),
                     bartmachine:rmse_by_num_trees(Numbers, Y, maps:remove(num_trees, With(#{})))),
        has(bartmachine:rmse_by_num_trees(Numbers, Y, With(#{num_trees => 10})), <<"num_trees must be a list">>),
        ?assert(length(R2) =:= 3 andalso lists:all(fun(V) -> V > 0 end, R2 ++ R10)),
        {ok, #{rmse := [H2, _], in_sample := false}} = bartmachine:rmse_by_num_trees(Numbers, Y, With(#{num_trees => [2, 10], num_replicates => 3, holdout_share => 0.25})),
        ?assert(H2 =/= R2),
        has(bartmachine:rmse_by_num_trees(Numbers, Y, With(#{num_trees => []})), <<"number of trees">>)
    end).

wrong_arguments_test_() ->
    ?T(begin
        {X, Y} = data(),
        [has(bartmachine:bart_machine(X, Y, maps:merge(?SMALL, Change)), Part)
         || {Part, Change} <- [{<<"num_trees">>, #{num_trees => 0}}, {<<"alpha">>, #{alpha => 2}}, {<<"num_samples">>, #{num_samples => -1}},
                               {<<"cov_prior_vec">>, #{cov_prior_vec => [1.0]}}, {<<"x7">>, #{interaction_constraints => [[x7]]}},
                               {<<"groups">>, #{interaction_constraints => [x1]}}, {<<"no option">>, #{trees => 3}},
                               {<<"three">>, #{mh_prob_steps => [1, 2]}}, {<<"progress">>, #{progress => true}}, {<<"new_stop">>, #{stop => 1}}]],
        %% what the NIF itself refuses
        [?assertMatch({error, {invalid, _}}, bartmachine:bart_machine(X, Y, maps:merge(?SMALL, Change)))
         || Change <- [#{num_burn_in => 1 bsl 40}, #{num_trees => 1.5}, #{s_sq_y => mse}, #{seed => a}, #{sparse => 1}, #{k => k}]],
        has(bartmachine:bart_machine(X, tl(Y), ?SMALL), <<"119 rows">>),
        has(bartmachine:bart_machine(X, [nan | tl(Y)], ?SMALL), <<"missing">>),
        has(bartmachine:bart_machine(X, [], ?SMALL), <<"response">>),
        has(bartmachine:bart_machine(X, Y, []), <<"map">>),
        has(bartmachine:bart_machine([{<<"a", 0, "b">>, Y}], Y, ?SMALL), <<"zero byte">>)
    end).

%% Progress goes to a process as messages, and a flag stops a call
progress_and_stop_test_() ->
    ?T(begin
        {X, Y} = data(),
        {ok, Model} = bartmachine:bart_machine(X, Y, ?SMALL),
        {ok, With} = bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{progress => self()})),
        ?assert(bartmachine:to_binary(With) =:= bartmachine:to_binary(Model)),
        Self = self(),
        Shares = (fun Collect(Acc) -> receive {bartmachine_progress, Self, Share} -> Collect([Share | Acc]) after 0 -> Acc end end)([]),
        ?assert(Shares =/= [] andalso lists:all(fun(S) -> S >= 0 andalso S =< 1 end, Shares)),

        Long = maps:merge(?SMALL, #{num_samples => 1000000}),
        Flag = bartmachine:new_stop(),
        {ok, _} = timer:apply_after(200, bartmachine, stop, [Flag]),
        {Micros, Result} = timer:tc(fun() -> bartmachine:bart_machine(X, Y, Long#{stop => Flag}) end),
        ?assertEqual({error, interrupted}, Result),
        ?assert(Micros < 5000000),
        %% the flag stays raised, also for predictions, until it is lowered
        ?assertEqual({error, interrupted}, bartmachine:predict(Model, X, #{stop => Flag})),
        ?assertMatch({ok, _}, bartmachine:predict(Model, X)),
        ok = bartmachine:reset(Flag),
        ?assertMatch({ok, _}, bartmachine:predict(Model, X, #{stop => Flag})),
        [?assertEqual({error, interrupted}, F(X, Y, Long#{stop => Stopped}))
         || Stopped <- [begin S = bartmachine:new_stop(), ok = bartmachine:stop(S), S end],
            F <- [fun bartmachine:k_fold_cv/3, fun bartmachine:cov_importance_test/3, fun bartmachine:var_selection_by_permute/3,
                  fun bartmachine:investigate_var_importance/3, fun bartmachine:interaction_investigator/3]]
    end).

%% When the calling process dies, its fit ends: the dirty scheduler is free again long before the fit would be done
dying_caller_test_() ->
    ?T(begin
        {X, Y} = data(),
        %% fits that would run for minutes (1e6 samples: about 100 s on one core). Not more samples: a chain allocates its per-iteration
        %% records (about 22 bytes an iteration) before it first looks for an interrupt, so 1e8 samples made each fit write 1.5 GB that no
        %% stop could cut short, 18 GB or more for the 12 fits, and that took seconds after the kill, more under load
        Fits = [spawn(fun() -> bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{num_samples => 1000000})) end)
                || _ <- lists:seq(1, erlang:system_info(dirty_cpu_schedulers))],
        timer:sleep(300),
        [exit(Pid, kill) || Pid <- Fits],
        %% every dirty CPU scheduler was busy; a call gets one only when the fits have stopped (idle: about 30 ms in all)
        {Micros, {ok, _}} = timer:tc(fun() -> bartmachine:bart_machine(X, Y, ?SMALL) end),
        ?assert(Micros < 10000000),
        %% a flag whose maker dies is raised too
        Parent = self(),
        Maker = spawn(fun() -> Parent ! {flag, bartmachine:new_stop()}, receive stop -> ok end end),
        Flag = receive {flag, F} -> F end,
        {ok, Model} = bartmachine:bart_machine(X, Y, ?SMALL),
        ?assertMatch({ok, _}, bartmachine:predict(Model, X, #{stop => Flag})),
        exit(Maker, kill),
        timer:sleep(100),
        ?assertEqual({error, interrupted}, bartmachine:predict(Model, X, #{stop => Flag}))
    end).

%% Models are used by many processes at once, and freed by the garbage collector
processes_test_() ->
    ?T(begin
        {X, Y} = data(),
        {ok, Model} = bartmachine:bart_machine(X, Y, ?SMALL),
        {ok, Expected} = bartmachine:predict(Model, X),
        Parent = self(),
        Pids = [spawn_link(fun() ->
                    Ok = lists:all(fun(_) ->
                             bartmachine:predict(Model, X) =:= {ok, Expected} andalso
                             element(1, binary:match(message(bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{num_trees => 0}))), <<"num_trees">>)) >= 0
                         end, lists:seq(1, 10)),
                    Parent ! {self(), Ok}
                end) || _ <- lists:seq(1, 4)],
        [receive {Pid, Ok} -> ?assert(Ok) end || Pid <- Pids],
        [begin {ok, _} = bartmachine:bart_machine(X, Y, maps:merge(?SMALL, #{num_trees => 2, num_burn_in => 1, num_samples => 2})), erlang:garbage_collect() end
         || _ <- lists:seq(1, 50)],
        ?assertMatch({ok, _}, bartmachine:predict(Model, X))
    end).

%% Every figure once, in its forms
plots_test_() ->
    ?T(begin
        {[{x1, X1}, {x2, X2}, _], Y} = data(),
        X = [{x1, X1}, {x2, X2}],
        Opts = maps:merge(?SMALL, #{num_burn_in => 40}),
        {ok, Model} = bartmachine:bart_machine(X, Y, Opts),
        {ok, Fitted} = bartmachine:predict(Model, X),
        Residuals = [A - B || {A, B} <- lists:zip(Y, Fitted)],
        {ok, {W, P}} = bartmachine:shapiro_wilk(Residuals),
        ?assert(W > 0.5 andalso W =< 1 andalso P >= 0 andalso P =< 1),
        ?assertMatch({error, {invalid, _}}, bartmachine:shapiro_wilk([1.0, 2.0])),
        {ok, Credible} = bartmachine:calc_credible_intervals(Model, X, #{conf_level => 0.9}),
        {ok, Future} = bartmachine:calc_prediction_intervals(Model, X),
        {ok, Inclusion} = bartmachine:investigate_var_importance(X, Y, Opts#{num_replicates => 3}),
        {ok, Pairs} = bartmachine:interaction_investigator(X, Y, Opts#{num_replicates => 3}),
        Values = [0.1, 0.5, 0.9],
        {ok, #{figure := Dependence}} = bartmachine:pd_plot(Model, X, x1, Values),
        {ok, #{sigsqs := SigSqs, mh_acceptance := Acceptance, num_nodes := Nodes, tree_depths := Depths}} = bartmachine:plot_convergence_diagnostics(Model),
        {ok, RMSE} = bartmachine:rmse_by_num_trees(X, Y, Opts#{num_trees => [2, 10], num_replicates => 3}),
        {ok, Test} = bartmachine:cov_importance_test(X, Y, Opts#{covariates => [x1], num_permutations => 19}),
        {ok, Selected} = bartmachine:var_selection_by_permute(X, Y, Opts#{num_replicates => 2, num_permutations => 19, num_trees => 10}),
        Figures = [bartmachine:plot_check_assumption_error_normality(Residuals), bartmachine:plot_check_assumption_homoskedasticity(Fitted, Residuals, fitted),
                   bartmachine:plot_check_assumption_homoskedasticity(Y, Residuals, response), {ok, SigSqs}, {ok, Acceptance},
                   {ok, Nodes}, {ok, Depths}, bartmachine:plot_sigsqs_histogram(Model, #{}),
                   bartmachine:plot_sigsqs_histogram(Model, #{sigma => true, conf_level => 0.9}), bartmachine:plot_y_vs_yhat(Y, Fitted, #{}),
                   bartmachine:plot_y_vs_yhat(Y, Fitted, #{intervals => Credible, conf_level => 0.9}),
                   bartmachine:plot_y_vs_yhat(Y, Fitted, #{intervals => Future, kind => prediction, in_sample => false}),
                   bartmachine:plot_investigate_var_importance(Inclusion, #{}), bartmachine:plot_interaction_investigator(Pairs, #{num_var_plot => 3}),
                   {ok, Dependence}, bartmachine:plot_rmse_by_num_trees(RMSE),
                   bartmachine:plot_cov_importance_test(Test, #{num_rows => ?N}), bartmachine:plot_var_selection_by_permute(Selected, #{})],
        ?assertEqual(18, length(Figures)),
        [begin
             {ok, Figure} = Result,
             {ok, Json} = bartmachine:figure_json(Figure),
             ?assertMatch(<<"{\"panels\"", _/binary>>, Json),
             Size = #{width => 400, height => 300},
             {ok, Pixels} = bartmachine:figure_rgba(Figure, Size),
             ?assertEqual(400 * 300 * 4, byte_size(Pixels)),
             ?assert(length(lists:usort([Red || <<Red, _, _, _>> <= Pixels])) > 1),
             ?assert(bartmachine:figure_rgba(Figure, Size#{scale => 2}) =/= {ok, Pixels}),
             {ok, Stored} = bartmachine:figure_png(Figure, Size#{compress => false}),
             {ok, Compressed} = bartmachine:figure_png(Figure, Size),
             ?assertMatch(<<137, "PNG\r\n", 26, "\n", _/binary>>, Stored),
             ?assert(byte_size(Compressed) < byte_size(Stored) div 4),
             ?assertEqual(Pixels, pixels_of_png(Compressed, 400)),
             ?assertMatch({error, {invalid, _}}, bartmachine:figure_rgba(Figure, #{width => 0})),
             ?assertMatch({error, {invalid, _}}, bartmachine:figure_png(Figure, #{size => 3}))
         end || Result <- Figures],
        %% what cannot be drawn
        {ok, Bytes} = bartmachine:to_binary(Model),
        {ok, Loaded} = bartmachine:from_binary(Bytes),
        [?assertMatch({error, {invalid, _}}, bartmachine:plot_convergence_diagnostics(Loaded, Asked))
         || Asked <- [#{}, #{plots => [sigsqs]}, #{plots => [mh_acceptance]}, #{plots => [nodes]}, #{plots => num_nodes}]],
        {ok, OfLoaded} = bartmachine:plot_convergence_diagnostics(Loaded, #{plots => [tree_depths, num_nodes]}),
        ?assertEqual([num_nodes, tree_depths], lists:sort(maps:keys(OfLoaded))),
        {ok, Classifier} = bartmachine:bart_machine(X, labels(Y), Opts),
        {ok, OfClasses} = bartmachine:plot_convergence_diagnostics(Classifier),
        ?assertEqual([mh_acceptance, num_nodes, tree_depths], lists:sort(maps:keys(OfClasses))),
        ?assertMatch({error, {invalid, _}}, bartmachine:plot_check_assumption_homoskedasticity(Fitted, tl(Residuals), fitted)),
        ?assertMatch({error, {invalid, _}}, bartmachine:plot_y_vs_yhat(Y, tl(Fitted), #{})),
        ?assertMatch({error, {invalid, _}}, bartmachine:plot_y_vs_yhat(Y, Fitted, #{intervals => tl(Credible)})),
        ?assertMatch({error, {invalid, _}}, bartmachine:plot_investigate_var_importance(Inclusion#{mean := [0.5]}, #{})),
        ?assertMatch({error, {invalid, _}}, bartmachine:plot_cov_importance_test(Test, #{})),
        ?assertMatch({error, {invalid, _}}, bartmachine:plot_convergence_diagnostics(not_a_model))
    end).

%% The pixels of a PNG file as figure_png/2 writes it: one IDAT chunk, rows without a filter
pixels_of_png(<<_:8/binary, 13:32, "IHDR", _:13/binary, _:32, Length:32, "IDAT", Data:Length/binary, _/binary>>, Width) ->
    Row = 4 * Width,
    << <<Line/binary>> || <<0, Line:Row/binary>> <= zlib:uncompress(Data) >>.
