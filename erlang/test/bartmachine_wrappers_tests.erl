-module(bartmachine_wrappers_tests).
-include_lib("eunit/include/eunit.hrl").
-export([file/1, lines/1, csv/1, nums/1, option/2]).

%% The models built on the fits against bindings/reference/wrappers: fitted, the bytes of <kind>.bart; loaded, every number of
%% <kind>_predictions.txt, exactly. And version 1 and 2 of the model file of bindings/reference.


reference_dir() ->
    %% eunit runs from _build/test/lib/bartmachine/test or from the source: find the folder upwards
    find(filename:absname(filename:dirname(code:which(?MODULE))), 8).
find(_, 0) -> error(no_reference);
find(Dir, K) ->
    Candidate = filename:join([Dir, "bindings", "reference"]),
    case filelib:is_dir(Candidate) of
        true -> Candidate;
        false -> find(filename:dirname(Dir), K - 1)
    end.
file(Parts) -> filename:join([reference_dir() | Parts]).

lines(Path) ->
    {ok, Bin} = file:read_file(Path),
    [L || L <- binary:split(Bin, <<"\n">>, [global]), L =/= <<>>].

%% the columns of a CSV file by name, as binaries
csv(Path) ->
    [Header | Rows] = lines(Path),
    Names = binary:split(Header, <<",">>, [global]),
    Fields = [binary:split(R, <<",">>, [global]) || R <- Rows],
    maps:from_list([{Name, [lists:nth(J, F) || F <- Fields]} || {J, Name} <- lists:zip(lists:seq(1, length(Names)), Names)]).

num(B) ->
    case B of
        <<"inf">> -> infinity;
        <<"-inf">> -> neg_infinity;
        _ ->
            %% the files write 1e-05, 7.0 or %.17g; Erlang reads floats with a point only: binary_to_float is exact (strtod)
            Fixed = case binary:match(B, <<".">>) of
                        nomatch ->
                            case binary:split(B, <<"e">>) of
                                [M, E] -> <<M/binary, ".0e", E/binary>>;
                                [M] -> <<M/binary, ".0">>
                            end;
                        _ -> B
                    end,
            binary_to_float(Fixed)
    end.
nums(Bs) -> [num(B) || B <- Bs].
ints(Bs) -> [binary_to_integer(B) || B <- Bs].

data() ->
    D = csv(file(["wrappers", "data.csv"])),
    N = length(maps:get(<<"x1">>, D)),
    E = csv(file(["wrappers", "event_times.csv"])),
    Pairs = lists:zip(ints(maps:get(<<"subject">>, E)), nums(maps:get(<<"time">>, E))),
    Histories = [[T || {S, T} <- Pairs, S =:= I] || I <- lists:seq(1, N)],
    {D, Histories}.

rows(D, From, To) ->
    Take = fun(L) -> lists:sublist(L, From, To - From + 1) end,
    [{x1, nums(Take(maps:get(<<"x1">>, D)))}, {x2, nums(Take(maps:get(<<"x2">>, D)))}, {g, Take(maps:get(<<"g">>, D))}].

%% options.txt: the settings of bart_options, and num_time_points for survival and competing risks
settings() ->
    lists:foldl(fun(Line, {O, T}) ->
                    [Key, Rest] = binary:split(Line, <<"=">>),
                    [V | _] = binary:split(Rest, <<" ">>),
                    case Key of
                        <<"num_time_points">> -> {O, binary_to_integer(V)};
                        _ -> {K, Value} = option(Key, binary_to_integer(V)), {O#{K => Value}, T}
                    end
                end, {#{}, 0}, lines(file(["wrappers", "options.txt"]))).

kinds() -> [causal, survival, competing_risks, recurrent, hurdle].

fit(D, H, Kind, Threads) ->
    {O0, TimePoints} = settings(),
    O = O0#{num_threads => Threads},
    X = rows(D, 1, length(maps:get(<<"x1">>, D))),
    Time = nums(maps:get(<<"time">>, D)),
    case Kind of
        causal -> bartmachine:bart_machine_causal(X, nums(maps:get(<<"treatment">>, D)), nums(maps:get(<<"y">>, D)), O);
        survival -> bartmachine:bart_machine_survival(X, Time, ints(maps:get(<<"event">>, D)), O#{num_time_points => TimePoints});
        competing_risks -> bartmachine:bart_machine_competing_risks(X, Time, ints(maps:get(<<"cause">>, D)), O#{num_time_points => TimePoints});
        recurrent -> bartmachine:bart_machine_recurrent(X, H, nums(maps:get(<<"end_time">>, D)), O);
        hurdle -> bartmachine:bart_machine_hurdle(X, nums(maps:get(<<"y_hurdle">>, D)), O)
    end.

%% back to the engine's order: a matrix (a list of rows) column by column
flat([First | _] = Rows) when is_list(First) -> lists:append(transpose(Rows));
flat(Values) -> Values.
transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% what <kind>_predictions.txt holds, computed with the model, in the file's order of names
predictions(D, H, Kind, W, Names) ->
    First = rows(D, 1, 10),
    Parts = case Kind of
                causal -> [{<<"effects">>, bartmachine:predict(W, First, #{})}];
                hurdle -> [{<<"hurdle">>, bartmachine:predict(W, First, #{})}];
                recurrent ->
                    [{<<"recurrent">>, bartmachine:predict(W, First, lists:sublist(H, 10), lists:sublist(nums(maps:get(<<"end_time">>, D)), 10), #{})}];
                _ -> [{<<"curves">>, bartmachine:predict(W, First, #{})},
                      {<<"hazard_ratio">>, bartmachine:bart_machine_hazard_ratio(W, First, rows(D, 11, 20), #{})}]
            end,
    All = maps:from_list([{<<What/binary, ".", (atom_to_binary(K))/binary>>, flat(V)} || {What, {ok, R}} <- Parts, {K, V} <- maps:to_list(R)]),
    length(Names) =:= map_size(All) orelse error({names, Names, maps:keys(All)}),
    [{Name, maps:get(Name, All)} || Name <- Names].

%% the file numbers the subjects from 0 (the engine's), this package from 1
expected(Kind) ->
    [begin
         [Name | Values] = binary:split(L, <<" ">>, [global, trim_all]),
         {Name, case Name of <<"recurrent.record_subject">> -> [V + 1 || V <- nums(Values)]; _ -> nums(Values) end}
     end || L <- lines(file(["wrappers", atom_to_list(Kind) ++ "_predictions.txt"]))].

bytes(Kind) -> {ok, B} = file:read_file(file(["wrappers", atom_to_list(Kind) ++ ".bart"])), B.

fitted_bytes_test_() ->
    {timeout, 600, fun() ->
        {D, H} = data(),
        [begin
             {ok, W} = fit(D, H, Kind, 1),
             ?assertEqual(Kind, bartmachine:kind(W)),
             ?assert(bartmachine:to_binary(W) =:= {ok, bytes(Kind)}),
             ?assertEqual(file:read_file(file(["wrappers", "summary_" ++ atom_to_list(Kind) ++ "_fit.txt"])), bartmachine:summary(W)),
             {ok, Fitted} = bartmachine:fit_results(W),
             ?assertEqual(Kind =:= hurdle, map_size(Fitted) =:= 0),
             %% the subjects of the person-time records from 1: the first training row first, the last 80
             case maps:find(record_subject, Fitted) of
                 {ok, Subjects} -> ?assertEqual({1, 80}, {round(hd(Subjects)), round(lists:max(Subjects))});
                 error -> ok
             end
         end || Kind <- kinds()],
        %% 4 threads give the same
        [begin
             {ok, W} = fit(D, H, Kind, 4),
             ?assert(bartmachine:to_binary(W) =:= {ok, bytes(Kind)}),
             Want = expected(Kind),
             ?assert(predictions(D, H, Kind, W, [N || {N, _} <- Want]) =:= Want)
         end || Kind <- [causal, competing_risks, recurrent]]
    end}.

loaded_predictions_test_() ->
    {timeout, 600, fun() ->
        {D, H} = data(),
        Roles = #{causal => [<<"outcome">>, <<"propensity">>], survival => [<<"event_1">>], competing_risks => [<<"event_1">>, <<"event_2">>],
                  recurrent => [<<"intensity">>], hurdle => [<<"zero">>, <<"positive">>]},
        [begin
             Path = file(["wrappers", atom_to_list(Kind) ++ ".bart"]),
             ?assertEqual({ok, Kind}, bartmachine:kind_of(bytes(Kind))),
             {ok, W} = bartmachine:bart_machine_load(Path),
             Want = expected(Kind),
             Got = predictions(D, H, Kind, W, [N || {N, _} <- Want]),
             [?assert({N, G} =:= {N, E}) || {{N, G}, {N, E}} <- lists:zip(Got, Want)],
             ?assert(bartmachine:to_binary(W) =:= {ok, bytes(Kind)}),
             ?assertEqual({ok, #{}}, bartmachine:fit_results(W)),
             {ok, #{roles := R, features := F, columns := C, num_samples := 100, use_missing_data := false}} = bartmachine:wrapper_info(W),
             ?assertEqual(maps:get(Kind, Roles), [Name || {Name, 10} <- R]),
             ?assertEqual([<<"x1">>, <<"x2">>, <<"g_a">>, <<"g_b">>, <<"g_c">>], F),
             ?assertEqual([{<<"x1">>, []}, {<<"x2">>, []}, {<<"g">>, [<<"a">>, <<"b">>, <<"c">>]}], C),
             ?assertEqual(file:read_file(file(["wrappers", "summary_" ++ atom_to_list(Kind) ++ "_loaded.txt"])), bartmachine:summary(W)),
             ?assertMatch({error, {invalid, _}}, bartmachine:summary(W, #{prob_rule_class => 0.5})),
             {ok, S} = bartmachine:summary_values(W),
             ?assert(maps:is_key(conf_level, S)),
             Kind =:= causal andalso ?assertEqual([4, 4, 4], [length(Row) || Row <- maps:get(estimates, S)])
         end || Kind <- kinds()]
    end}.

versions_test_() ->
    {timeout, 600, fun() ->
        [begin
             {ok, V1} = file:read_file(file([Name, "model_v1.bart"])),
             {ok, V2} = file:read_file(file([Name, "model.bart"])),
             {ok, First} = bartmachine:bart_machine_load(file([Name, "model_v1.bart"])),
             %% versions 1 and 2 have no names of classes
             {Old, Without} = case Name of
                                  "regression" -> {First, V2};
                                  "classification" ->
                                      {ok, Named} = bartmachine:set_classes(First, <<"0">>, <<"1">>),
                                      {ok, Plain} = file:read_file(file([Name, "model_v2.bart"])),
                                      {Named, Plain}
                              end,
             D = csv(file([Name, "data.csv"])),
             X = [{x1, [num_or_nan(V) || V <- maps:get(<<"x1">>, D)]}, {x2, [num_or_nan(V) || V <- maps:get(<<"x2">>, D)]},
                  {group, [case G of <<>> -> nil; _ -> G end || G <- maps:get(<<"group">>, D)]}],
             P = csv(file([Name, "predictions.csv"])),
             ?assert(bartmachine:predict(Old, X) =:= {ok, nums(maps:get(<<"mean">>, P))}),
             ?assert(bartmachine:to_binary(Old) =:= {ok, V2}),
             ?assert(bartmachine:to_binary(Old, 2) =:= {ok, Without}),
             ?assert(bartmachine:to_binary(Old, 1) =:= {ok, V1}),
             ?assertMatch({error, {invalid, _}}, bartmachine:to_binary(Old, 7)),
             {ok, Any} = bartmachine:from_binary(V1),
             ?assertEqual(Name, atom_to_list(bartmachine:kind(Any)))
         end || Name <- ["regression", "classification"]],
        {ok, Reg} = file:read_file(file(["regression", "model.bart"])),
        ?assertMatch({error, _}, bartmachine:from_binary(<<"something else">>)),
        ?assertMatch({error, _}, bartmachine:from_binary(not_a_binary)),
        ?assertMatch({error, _}, bartmachine:kind_of(<<"something else">>)),
        ?assertMatch({ok, _}, bartmachine:from_binary(Reg))
    end}.

num_or_nan(<<>>) -> nan;
num_or_nan(B) -> num(B).

refusals_test_() ->
    {timeout, 600, fun() ->
        {D, _} = data(),
        {O, _} = settings(),
        X = rows(D, 1, 80),
        First = rows(D, 1, 10),
        Time = nums(maps:get(<<"time">>, D)),
        YH = nums(maps:get(<<"y_hurdle">>, D)),
        {ok, Hurdle} = bartmachine:from_binary(bytes(hurdle)),
        {ok, Survival} = bartmachine:from_binary(bytes(survival)),
        Invalid = fun(R) -> ?assertMatch({error, {invalid, _}}, R) end,
        %% what is asked of a model of another kind
        {ok, Recurrent} = bartmachine:from_binary(bytes(recurrent)),
        {ok, Causal} = bartmachine:from_binary(bytes(causal)),
        Invalid(bartmachine:predict(Hurdle, First, #{rmst_horizon => 1})),
        Invalid(bartmachine:predict(Survival, First, #{keep_draws => true})),
        Invalid(bartmachine:predict(Causal, First, #{rmst_horizon => 1})),
        Invalid(bartmachine:predict(Recurrent, First)),
        Invalid(bartmachine:predict(Survival, First, [[] || _ <- lists:seq(1, 10)], [5 || _ <- lists:seq(1, 10)], #{})),
        Invalid(bartmachine:bart_machine_hazard_ratio(Causal, First, First, #{})),
        X1 = nums(maps:get(<<"x1">>, D)),
        Invalid(bartmachine:bart_machine_hurdle(lists:keyreplace(x1, 1, X, {x1, [nan | tl(X1)]}), YH, O)),
        Invalid(bartmachine:bart_machine_hurdle(X, YH, O#{conf_level => 1.5})),
        Invalid(bartmachine:bart_machine_hurdle(X, YH, O#{num_trees => 0})),
        Invalid(bartmachine:bart_machine_hurdle(X, YH, O#{no_such_option => 1})),
        Invalid(bartmachine:bart_machine_survival(X, Time, ints(maps:get(<<"cause">>, D)), O)),
        Invalid(bartmachine:bart_machine_competing_risks(X, Time, ints(maps:get(<<"event">>, D)), O)),
        Invalid(bartmachine:bart_machine_hurdle(X, lists:sublist(YH, 10), O)),
        Invalid(bartmachine:bart_machine_causal(X, nums(maps:get(<<"y">>, D)), nums(maps:get(<<"y">>, D)), O)),
        Invalid(bartmachine:bart_machine_hurdle(X, YH, O#{added_weights => [1.0]})),
        Invalid(bartmachine:bart_machine_causal(X, nums(maps:get(<<"treatment">>, D)), nums(maps:get(<<"y">>, D)), O#{propensity => perhaps})),
        Invalid(bartmachine:predict(Hurdle, [{x1, [0.5]}], #{})),
        Invalid(bartmachine:bart_machine_hazard_ratio(Survival, First, First, #{event => 2})),
        %% a flag that is raised stops a fit
        Flag = bartmachine:new_stop(),
        bartmachine:stop(Flag),
        ?assertEqual({error, interrupted}, bartmachine:bart_machine_hurdle(X, YH, O#{stop => Flag}))
    end}.

%% off by default for causal effects only
sparse_default_test_() ->
    {timeout, 600, fun() ->
        {D, _} = data(),
        {Given, _} = settings(),
        O = maps:remove(sparse, Given),
        X = rows(D, 1, 80),
        Column = fun(Name) -> nums(maps:get(Name, D)) end,
        Bytes = fun(Kind, More) ->
                    {ok, M} = case Kind of
                                  causal -> bartmachine:bart_machine_causal(X, Column(<<"treatment">>), Column(<<"y">>), maps:merge(O, More));
                                  hurdle -> bartmachine:bart_machine_hurdle(X, Column(<<"y_hurdle">>), maps:merge(O, More))
                              end,
                    {ok, Binary} = bartmachine:to_binary(M),
                    Binary
                end,
        ?assertEqual(undefined, maps:get(sparse, bartmachine:default_options())),
        [begin
             {ok, Reference} = file:read_file(file(["wrappers", File])),
             ?assert(Bytes(Kind, #{sparse => true}) =:= Reference),
             ?assert(Bytes(Kind, #{}) =:= Bytes(Kind, #{sparse => ByDefault})),
             ?assert(Bytes(Kind, #{sparse => undefined}) =:= Bytes(Kind, #{})),
             ?assert(Bytes(Kind, #{}) =/= Bytes(Kind, #{sparse => not ByDefault}))
         end || {Kind, File, ByDefault} <- [{causal, "causal.bart", false}, {hurdle, "hurdle.bart", true}]]
    end}.

sparse_covariates_only_test_() ->
    {timeout, 600, fun() ->
        {D, H} = data(),
        {O, _} = settings(),
        Fit = fun(More) ->
                  bartmachine:bart_machine_causal(rows(D, 1, 80), nums(maps:get(<<"treatment">>, D)), nums(maps:get(<<"y">>, D)),
                                                  maps:merge(O#{sparse_covariates_only => true}, More))
              end,
        Want = bytes(causal_sparse_x),
        [begin {ok, M} = Fit(#{num_threads => T}), ?assert(bartmachine:to_binary(M) =:= {ok, Want}) end || T <- [1, 4]],
        {ok, Loaded} = bartmachine:from_binary(Want),
        Expected = expected(causal_sparse_x),
        ?assert(predictions(D, H, causal, Loaded, [N || {N, _} <- Expected]) =:= Expected),
        {ok, Unset} = Fit(#{sparse => undefined}),  % sparse need not be given
        ?assert(bartmachine:to_binary(Unset) =:= {ok, Want}),
        {error, {invalid, Contradiction}} = Fit(#{sparse => false}),
        ?assertNotEqual(nomatch, string:find(Contradiction, "cannot be combined with sparse = FALSE")),
        {error, {invalid, Weights}} = Fit(#{cov_prior_vec => [1, 1, 1], added_weights => [1, 1]}),
        ?assertNotEqual(nomatch, string:find(Weights, "of the covariates only")),
        ?assertMatch(#{sparse_covariates_only := false}, bartmachine:default_wrapper_options())
    end}.

options_test_() ->
    {timeout, 600, fun() ->
        {D, _} = data(),
        {O, _} = settings(),
        X = rows(D, 1, 80),
        YH = nums(maps:get(<<"y_hurdle">>, D)),
        {ok, Usual} = bartmachine:bart_machine_hurdle(X, YH, O),
        {ok, Raw} = bartmachine:bart_machine_hurdle(X, YH, O#{log_transform => false}),
        ?assertNotEqual(bartmachine:to_binary(Usual), bartmachine:to_binary(Raw)),
        {ok, S} = bartmachine:bart_machine_survival(X, nums(maps:get(<<"time">>, D)), ints(maps:get(<<"event">>, D)),
                                           O#{cov_prior_vec => [1, 1, 2], added_weights => [3.0], interaction_constraints => [[x1, time], [x2, g]],
                                              num_time_points => 5}),
        {ok, #{times := Times}} = bartmachine:summary_values(S),
        ?assertEqual(5, length(Times)),
        {ok, C} = bartmachine:bart_machine_causal(X, nums(maps:get(<<"treatment">>, D)), nums(maps:get(<<"y">>, D)),
                                         O#{propensity => false, overlap_rule => chisq, exclude_flagged => true}),
        ?assertMatch({ok, #{roles := [_]}}, bartmachine:wrapper_info(C)),
        ?assertMatch(#{propensity := true}, bartmachine:default_wrapper_options()),
        {ok, Given} = bartmachine:bart_machine_causal(X, nums(maps:get(<<"treatment">>, D)), nums(maps:get(<<"y">>, D)), O#{propensity => [0.5 || _ <- YH]}),
        ?assertMatch({ok, #{cate_mean := [_, _]}}, bartmachine:predict(Given, rows(D, 1, 2), #{new_propensity => [0.5, 0.5]})),
        ?assertMatch({error, {invalid, _}}, bartmachine:predict(Given, rows(D, 1, 2), #{new_propensity => [0.5]})),
        {ok, _} = bartmachine:bart_machine_hurdle(X, YH, O#{progress => self()}),
        ?assert(receive {bartmachine_progress, _, _} -> true after 0 -> false end),
        {ok, #{predictive_draws := Draws}} = bartmachine:predict(Usual, rows(D, 1, 5), #{conf_level => 0.9, seed => 3, keep_draws => true}),
        ?assertEqual([100, 100, 100, 100, 100], [length(R) || R <- Draws])
    end}.

%% a covariate with the name of a column that the model adds: another name in the trees, and a warning
renamed_test_() ->
    {timeout, 600, fun() ->
        {D, H} = data(),
        Few = #{num_trees => 5, num_burn_in => 10, num_samples => 20, num_chains => 1, seed => 2},
        Of = fun(Name) -> nums(maps:get(Name, D)) end,
        {Time, Event, Treatment, Y, End} = {Of(<<"time">>), ints(maps:get(<<"event">>, D)), Of(<<"treatment">>), Of(<<"y">>), Of(<<"end_time">>)},
        Named = fun(Name, N) -> [{Name, lists:sublist(Of(<<"x1">>), N)}, {x2, lists:sublist(Of(<<"x2">>), N)}] end,
        Warned = fun bartmachine_extended_tests:warned/1,
        [begin
             Draws = fun(M, As) -> {ok, #{Result := R}} = Predict(M, Named(As, 5)), R end,
             {[Said], {ok, Model}} = Warned(fun() -> Build(Named(Name, 80), Few) end),
             Called = iolist_to_binary(io_lib:format("\"~s\" is called \"x_~s\"", [Name, Name])),
             ?assertNotEqual(nomatch, string:find(Said, Called)),
             {[], {ok, Plain}} = Warned(fun() -> Build(Named(x1, 80), Few) end),
             ?assertEqual(Draws(Plain, x1), Draws(Model, Name)),  % the name changes nothing but the name
             {[], {ok, Building}} = Warned(fun() -> Build(Named(Name, 80), Few#{wait => false}) end),
             {[Said], {ok, Background}} = Warned(fun() -> bartmachine:bart_machine_wait(Building) end),
             {ok, Bytes} = bartmachine:to_binary(Model),
             ?assertEqual({ok, Bytes}, bartmachine:to_binary(Background)),
             {[], {ok, Loaded}} = Warned(fun() -> bartmachine:from_binary(Bytes) end),
             ?assertEqual(Draws(Model, Name), Draws(Loaded, Name))
         end || {Name, Result, Build, Predict} <- [
             {treatment, cate_draws, fun(X, O) -> bartmachine:bart_machine_causal(X, Treatment, Y, O) end, fun bartmachine:predict/2},
             {time, survival_mean, fun(X, O) -> bartmachine:bart_machine_survival(X, Time, Event, O) end, fun bartmachine:predict/2},
             {time_since, expected_mean, fun(X, O) -> bartmachine:bart_machine_recurrent(X, H, End, O) end,
              fun(M, X) -> bartmachine:predict(M, X, lists:sublist(H, 5), lists:sublist(End, 5), #{}) end},
             {propensity, cate_draws, fun(X, O) -> bartmachine:bart_machine_bcf(X, Treatment, Y, O#{num_effect_trees => 3}) end,
              fun(M, X) -> bartmachine:bcf_effects(M, X, #{}) end}]],
        Fit = fun(Groups) -> bartmachine:bart_machine_survival(Named(time, 80), Time, Event, Few#{num_trees => 20, interaction_constraints => Groups}) end,
        Grouped = fun(Groups) -> {[_], {ok, M}} = Warned(fun() -> Fit(Groups) end), {ok, B} = bartmachine:to_binary(M), B end,
        ?assertEqual(Grouped([[1], [2, 3]]), Grouped([[time], [x2, 3]])),  % the name is the covariate, and 3 the time that the model adds
        ?assertNotEqual(Grouped([[1], [2, 3]]), Grouped([[3], [2, 1]])),
        ?assertMatch({error, {invalid, <<"interaction_constraints: there is no column 4">>}}, Fit([[4]]))
    end}.

%% options.txt names the options as bart.h does: sparse 0/1, sample_k -1 (the engine's default), 0 or 1
option(<<"sparse">>, V) -> {sparse, V =/= 0};
option(<<"sample_k">>, -1) -> {sample_k, undefined};
option(<<"sample_k">>, V) -> {sample_k, V =/= 0};
option(Key, V) -> {binary_to_atom(Key, utf8), V}.
