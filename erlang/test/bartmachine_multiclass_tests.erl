-module(bartmachine_multiclass_tests).
-include_lib("eunit/include/eunit.hrl").

%% Multiclass classification against bindings/reference/multiclass: fitted, the bytes of <method>.bart and the fit results of
%% <method>_predictions.txt; loaded, the probabilities, their draws and intervals, exactly. Helpers of bartmachine_wrappers_tests.

file(Parts) -> bartmachine_wrappers_tests:file(["multiclass" | Parts]).
lines(Path) -> bartmachine_wrappers_tests:lines(Path).
nums(Bs) -> bartmachine_wrappers_tests:nums(Bs).

methods() -> [sequential, probit_independent, probit].

data() ->
    D = bartmachine_wrappers_tests:csv(file(["data.csv"])),
    {D, maps:get(<<"y">>, D)}.
rows(D, To) ->
    Take = fun(L) -> lists:sublist(L, To) end,
    [{x1, nums(Take(maps:get(<<"x1">>, D)))}, {x2, nums(Take(maps:get(<<"x2">>, D)))}, {g, Take(maps:get(<<"g">>, D))}].

%% options.txt: the settings, and the class order and reference class of the methods
settings(Method) ->
    lists:foldl(fun(Line, O) ->
                    case binary:split(Line, <<"=">>) of
                        [Key, V] -> {K, Value} = bartmachine_wrappers_tests:option(Key, binary_to_integer(V)), O#{K => Value};
                        [_] ->
                            case {Method, Line} of
                                {sequential, <<"sequential: class_order ", Rest/binary>>} ->
                                    O#{multiclass_method => sequential, class_order => binary:split(Rest, <<", ">>, [global])};
                                {probit, <<"probit: reference_class ", Rest/binary>>} -> O#{multiclass_method => probit, reference_class => Rest};
                                _ -> O
                            end
                    end
                end, #{}, lines(file(["options.txt"]))).

expected(Method) ->
    maps:from_list([begin [Name | Values] = binary:split(L, <<" ">>, [global, trim_all]), {Name, nums(Values)} end
                    || L <- lines(file([atom_to_list(Method) ++ "_predictions.txt"]))]).

bytes(Method) -> {ok, B} = file:read_file(file([atom_to_list(Method) ++ ".bart"])), B.

flat([First | _] = Rows) when is_list(First) -> lists:append(transpose(Rows));
flat(V) -> V.
transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

fitted_test_() ->
    {timeout, 600, fun() ->
        {D, Y} = data(),
        X = rows(D, length(Y)),
        [begin
             Want = expected(Method),
             [begin
                  {ok, M} = bartmachine:bart_machine_multiclass(X, Y, (settings(Method))#{num_threads => Threads}),
                  ?assert(bartmachine:to_binary(M) =:= {ok, bytes(Method)}),
                  Mask = fun(Text) -> re:replace(Text, "built in [0-9.]+ (secs|mins)", "built in TIME", [{return, binary}]) end,
                  {ok, Printed} = file:read_file(file(["summary_" ++ atom_to_list(Method) ++ "_fit.txt"])),
                  {ok, Summary} = bartmachine:summary(M),
                  ?assertEqual(Mask(Printed), Mask(Summary)),
                  {ok, Fit} = bartmachine:multiclass_fit_results(M),
                  [?assert({K, flat(maps:get(K, Fit))} =:= {K, maps:get(<<"fit.", (atom_to_binary(K))/binary>>, Want)})
                   || K <- [p_hat_train, counts, misclassified, brier, log_loss]],
                  {ok, #{brier := Brier}} = bartmachine:multiclass_errors(M, Y, maps:get(p_hat_train, Fit)),
                  ?assert(Brier =:= maps:get(<<"fit.brier">>, Want))
              end || Threads <- [1, 4]]
         end || Method <- methods()],
        %% bart_machine/3 makes a multiclass model of three classes, with the default method
        {ok, Plain} = bartmachine:bart_machine(X, Y, settings(probit_independent)),
        ?assertEqual(multiclass_probit_independent, bartmachine:kind(Plain)),
        ?assert(bartmachine:to_binary(Plain) =:= {ok, bytes(probit_independent)})
    end}.

loaded_test_() ->
    {timeout, 600, fun() ->
        {D, _} = data(),
        First = rows(D, 10),
        [begin
             Want = expected(Method),
             Kind = list_to_atom("multiclass_" ++ atom_to_list(Method)),
             ?assertEqual({ok, Kind}, bartmachine:kind_of(bytes(Method))),
             {ok, M} = bartmachine:bart_machine_load(file([atom_to_list(Method) ++ ".bart"])),
             ?assertEqual(Kind, bartmachine:kind(M)),
             {ok, Mean} = bartmachine:predict(M, First),
             {ok, Draws} = bartmachine:bart_machine_get_posterior(M, First),
             ?assert(flat(Mean) =:= maps:get(<<"probabilities.mean">>, Want)),
             %% back to rows x draws x classes, the row fastest
             ?assertEqual({10, 100, 3}, {length(Draws), length(hd(Draws)), length(hd(hd(Draws)))}),
             Flat = [lists:nth(K, lists:nth(S, lists:nth(I, Draws))) || K <- [1, 2, 3], S <- lists:seq(1, 100), I <- lists:seq(1, 10)],
             ?assert(Flat =:= maps:get(<<"probabilities.draws">>, Want)),
             {ok, Intervals} = bartmachine:calc_credible_intervals(M, First, #{}),
             FlatI = lists:append([lists:append([[L || {L, _} <- Col], [U || {_, U} <- Col]]) || Col <- transpose(Intervals)]),
             ?assert(FlatI =:= maps:get(<<"credible_intervals">>, Want)),
             {ok, Info} = bartmachine:multiclass_info(M),
             #{classes := [<<"hi">>, <<"lo">>, <<"mid">>], num_samples := 100, num_trees := 10, features := [<<"x1">>, <<"x2">>, <<"g_a">>, <<"g_b">>, <<"g_c">>],
               method := Method} = Info,
             ?assertEqual({ok, #{}}, bartmachine:multiclass_fit_results(M)),
             ?assertEqual(file:read_file(file(["summary_" ++ atom_to_list(Method) ++ "_loaded.txt"])), bartmachine:summary(M)),
             {ok, Classes} = bartmachine:predict_class(M, First),
             ?assertEqual(10, length(Classes)),
             ?assert(bartmachine:to_binary(M) =:= {ok, bytes(Method)}),
             case Method of
                 sequential -> ?assertEqual([<<"lo">>, <<"mid">>, <<"hi">>], maps:get(class_order, Info));
                 probit ->
                     ?assertEqual(<<"lo">>, maps:get(reference_class, Info)),
                     {ok, Cov} = bartmachine:multiclass_covariances(M),
                     ?assertEqual({100, 2, 2}, {length(Cov), length(hd(Cov)), length(hd(hd(Cov)))});
                 _ -> ?assertEqual(undefined, maps:get(reference_class, Info))
             end
         end || Method <- methods()]
    end}.

refusals_test_() ->
    {timeout, 600, fun() ->
        {D, Y} = data(),
        X = rows(D, length(Y)),
        O = settings(none),
        Invalid = fun(R) -> ?assertMatch({error, {invalid, _}}, R) end,
        Invalid(bartmachine:bart_machine_multiclass(X, lists:sublist(Y, 10), O)),
        Invalid(bartmachine:bart_machine_multiclass(X, Y, O#{reference_class => <<"nope">>})),
        Invalid(bartmachine:bart_machine_multiclass(X, Y, O#{multiclass_method => other})),
        Invalid(bartmachine:bart_machine_multiclass(X, Y, O#{num_trees => 0})),
        Invalid(bartmachine:bart_machine_multiclass(X, Y, O#{no_such_option => 1})),
        Invalid(bartmachine:bart_machine_multiclass(lists:keyreplace(x1, 1, X, {x1, [nan | tl(element(2, hd(X)))]}), Y, O)),
        Two = [case V of <<"hi">> -> <<"hi">>; _ -> <<"other">> end || V <- Y],
        {ok, M2} = bartmachine:bart_machine(X, Two, O),
        ?assertEqual(classification, bartmachine:kind(M2)),
        {ok, Loaded} = bartmachine:from_binary(bytes(sequential)),
        Invalid(bartmachine:predict(Loaded, [{x1, [0.5]}], #{})),
        Invalid(bartmachine:multiclass_covariances(Loaded)),
        Flag = bartmachine:new_stop(),
        bartmachine:stop(Flag),
        ?assertEqual({error, interrupted}, bartmachine:bart_machine_multiclass(X, Y, O#{stop => Flag})),
        #{multiclass_method := probit_independent} = bartmachine:default_multiclass_options()
    end}.
