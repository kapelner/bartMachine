-module(bartmachine_ordinal_tests).
-include_lib("eunit/include/eunit.hrl").

%% What is done with many models of an ordinal response, and the partial dependence of one, against bindings/reference/ordinal (what R gives:
%% make_ordinal_reference.R): every number (==), whatever the number of threads. The data are those of bartmachine_extended_tests.

-define(REFERENCE, "../bindings/reference/ordinal").
-define(T(Body), {timeout, 900, fun() -> Body end}).
-define(LEVELS, [low, mid, high]).

number(<<"nan">>) -> nan;
number(Text) ->
    try binary_to_float(Text)
    catch error:badarg ->
        case binary:split(Text, <<"e">>) of
            [Mantissa, Exponent] -> binary_to_float(<<Mantissa/binary, ".0e", Exponent/binary>>);
            _ -> float(binary_to_integer(Text))
        end
    end.

expected(Name) ->
    {ok, Bin} = file:read_file(filename:join(?REFERENCE, atom_to_list(Name) ++ ".txt")),
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global, trim_all]), {Key, [number(V) || V <- Values]} end
                    || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])]).

texts() ->
    {ok, Bin} = file:read_file(filename:join(?REFERENCE, "messages.txt")),
    maps:from_list([begin [Name, Text] = binary:split(Part, <<"\n">>), {Name, string:trim(Text, trailing, "\n")} end
                    || Part <- binary:split(<<"\n", Bin/binary>>, <<"\n== ">>, [global, trim_all])]).

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% a matrix (a list of rows) column by column, as the file has it
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) -> Values.

%% compares, and remembers in the dictionary of the process that the number was compared
same(What, Want, Values) ->
    Key = iolist_to_binary(What),
    Expected = maps:get(Key, Want),
    Got = flat(Values),
    ?assertEqual({Key, length(Expected)}, {Key, length(Got)}),
    ?assertEqual({Key, []}, {Key, [{A, B} || {A, B} <- lists:zip(Expected, Got), A /= B]}),
    put(Key, compared).

own(plain) -> #{};
own(mixed) -> #{linear_covariates => [x2], random_intercepts => g};
own(cloglog) -> #{ordinal_link => cloglog}.

tuning(Name, What) ->
    Base = #{num_trees_cvs => [5, 10], k_folds => 3},
    WithK = case Name of cloglog -> Base; _ -> Base#{k_cvs => [1, 2]} end,
    More = #{alpha_cvs => [0.95, 0.5], num_cuts_cvs => [0, 20]},
    maps:merge(WithK, case What of
        cv -> #{};
        cv_more -> More#{cv_chain_share => 0.5, loss_function => log};
        cv_random -> More#{search => random, search_budget => 3};
        cv_flags when Name =:= cloglog -> #{sparse_cvs => [true, false]};
        cv_flags -> #{sparse_cvs => [true, false], sample_k_cvs => [false, true]};
        Search -> #{search => Search, search_budget => 4}
    end).

reference_test_() -> [{atom_to_list(Name), ?T(check(Name))} || Name <- [plain, mixed, cloglog]].

check(Name) ->
    Want = expected(Name),
    #{x := X, level := Y} = bartmachine_extended_tests:data(),
    Given = fun(Threads) -> (maps:merge(bartmachine_extended_tests:options(Threads), own(Name)))#{levels => ?LEVELS} end,
    Untuned = maps:remove(num_trees, Given(2)),
    Nine = [{Column, lists:sublist(Values, 9)} || {Column, Values} <- X],
    Same = fun(What, Values) -> same(What, Want, Values) end,

    lists:foreach(fun(Threads) ->
        {ok, R} = bartmachine:k_fold_cv(X, Y, (Given(Threads))#{k_folds => 3}),
        #{predictions := [P], class := [Class], confusion_matrix := [Matrix], folds := Folds, best := 1, oos_error := Error, ranked_probability_score := Error} = R,
        ?assertEqual([<<"low">>, <<"mid">>, <<"high">>], maps:get(classes, R)),
        Same("k_fold.phat", P), Same("k_fold.y_hat", [C - 1 || C <- Class]), Same("k_fold.folds", Folds), Same("k_fold.confusion_matrix", Matrix),
        [Same(["k_fold.", atom_to_list(E)], maps:get(E, R)) || E <- [misclassification_error, ranked_probability_score, brier_score, log_loss]]
    end, [1, 2]),
    {ok, #{predictions := [_, Second], log_loss := Log, oos_error := Log}} =
        bartmachine:k_fold_cv(X, Y, (Given(2))#{k_folds => 3, grid => #{num_trees => [5, 10]}, loss_function => log}),
    Same("k_fold.phat", Second),

    lists:foreach(fun(What) ->
        {ok, #{model := Model, cv_stats := Stats, folds := Folds, cv_trials := Trials}} = bartmachine:bart_machine_cv(X, Y, maps:merge(Untuned, tuning(Name, What))),
        {ok, #{kind := ordinal}} = bartmachine:extended_info(Model),
        {ok, #{class_probs := P}} = bartmachine:predict(Model, Nine, #{}),
        Prefix = atom_to_list(What),
        Same([Prefix, ".prediction"], P),
        Same([Prefix, ".folds"], Folds),
        [Same(Key, Values) || Column := Values <- Stats, Key <- [iolist_to_binary([Prefix, ".", atom_to_list(Column)])], is_map_key(Key, Want)],
        ?assertEqual(lists:member(What, [cv, cv_more, cv_flags]), Trials =:= undefined),
        [Same(Key, Values) || Trials =/= undefined, Column := Values <- Trials, Key <- [iolist_to_binary([Prefix, ".trial_", atom_to_list(Column)])], is_map_key(Key, Want)]
    end, [cv, cv_more, random, halving, bayesopt, cv_flags]),

    Tests = [{"x1", [x1], 5, #{}}, {"all", [], 5, #{}}, {"stop", case Name of mixed -> [x1]; _ -> [x1, x2] end, 19, #{stop_alpha => 0.15}}]
        ++ [Test || Name =:= mixed, Test <- [{"linear", [x2], 5, #{}}, {"groups", [g], 5, #{}}]],
    [begin
         {ok, #{fit := Fit, permuted_fits := Fits, p_value := PValue} = Test} =
             bartmachine:cov_importance_test(X, Y, maps:merge(Given(Threads), Stop#{covariates => Covariates, num_permutations => Permutations})),
         Same(["test_", What, ".fit"], [Fit]), Same(["test_", What, ".permuted_fits"], Fits), Same(["test_", What, ".p_value"], [PValue]),
         {ok, _} = bartmachine:plot_cov_importance_test(Test, #{ordinal => true})
     end || {What, Covariates, Permutations, Stop} <- Tests, Threads <- [1, 2]],

    {ok, Model} = bartmachine:bart_machine_ordinal(X, Y, ?LEVELS, maps:remove(levels, Given(2))),
    [begin
         Values = maps:get(iolist_to_binary([What, ".values"]), Want),
         {ok, #{values := Shown, averages := Averages, latent := Latent, figure := _}} = bartmachine:pd_plot(Model, X, J, Values),
         ?assertEqual([<<"low">>, <<"mid">>, <<"high">>], [Level || {Level, _} <- Averages]),
         Same([What, ".values"], Shown), Same([What, ".averages"], lists:append([flat(A) || {_, A} <- Averages])), Same([What, ".latent"], Latent),
         {ok, Without} = bartmachine:pd_plot(Model, X, J, [0.5], #{plot => false}),
         ?assertNot(maps:is_key(figure, Without))
     end || {What, J} <- [{"pd", x1}] ++ [{"pd_linear", x2} || Name =:= mixed]],
    refused("no feature", bartmachine:pd_plot(Model, X, g, [0.5])),

    Features = case Name of mixed -> [<<"x1">>]; _ -> [<<"x1">>, <<"x2">>, <<"g_a">>, <<"g_b">>, <<"g_c">>] end,
    Few = (Given(2))#{num_replicates => 3, num_trees => 5},
    {ok, #{features := Features, shares := Shares}} = bartmachine:investigate_var_importance(X, Y, Few),
    Same("inclusion", Shares),
    {ok, #{shares := ByTrees}} = bartmachine:investigate_var_importance(X, Y, Few#{type => trees}),
    Same("inclusion_trees", ByTrees),
    {ok, #{features := Features, mean := Mean, sd := SD}} = bartmachine:interaction_investigator(X, Y, Few),
    Same("interactions.mean", Mean), Same("interactions.sd", SD),
    %% the trees of the model and those of the selection share their name
    Select = Untuned#{num_replicates => 2, num_permutations => 19, num_trees => 5, options => #{num_trees => 10}},
    {ok, #{features := Features, inclusion := Inclusion, chosen := Chosen, local := Local}} = bartmachine:var_selection_by_permute(X, Y, Select),
    Same("select.inclusion", Inclusion), Same("select.chosen", lists:append(Chosen)),
    ?assertEqual([F || {F, 1} <- lists:zip(Features, hd(Chosen))], Local),
    {ok, #{best_method := Best, important_vars_cv := Important, error_by_method := Errors}} =
        bartmachine:var_selection_by_permute_cv(X, Y, Select#{k_folds => 3, num_trees_final => 10}),
    Same("selection.error_by_method", Errors),
    Same("selection.best_method", [maps:get(Best, #{local => 0, global_max => 1, global_se => 2})]),
    Same("selection.important_vars_cv", [length(lists:takewhile(fun(F) -> F =/= V end, Features)) || V <- Important]),

    ?assertEqual([], [Key || Key <- maps:keys(Want), get(Key) =/= compared]).

refused(Part, {error, {invalid, Message}}) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

messages_test_() -> [{binary_to_list(What), ?T(messages(What, Text))} || What := Text <- texts()].

messages(What, Text) ->
    [Name, Cv] = [binary_to_atom(Part) || Part <- binary:split(What, <<".">>)],
    #{x := X, level := Y} = bartmachine_extended_tests:data(),
    Opts = maps:merge(maps:merge(maps:remove(num_trees, bartmachine_extended_tests:options(2)), own(Name)), tuning(Name, Cv)),
    {Said, {ok, _}} = bartmachine_studies_tests:printed(fun() -> bartmachine:bart_machine_cv(X, Y, Opts#{levels => ?LEVELS, verbose => true}) end),
    Lines = [Line || <<"  bartMachine CV", _/binary>> = Line <- binary:split(Said, <<"\n">>, [global])],
    ?assertEqual(binary:split(Text, <<"\n">>, [global]), Lines).

errors_test_() -> ?T(errors()).

errors() ->
    #{x := X, y := Y, level := Level} = bartmachine_extended_tests:data(),
    Small = #{num_trees => 5, num_burn_in => 5, num_samples => 10, num_chains => 1, seed => 1},
    Opts = Small#{levels => ?LEVELS},
    refused("k, alpha, num_trees", bartmachine:k_fold_cv(X, Level, Opts#{grid => #{nu => [3]}})),
    refused("not one of the levels", bartmachine:k_fold_cv(X, Level, Small#{levels => [low, mid, top]})),
    refused("rows", bartmachine:k_fold_cv(X, tl(Level), Opts)),
    refused("k has no effect", bartmachine:bart_machine_cv(X, Level, (maps:remove(num_trees, Opts))#{ordinal_link => cloglog, k_cvs => [1, 2]})),
    refused("ordinal", bartmachine:k_fold_cv(X, [L =:= low || L <- Level], Small#{loss_function => rps})),
    {ok, Other} = bartmachine:bart_machine_extended(X, Y, Small#{linear_covariates => [x2]}),
    refused("ordinal", bartmachine:pd_plot(Other, X, x1, [0.5])),
    Stop = bartmachine:new_stop(),
    bartmachine:stop(Stop),
    ?assertEqual({error, interrupted}, bartmachine:cov_importance_test(X, Level, Opts#{covariates => [x1], num_permutations => 19, stop => Stop})).
