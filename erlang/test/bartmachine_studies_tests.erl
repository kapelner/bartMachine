-module(bartmachine_studies_tests).
-include_lib("eunit/include/eunit.hrl").
-export([log/2]).  % a handler of logger
-export([printed/1, data/1]).  % for bartmachine_checks_tests

%% R's messages and warnings, cross-validation, the search for hyperparameters, the selection of variables by cross-validation, counts and shares by
%% trees, the split probabilities, the scaled projection weights and the diagnostics of multiclass models, against bindings/reference/studies (what
%% R gives: make_studies_reference.R), number for number with ==. The arguments are those of cpp_tests/test_studies.py.

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).

%% ---- the reference

path(Parts) -> filename:join([?REFERENCE | Parts]).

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

expected(Kind) ->
    {ok, Bin} = file:read_file(path(["studies", Kind ++ ".txt"])),
    maps:from_list([begin [Name | Values] = binary:split(Line, <<" ">>, [global]), {Name, [number(V) || V <- Values]} end
                    || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])]).

texts() ->
    {ok, Bin} = file:read_file(path(["studies", "messages.txt"])),
    maps:from_list([begin [Name, Text] = binary:split(Part, <<"\n">>), {Name, string:trim(Text, trailing, "\n")} end
                    || Part <- binary:split(<<"\n", Bin/binary>>, <<"\n== ">>, [global, trim_all])]).

same_text(Name, Text) -> ?assertEqual({Name, maps:get(Name, texts())}, {Name, string:trim(Text, trailing, "\n")}).

without_end(Text, End) ->
    ?assertEqual(End, binary:part(Text, byte_size(Text), -byte_size(End))),
    binary:part(Text, 0, byte_size(Text) - byte_size(End)).

%% a matrix (a list of rows) column by column, as the file has it
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) -> Values.

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

same(Name, Expected, Values) ->
    Want = maps:get(Name, Expected),
    Got = flat(Values),
    ?assertEqual({Name, length(Want)}, {Name, length(Got)}),
    ?assertEqual({Name, []}, {Name, [{A, B} || {A, B} <- lists:zip(Want, Got), A /= B]}).

%% every result <Prefix>.<what> of the reference
same_all(Prefix, Expected, Found) ->
    Names = [Name || Name <- maps:keys(Expected), string:prefix(Name, <<Prefix/binary, ".">>) =/= nomatch],
    ?assertNotEqual([], Names),
    [same(Name, Expected, maps:get(binary_to_atom(string:prefix(Name, <<Prefix/binary, ".">>)), Found)) || Name <- Names].

csv(Parts) ->
    {ok, Bin} = file:read_file(path(Parts)),
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(Bin, <<"\n">>, [global, trim_all])],
    maps:from_list([{H, [lists:nth(J, R) || R <- Rows]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)]).

data(Kind) ->
    D = csv([Kind, "data.csv"]),
    X = [{x1, [number(V) || V <- maps:get(<<"x1">>, D)]}, {x2, [number(V) || V <- maps:get(<<"x2">>, D)]},
         {group, [case G of <<>> -> nil; _ -> G end || G <- maps:get(<<"group">>, D)]}],
    Y = maps:get(<<"y">>, D),
    {X, case Kind of "regression" -> [number(V) || V <- Y]; _ -> Y end}.

three_classes() ->
    D = csv(["multiclass", "data.csv"]),
    {[{x1, [number(V) || V <- maps:get(<<"x1">>, D)]}, {x2, [number(V) || V <- maps:get(<<"x2">>, D)]}, {g, maps:get(<<"g">>, D)}], maps:get(<<"y">>, D)}.

options("multiclass") -> #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 2, seed => 7, num_threads => 2};
options(Kind) ->
    C = Kind =:= "classification",
    (options("multiclass"))#{seed => case C of true -> 12; false -> 11 end, use_missing_data => C, missing_indicators => C}.

first(N, X) -> [{Name, lists:sublist(Values, N)} || {Name, Values} <- X].

%% ---- what is printed and what logger gets

%% {what Call() prints, its value}
printed(Call) ->
    Old = group_leader(),
    Io = spawn_link(fun() -> io([]) end),
    group_leader(Io, self()),
    Value = try Call() after group_leader(Old, self()) end,
    Io ! {done, self()},
    receive {printed, Io, Text} -> {Text, Value} end.

io(Texts) ->
    receive
        {io_request, From, As, {put_chars, unicode, Text}} -> From ! {io_reply, As, ok}, io([Text | Texts]);
        {done, From} -> From ! {printed, self(), unicode:characters_to_binary(lists:reverse(Texts))}
    end.

log(#{level := warning, msg := {Format, Arguments}}, #{config := #{to := Pid}}) when is_list(Arguments) ->
    Pid ! {logged, unicode:characters_to_binary(io_lib:format(Format, Arguments))}, ok;
log(_, _) -> ok.

%% {the warnings of Call(), its value}
warned(Call) ->
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => #{to => self()}}),
    Value = try Call() after logger:remove_handler(?MODULE) end,
    {(fun Collect() -> receive {logged, Text} -> [Text | Collect()] after 0 -> [] end end)(), Value}.

%% ---- the tests

k_fold_test_() -> [?T(k_fold(Kind)) || Kind <- ["regression", "classification"]].

k_fold(Kind) ->
    {X, Y} = data(Kind),
    O = options(Kind),
    E = expected(Kind),
    [begin
         {ok, #{predictions := [P], folds := Folds, best := 1, oos_error := Error} = R} =
             bartmachine:k_fold_cv(X, Y, O#{k_folds => 5, num_chains => Chains, num_threads => Threads}),
         Found = case R of
                     #{l1 := L1, l2 := L2, rmse := Rmse, pseudo_rsq := Rsq} ->
                         ?assertEqual(Rmse, Error),
                         #{'L1_err' => L1, 'L2_err' => L2, rmse => Rmse, 'PseudoRsq' => Rsq};
                     #{confusion_matrix := [Matrix], classes := Classes, brier_score := Brier} ->
                         ?assertEqual({Brier, [<<"1">>, <<"0">>]}, {Error, Classes}),
                         R#{confusion_matrix => Matrix}
                 end,
         same_all(Name, E, Found#{y_hat => P, folds => Folds})
     end || {Name, Chains, Threads} <- [{<<"k_fold">>, 2, 1}, {<<"k_fold">>, 2, 3}, {<<"k_fold_one_chain">>, 0, 2}]],
    {ok, #{oos_error := Errors, best := Best, predictions := Four}} =
        bartmachine:k_fold_cv(X, Y, O#{k_folds => 3, grid => #{k => [2, 3], num_trees => [5, 10]}}),
    ?assertEqual({4, 4, lists:min(Errors)}, {length(Four), length(Errors), lists:nth(Best, Errors)}),
    case Kind of
        "classification" ->
            {ok, #{oos_error := Log, log_loss := Log}} = bartmachine:k_fold_cv(X, Y, O#{k_folds => 3, loss_function => log}),
            {error, {invalid, <<"loss_function must be one of", _/binary>>}} = bartmachine:k_fold_cv(X, Y, O#{loss_function => other});
        _ -> ok
    end.

noise() -> #{heteroskedastic_cvs => [false, true], num_variance_trees => 5}.

%% the log density as the loss, and heteroskedastic models
noise_test_() ->
    {X, Y} = data("regression"),
    Base = options("regression"),
    O = maps:merge(Base, grid("regression")),
    [?T(noise_fit(Name, X, Y, maps:merge(O, Given)))
     || {Name, Given} <- [{<<"cv_density">>, #{loss_function => log_density}},
                          {<<"density_bayesopt">>, #{loss_function => log_density, search => bayesopt, search_budget => 6}},
                          {<<"cv_hetero">>, noise()}, {<<"cv_hetero_prior">>, (noise())#{variance_prior_sd => 0.5}}, {<<"hetero_random">>, (noise())#{search => random, search_budget => 2, loss_function => rmse}},
                          {<<"cv_all_hetero">>, #{heteroskedastic => true, num_variance_trees => 5}}]] ++
    [?T(noise_folds(Name, X, Y, maps:merge(Base#{k_folds => 5, loss_function => log_density}, Given)))
     || {Name, Given} <- [{<<"k_fold_density">>, #{}}, {<<"k_fold_hetero">>, #{heteroskedastic => true, num_variance_trees => 5}},
                          {<<"k_fold_hetero_prior">>, #{heteroskedastic => true, num_variance_trees => 5, variance_prior_sd => 0.5}}]] ++
    [?T(begin
            {Lines, {ok, #{cv_stats := #{num_trees := [Best | _]}}}} = printed(fun() -> bartmachine:bart_machine_cv(X, Y, Of#{verbose => true}) end),
            {Fitted, {ok, _}} = printed(fun() -> bartmachine:bart_machine(X, Y, Base#{num_trees => round(Best), verbose => true}) end),
            About = lists:filter(fun(L) -> string:prefix(L, "  bartMachine CV") =/= nomatch end, binary:split(Lines, <<"\n">>, [global])),
            same_text(Name, iolist_to_binary(lists:join("\n", About))),
            ?assertNotEqual(nomatch, string:find(Lines, lists:last(binary:split(string:trim(Fitted), <<"\n">>, [global]))))
        end) || {Name, Of} <- [{<<"regression.cv_hetero">>, maps:merge(O, noise())},
                               {<<"regression.hetero_random">>, maps:merge(O, (noise())#{num_cuts_cvs => [0, 20], search => random, loss_function => rmse})}]].

noise_fit(Name, X, Y, Opts) ->
    {ok, #{model := Model, cv_stats := Stats} = Cv} = bartmachine:bart_machine_cv(X, Y, Opts),
    Heteroskedastic = Name =:= <<"cv_all_hetero">> orelse hd(maps:get(heteroskedastic, Stats, [0])) == 1,
    ?assertEqual(case Heteroskedastic of true -> heteroskedastic; false -> regression end, bartmachine:kind(Model)),
    Prediction = case bartmachine:predict(Model, first(9, X)) of
                     {ok, #{mean := Mean}} -> Mean;
                     {ok, Means} -> Means
                 end,
    same_all(Name, expected("regression"), found_by(Cv, Prediction)).

noise_folds(Name, X, Y, Opts) ->
    {ok, #{predictions := [P], folds := Folds, l1 := L1, l2 := L2, rmse := Rmse, pseudo_rsq := Rsq, log_density := [Density], pointwise_log_density := [Pointwise],
           oos_error := [Error]}} = bartmachine:k_fold_cv(X, Y, Opts),
    ?assert(Error == -Density),
    same_all(Name, expected("regression"), #{y_hat => P, folds => Folds, 'L1_err' => L1, 'L2_err' => L2, rmse => Rmse, 'PseudoRsq' => Rsq, log_density => [Density],
                                             pointwise_log_density => Pointwise}),
    {ok, Without} = bartmachine:k_fold_cv(X, Y, Opts#{loss_function => rmse}),
    ?assertNot(is_map_key(log_density, Without) orelse is_map_key(pointwise_log_density, Without)).

grid("regression") -> #{num_trees_cvs => [5, 10], k_cvs => [2, 3], k_folds => 3, nu_q_cvs => [{3, 0.9}, {10, 0.75}]};
grid("classification") -> #{num_trees_cvs => [5, 10], k_cvs => [2, 3], k_folds => 3}.

flags() -> #{sample_k_cvs => [false, true], sparse_cvs => [true, false]}.

more() -> #{alpha_cvs => [0.95, 0.5], num_cuts_cvs => [0, 20]}.

found_by(#{cv_stats := Stats, folds := Folds, cv_trials := Trials}, Prediction) ->
    Named = case Trials of undefined -> #{}; _ -> #{binary_to_atom(<<"trial_", (atom_to_binary(K))/binary>>) => V || K := V <- Trials} end,
    maps:merge(maps:merge(Stats, Named), #{folds => Folds, prediction => Prediction}).

fit_cv_test_() -> [?T(fit_cv(Kind)) || Kind <- ["regression", "classification"]].

fit_cv(Kind) ->
    {X, Y} = data(Kind),
    O = maps:merge(options(Kind), grid(Kind)),
    E = expected(Kind),
    Loss = case Kind of "regression" -> brier; _ -> log end,
    [begin
         {Text, {ok, #{model := Model, cv_trials := Trials, cv_stats := #{num_trees := [Trees | _]}} = Cv}} =
             printed(fun() -> bartmachine:bart_machine_cv(X, Y, maps:merge(O#{progress => self()}, Given)) end),
         Self = self(),
         Shares = (fun Collect() -> receive {bartmachine_progress, Self, Share} -> [Share | Collect()] after 0 -> [] end end)(),
         ?assertEqual({<<>>, true}, {Text, Shares =/= [] andalso Shares =:= lists:sort(Shares) andalso lists:last(Shares) =< 1}),
         {ok, Prediction} = bartmachine:predict(Model, first(9, X)),
         same_all(Name, E, found_by(Cv, Prediction)),
         ?assertEqual(is_map_key(search, Given), is_map(Trials)),
         ?assertMatch({ok, #{num_trees := T}} when T == Trees, bartmachine:info(Model))
     end || {Name, Given} <- [{<<"cv">>, #{}}, {<<"cv_more">>, (more())#{cv_chain_share => 0.5, loss_function => Loss}},
                              {<<"random">>, #{search => random, search_budget => 6}}, {<<"halving">>, #{search => halving, search_budget => 6}},
                              {<<"bayesopt">>, #{search => bayesopt, search_budget => 6}},
                              {<<"cv_flags">>, flags()}, {<<"flags_random">>, (flags())#{search => random, search_budget => 2}}]],
    %% the folds given are the folds used
    {ok, #{folds := Folds}} = bartmachine:bart_machine_cv(X, Y, O),
    {ok, #{model := Again} = Cv2} = bartmachine:bart_machine_cv(X, Y, (maps:remove(k_folds, O))#{folds_vec => Folds}),
    {ok, Prediction2} = bartmachine:predict(Again, first(9, X)),
    same_all(<<"cv">>, E, found_by(Cv2, Prediction2)),

    K = list_to_binary(Kind),
    %% R's lines about the settings, and then what R prints of the model with the chosen one
    [begin
         {Lines, {ok, #{cv_stats := #{num_trees := [Best | _], num_cuts := [Cuts | _]}}}} = printed(fun() -> bartmachine:bart_machine_cv(X, Y, Of#{verbose => true}) end),
         {Fitted, {ok, _}} = printed(fun() ->
             bartmachine:bart_machine(X, Y, (options(Kind))#{num_trees => round(Best), num_cuts => case Cuts of nan -> 0; _ -> round(Cuts) end, verbose => true})
         end),
         same_text(<<K/binary, Name/binary>>, without_end(Lines, Fitted))
     end || {Name, Of} <- [{<<".cv">>, O}, {<<".cv_random">>, (maps:merge(O, more()))#{search => random, search_budget => 3}},
                            {<<".cv_flags">>, maps:merge(O, flags())},
                            {<<".flags_random">>, (maps:merge(O, flags()))#{num_cuts_cvs => [0, 20], search => random}}]],

    Base = options(Kind),
    Has = fun({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, nomatch}, {Part, string:find(Message, Part)}) end,
    Has(bartmachine:bart_machine_cv(X, Y, Base#{search_budget => 3}), "search_budget"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{k_folds => 1}), "num_folds"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{folds_vec => [1, 2]}), "one fold per row"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{search => other}), "search must be one of"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{k_cvs => []}), "k_cvs has no values"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{nu_q_cvs => [3, 10]}), "pairs"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{verbose => 1}), "verbose must be true or false"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{no_such_option => 1}), "no option"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{loss_function => rps}), "for ordinal responses"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{heteroskedastic => true, heteroskedastic_cvs => [false, true]}), "not both"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{heteroskedastic_cvs => [true, true]}), "heteroskedastic_cvs"),
    Has(bartmachine:bart_machine_cv(X, Y, Base#{heteroskedastic_cvs => [1]}), "list of true and false"),
    Kind =:= "classification" andalso begin
        Has(bartmachine:bart_machine_cv(X, Y, Base#{nu_q_cvs => [{3, 0.9}]}), "regression only"),
        [begin
             Has(bartmachine:bart_machine_cv(X, Y, Base#{loss_function => L}), "for regression"),
             Has(bartmachine:k_fold_cv(X, Y, Base#{loss_function => L}), "for regression")
         end || L <- [rmse, log_density]],
        Has(bartmachine:bart_machine_cv(X, Y, Base#{heteroskedastic => true}), "for regression"),
        Has(bartmachine:k_fold_cv(X, Y, Base#{heteroskedastic => true}), "for regression")
    end,
    Flag = bartmachine:new_stop(),
    bartmachine:stop(Flag),
    ?assertEqual({error, interrupted}, bartmachine:bart_machine_cv(X, Y, O#{stop => Flag})),
    ?assertEqual({error, interrupted}, bartmachine:var_selection_by_permute_cv(X, Y, Base#{stop => Flag})).

%% a fit_cv() that its progress messages stop
stop_through_progress_test_() ->
    ?T(begin
           {X, Y} = data("regression"),
           Flag = bartmachine:new_stop(),
           Watcher = spawn_link(fun() -> receive {bartmachine_progress, _, _} -> bartmachine:stop(Flag) end end),
           ?assertEqual({error, interrupted}, bartmachine:bart_machine_cv(X, Y, (options("regression"))#{num_samples => 200000, progress => Watcher, stop => Flag}))
       end).

selection_test_() -> [?T(selection(Kind)) || Kind <- ["regression", "classification"]].

selection(Kind) ->
    {X, Y} = data(Kind),
    O = options(Kind),
    %% the models have R's chains, whatever num_chains says
    {ok, Plain} = bartmachine:var_selection_by_permute(X, Y, O#{num_chains => 5, num_replicates => 2, num_permutations => 39, num_trees => 10}),
    #{inclusion := Shares, chosen := ByRule, local_cutoffs := Local, global_max_cutoff := Max, global_se_cutoffs := SE} = Plain,
    same_all(<<"select">>, expected(Kind), #{inclusion => Shares, chosen => lists:append(ByRule), local_cutoffs => Local, global_max_cutoff => [Max],
                                             global_se_cutoffs => SE}),
    {ok, #{best_method := Best, important_vars_cv := Selected, error_by_method := Errors, folds := Folds, features := Features, chosen := Chosen,
           inclusion := Inclusion}} =
        bartmachine:var_selection_by_permute_cv(X, Y, O#{k_folds => 3, num_replicates => 2, num_permutations => 39, num_trees => 10,
                                                 num_trees_final => 10}),
    Position = fun(V, List) -> length(lists:takewhile(fun(W) -> W =/= V end, List)) end,  % from 0, as in the file
    Rule = Position(Best, [local, global_max, global_se]),
    same_all(<<"selection">>, expected(Kind), #{error_by_method => Errors, best_method => [Rule], important_vars_cv => [Position(V, Features) || V <- Selected]}),
    ?assertEqual({3, [1, 2, 3], length(Features)}, {length(Errors), lists:usort(Folds), length(Inclusion)}),
    ?assertEqual(lists:sort(Selected), lists:sort([F || {F, 1} <- lists:zip(Features, lists:nth(Rule + 1, Chosen))])),
    {error, {invalid, _}} = bartmachine:var_selection_by_permute_cv(X, Y, O#{k_folds => 1}).

in_a_model_test_() -> [?T(in_a_model(Kind)) || Kind <- ["regression", "classification"]].

in_a_model(Kind) ->
    {X, Y} = data(Kind),
    K = list_to_binary(Kind),
    O = options(Kind),
    E = expected(Kind),
    %% what fit prints
    {Printed, {ok, Model}} = printed(fun() -> bartmachine:bart_machine(X, Y, O#{verbose => true}) end),
    same_text(<<K/binary, ".fit">>, Printed),
    {Silent, {ok, Quiet}} = printed(fun() -> bartmachine:bart_machine(X, Y, O) end),
    ?assertEqual({<<>>, bartmachine:to_binary(Model)}, {Silent, bartmachine:to_binary(Quiet)}),
    All = O#{num_trees => 7, dispersed_starts => true, thin => 2, num_cuts => 20, verbose => true},
    {PrintedAll, {ok, _}} = printed(fun() -> bartmachine:bart_machine(X, Y, case Kind of "regression" -> All#{sig_sq_est => 2}; _ -> All end) end),
    same_text(<<K/binary, ".fit_all">>, PrintedAll),

    %% counts and shares
    {ok, Counts} = bartmachine:get_var_counts_over_chain(Model, #{type => trees}),
    same(<<"tree_counts">>, E, Counts),
    {ok, ByTrees} = bartmachine:get_var_props_over_chain(Model, #{type => trees}),
    same(<<"tree_shares">>, E, [S || {_, S} <- ByTrees]),
    {ok, BySplits} = bartmachine:get_var_props_over_chain(Model),
    same(<<"split_shares">>, E, [S || {_, S} <- BySplits]),
    {ok, Probabilities} = bartmachine:split_probabilities(Model),
    same(<<"split_probs">>, E, [S || {_, S} <- Probabilities]),
    ?assertEqual(bartmachine:feature_names(Model), {ok, [F || {F, _} <- Probabilities]}),
    {ok, Concentrations} = bartmachine:split_concentrations(Model),
    ?assertEqual(2, length(Concentrations)),  % a list per chain
    same(<<"split_concentrations">>, E, lists:append(Concentrations)),
    {error, {invalid, _}} = bartmachine:get_var_counts_over_chain(Model, #{type => 1}),
    {ok, Bin} = bartmachine:to_binary(Model),
    {ok, Loaded} = bartmachine:from_binary(Bin),
    {error, {invalid, Why}} = bartmachine:split_probabilities(Loaded),
    ?assertNotEqual(nomatch, string:find(Why, "loaded")),
    {error, {invalid, _}} = bartmachine:split_concentrations(Loaded),
    {ok, Uniform} = bartmachine:bart_machine(X, Y, O#{sparse => false}),
    {error, {invalid, _}} = bartmachine:split_probabilities(Uniform),

    %% the weights with regression_kludge
    Nine = first(9, X),
    case Kind of
        "regression" ->
            {ok, Weights} = bartmachine:get_projection_weights(Model, X, Nine, #{regression_kludge => true, y => Y}),
            Want = maps:get(<<"scaled_weights">>, E),
            ?assertEqual([], [{A, B} || {A, B} <- lists:zip(Want, flat(Weights)), abs(A - B) > 1.0e-10 * abs(A)]),
            {error, {invalid, <<"regression_kludge needs y", _/binary>>}} = bartmachine:get_projection_weights(Model, X, Nine, #{regression_kludge => true}),
            {error, {invalid, _}} = bartmachine:get_projection_weights(Model, X, Nine, #{regression_kludge => true, y => tl(Y)}),

            Four = first(4, X),
            {Few, _} = printed(fun() -> bartmachine:bart_machine(Four, lists:sublist(Y, 4), O#{num_trees => 5, verbose => true}) end),
            same_text(<<"few_rows.fit">>, Few),
            {Whole, _} = printed(fun() -> bartmachine:bart_machine(X, [round(V) || V <- Y], O#{verbose => true}) end),
            ?assertNotEqual(nomatch, string:find(Whole, "The response y is integer"));
        _ ->
            {error, {invalid, _}} = bartmachine:get_projection_weights(Model, X, Nine, #{regression_kludge => true, y => [number(V) || V <- Y]}),
            {Named, _} = printed(fun() -> bartmachine:bart_machine(X, [case V of <<"1">> -> yes; _ -> no end || V <- Y], O#{target => no, verbose => true}) end),
            ?assertNotEqual(nomatch, string:find(Named, "where \"no\" is considered the target level"))
    end,

    %% the warning about new data, in every function that predicts, and none without verbose or without unknown features
    New = [{x1, V1} || {x1, V1} <- first(3, X)] ++ [{x2, V2} || {x2, V2} <- first(3, X)] ++ [{group, [violet, blue, red]}, {extra, [1, 2, 3]}],
    Last = case Kind of "regression" -> fun bartmachine:calc_prediction_intervals/3; _ -> fun bartmachine:predict_class/3 end,
    [begin
         {[Warning], {ok, _} = Result} = warned(fun() -> Use(Model, New, #{verbose => true}) end),
         same_text(<<K/binary, ".new_data">>, Warning),
         ?assertEqual({[], Result}, warned(fun() -> Use(Model, New, #{}) end)),
         {[], {ok, _}} = warned(fun() -> Use(Model, Nine, #{verbose => true}) end)
     end || Use <- [fun bartmachine:predict/3, fun bartmachine:bart_machine_get_posterior/3, fun bartmachine:calc_credible_intervals/3,
                    fun(M, A, Opts) -> bartmachine:predict_bart_machine_arr([M, M], A, Opts) end, Last]].

too_few_permutations_test_() ->
    ?T(begin
           Cases = [Name || Name <- maps:keys(texts()), string:prefix(Name, <<"permutations.">>) =/= nomatch],
           ?assertEqual(3, length(Cases)),
           [begin
                [Permutations, Alpha] = binary:split(string:prefix(Name, <<"permutations.">>), <<"_">>),
                {ok, Text} = bartmachine_nif:permutations_warning(binary_to_integer(Permutations), number(Alpha)),
                same_text(Name, Text)
            end || Name <- Cases],
           {ok, <<>>} = bartmachine_nif:permutations_warning(19, 0.05),
           {X, Y} = data("regression"),
           Few = (options("regression"))#{num_replicates => 1, num_permutations => 2, num_trees => 5},
           {[Text1], {ok, _}} = warned(fun() -> bartmachine:var_selection_by_permute(X, Y, Few#{verbose => true}) end),
           ?assertNotEqual(nomatch, string:find(Text1, "use at least 19 permutations")),
           {[], {ok, _}} = warned(fun() -> bartmachine:var_selection_by_permute(X, Y, Few) end),
           {[Text1], {ok, _}} = warned(fun() -> bartmachine:var_selection_by_permute_cv(X, Y, Few#{k_folds => 2, num_trees_final => 5, verbose => true}) end)
       end).

multiclass_test_() ->
    [?T(diagnostics(Method, Given)) || {Method, Given} <- [{sequential, #{class_order => [lo, mid, hi]}}, {probit_independent, #{}},
                                                           {probit, #{reference_class => lo}}]] ++ [?T(multiclass_cv())].

diagnostics(Method, Given) ->
    {X, Y} = three_classes(),
    Name = <<"convergence_", (atom_to_binary(Method))/binary>>,
    {ok, Model} = bartmachine:bart_machine_multiclass(X, Y, maps:merge((options("multiclass"))#{multiclass_method => Method}, Given)),
    {ok, #{results := #{class := Class, rhat := Rhat} = Results, text := Text}} = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{num_rows => 4}),
    same_all(Name, expected("multiclass"), Results),
    same_text(<<"multiclass.", Name/binary>>, Text),
    ?assertEqual({length(Rhat), [1, 2, 3]}, {length(Class), lists:usort([round(C) || C <- Class])}),
    {ok, #{results := #{rows := [First, Last]}}} = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{rows => [1, 90]}),
    ?assertEqual({1, 90}, {round(First), round(Last)}),
    {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, X, #{rows => [0]}),
    {error, {invalid, _}} = bartmachine:bart_machine_convergence_diagnostics(Model, undefined),
    {ok, Bin} = bartmachine:to_binary(Model),
    {ok, Loaded} = bartmachine:from_binary(Bin),
    {error, {invalid, Why}} = bartmachine:bart_machine_convergence_diagnostics(Loaded, X, #{num_rows => 4}),
    ?assertNotEqual(nomatch, string:find(Why, "no record")),
    New = X ++ [{extra, element(2, hd(X))}],
    [begin
         {[Warning], {ok, _}} = warned(fun() -> Use(Model, New, #{verbose => true}) end),
         ?assertNotEqual(nomatch, string:find(Warning, "    extra\n")),
         {[], {ok, _}} = warned(fun() -> Use(Model, New, #{}) end),
         {[], {ok, _}} = warned(fun() -> Use(Model, X, #{verbose => true}) end)
     end || Use <- [fun bartmachine:predict/3, fun bartmachine:bart_machine_get_posterior/3, fun bartmachine:calc_credible_intervals/3, fun bartmachine:predict_class/3]].

multiclass_cv() ->
    {X, Y} = three_classes(),
    O = options("multiclass"),
    {Text, {ok, _}} = printed(fun() -> bartmachine:bart_machine(X, Y, O#{verbose => true}) end),
    same_text(<<"multiclass.fit">>, Text),
    {<<>>, {ok, _}} = printed(fun() -> bartmachine:bart_machine(X, Y, O) end),
    Grid = O#{num_trees_cvs => [5, 10], k_cvs => [1, 2], k_folds => 3},
    [begin
         {Lines, {ok, #{model := Model, cv_trials := undefined} = Cv}} =
             printed(fun() -> bartmachine:bart_machine_cv(X, Y, Grid#{num_threads => Threads, verbose => true}) end),
         same_text(<<"multiclass.cv">>, without_end(Lines, <<(maps:get(<<"multiclass.fit">>, texts()))/binary, "\n">>)),
         {ok, Mean} = bartmachine:predict(Model, first(9, X)),
         same_all(<<"cv">>, expected("multiclass"), found_by(Cv, Mean))
     end || Threads <- [1, 3]],
    {ok, #{model := Sequential}} = bartmachine:bart_machine_cv(X, Y, Grid#{multiclass_method => sequential}),
    ?assertEqual(multiclass_sequential, bartmachine:kind(Sequential)),
    {error, {invalid, _}} = bartmachine:bart_machine_cv(X, Y, O#{search => random}),
    Flag = bartmachine:new_stop(),
    bartmachine:stop(Flag),
    ?assertEqual({error, interrupted}, bartmachine:bart_machine_cv(X, Y, Grid#{stop => Flag})).

models_built_on_the_fits_test_() ->
    ?T(begin
           {X, Y} = data("regression"),
           O = (options("regression"))#{num_samples => 20},
           N = length(Y),
           Z = [case V > 0.5 of true -> 1; false -> 0 end || {x2, Values} <- X, V <- Values],
           {<<>>, {ok, Causal}} = printed(fun() -> bartmachine:bart_machine_causal(X, Z, Y, O#{verbose => true}) end),  % as R
           {ok, Survival} = bartmachine:bart_machine_survival(X, [1 + abs(V) || V <- Y], Z, O#{num_time_points => 4}),
           {ok, Recurrent} = bartmachine:bart_machine_recurrent(X, lists:duplicate(N, [1, 2]), lists:duplicate(N, 5), O#{num_time_points => 4}),
           Middle = lists:nth(N div 2, lists:sort(Y)),
           {ok, Hurdle} = bartmachine:bart_machine_hurdle(X, [max(V - Middle, 0) || V <- Y], O),
           New = X ++ [{extra, Y}],
           [begin
                {[Warning], {ok, _}} = warned(fun() -> Use(New, #{verbose => true}) end),
                ?assertNotEqual(nomatch, string:find(Warning, "    extra\n")),
                {[], {ok, _}} = warned(fun() -> Use(New, #{}) end),
                {[], {ok, _}} = warned(fun() -> Use(X, #{verbose => true}) end)
            end || Use <- [fun(A, Opts) -> bartmachine:predict(Causal, A, Opts) end, fun(A, Opts) -> bartmachine:predict(Survival, A, Opts) end,
                           fun(A, Opts) -> bartmachine:bart_machine_hazard_ratio(Survival, A, X, Opts) end,
                           fun(A, Opts) -> bartmachine:predict(Recurrent, A, lists:duplicate(N, [1]), lists:duplicate(N, 5), Opts) end,
                           fun(A, Opts) -> bartmachine:predict(Hurdle, A, Opts#{seed => 1}) end]]
       end).
