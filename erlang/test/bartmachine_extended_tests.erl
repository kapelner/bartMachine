-module(bartmachine_extended_tests).
-include_lib("eunit/include/eunit.hrl").
-export([log/2]).  % a handler of logger
-export([fit/2, data/0, options/1, warned/1]).  % for bartmachine_checks_tests

%% The models with additions to the sampler and Bayesian causal forests against bindings/reference/extended (what R gives: make_extended_reference.R): the
%% same model files (of bcf the MD5 sum), numbers (==) and texts, fitted and loaded. The arguments are those of cpp_tests/test_extended.py.

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).

path(Parts) -> filename:join([?REFERENCE | Parts]).
file(Name) -> {ok, Bin} = file:read_file(path(["extended", atom_to_list(Name) ++ ".bart"])), Bin.

number(<<"nan">>) -> nan;
number(<<"inf">>) -> infinity;
number(Text) ->
    try binary_to_float(Text)
    catch error:badarg ->
        case binary:split(Text, <<"e">>) of
            [Mantissa, Exponent] -> binary_to_float(<<Mantissa/binary, ".0e", Exponent/binary>>);
            _ -> float(binary_to_integer(Text))
        end
    end.

expected(Name) ->
    {ok, Bin} = file:read_file(path(["extended", atom_to_list(Name) ++ ".txt"])),
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global]), {binary_to_atom(Key), [number(V) || V <- Values]} end
                    || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])]).

texts() ->
    {ok, Bin} = file:read_file(path(["extended", "messages.txt"])),
    maps:from_list([begin [Name, Text] = binary:split(Part, <<"\n">>), {Name, string:trim(Text, trailing, "\n")} end
                    || Part <- binary:split(<<"\n", Bin/binary>>, <<"\n== ">>, [global, trim_all])]).

same_text(Name, State, {ok, Text}) ->
    Masked = re:replace(Text, "built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", [{return, binary}]),
    Key = <<(atom_to_binary(Name))/binary, ".", State/binary>>,
    ?assertEqual({Key, maps:get(Key, texts())}, {Key, string:trim(Masked, trailing, "\n")}).

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% a matrix (a list of rows) column by column, as the file has it
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) -> Values.

same(Key, Want, Values) ->
    Expected = maps:get(Key, Want),
    Got = flat(Values),
    ?assertEqual({Key, length(Expected)}, {Key, length(Got)}),
    ?assertEqual({Key, []}, {Key, [{A, B} || {A, B} <- lists:zip(Expected, Got), A /= B]}).

data() ->
    {ok, Bin} = file:read_file(path(["wrappers", "data.csv"])),
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(Bin, <<"\n">>, [global, trim_all])],
    D = maps:from_list([{H, [lists:nth(J, R) || R <- Rows]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)]),
    Numbers = fun(Name) -> [number(V) || V <- maps:get(Name, D)] end,
    Y = Numbers(<<"y">>),
    #{x => [{x1, Numbers(<<"x1">>)}, {x2, Numbers(<<"x2">>)}, {g, maps:get(<<"g">>, D)}], y => Y, time => Numbers(<<"time">>), event => maps:get(<<"event">>, D),
      treatment => Numbers(<<"treatment">>), level => [if V =< 0.8 -> low; V =< 1.6 -> mid; true -> high end || V <- Y]}.

options(Threads) -> #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 2, seed => 7, num_threads => Threads}.

%% the first 9 rows and the first once more
ten(X) -> [{Name, lists:sublist(Values, 9) ++ [hd(Values)]} || {Name, Values} <- X].

fit(Name, More) ->
    #{x := X, y := Y, time := Time, event := Event, level := Level} = data(),
    With = fun(Opts) -> maps:merge(More, Opts) end,
    {ok, M} = case Name of
        mixed -> bartmachine:bart_machine_extended(X, Y, With(#{linear_covariates => [x2], random_intercepts => g}));
        mixed_class -> bartmachine:bart_machine_extended(X, Event, With(#{random_intercepts => <<"g">>}));
        censored -> bartmachine:bart_machine_extended(X, maps:get(log_time, expected(censored_response)), With(#{censored => [E =:= <<"0">> || E <- Event]}));
        interval ->
            Upper = [case I rem 3 of 0 -> V + 0.5; _ -> V end || {I, V} <- lists:zip(lists:seq(0, length(Y) - 1), Y)],
            bartmachine:bart_machine_extended(X, Y, With(#{y_upper => Upper, linear_covariates => [x2]}));
        of_log -> bartmachine:bart_machine(X, Time, With(#{response_transform => log}));
        of_log_mixed ->
            bartmachine:bart_machine_extended(X, Time, With(#{response_transform => log, linear_covariates => [x2], random_intercepts => g,
                                                              heteroskedastic => true, num_variance_trees => 5}));
        ordinal -> bartmachine:bart_machine_ordinal(X, Level, [low, mid, high], With(#{linear_covariates => [x2]}));
        ordinal_cloglog -> bartmachine:bart_machine_ordinal(X, Level, [low, mid, high], With(#{ordinal_link => cloglog}));
        heteroskedastic_prior -> bartmachine:bart_machine_extended(X, Y, With(#{heteroskedastic => true, num_variance_trees => 5, variance_prior_sd => 0.5}));
        heteroskedastic -> bartmachine:bart_machine_extended(X, Y, With(#{heteroskedastic => true, num_variance_trees => 5}))
    end,
    M.

log(#{level := warning, msg := {Format, Arguments}}, #{config := #{to := Pid}}) when is_list(Arguments) ->
    Pid ! {logged, unicode:characters_to_binary(io_lib:format(Format, Arguments))}, ok;
log(_, _) -> ok.

%% {the warnings of Call(), its value}
warned(Call) ->
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => #{to => self()}}),
    Value = try Call() after logger:remove_handler(?MODULE) end,
    {(fun Collect() -> receive {logged, Text} -> [Text | Collect()] after 0 -> [] end end)(), Value}.

has({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

%% ---- the models with additions to the sampler

extended_test_() ->
    [?T(extended(Name, Kind)) || {Name, Kind} <- [{mixed, random_intercepts}, {mixed_class, random_intercepts}, {censored, censored}, {interval, linear_part},
                                                  {ordinal, ordinal}, {ordinal_cloglog, ordinal}, {heteroskedastic, heteroskedastic},
                                                  {heteroskedastic_prior, heteroskedastic}, {of_log, log_response}, {of_log_mixed, log_response}]].

variance_prior_test_() -> ?T(begin
    #{x := X, y := Y} = data(),
    ?assert({ok, file(heteroskedastic)} =:= bartmachine:to_binary(fit(heteroskedastic, (options(2))#{variance_prior_sd => 1.5}))),
    [has(bartmachine:bart_machine_extended(X, Y, (options(2))#{heteroskedastic => true, variance_prior_sd => Wrong}), "between 0.01 and 10") || Wrong <- [0, 0.001, 11]],
    %% the numbers are checked against R's with the summaries
    Model = fit(heteroskedastic, options(2)),
    {ok, #{sigsq_mean := nan, noise_sd_min := Min, noise_sd_median := Median, noise_sd_max := Max}} = bartmachine:summary_values(Model),
    ?assert(Min < Median andalso Median < Max),
    ?assertMatch({ok, #{sigma := undefined, noise_sd_min := Min, noise_sd_median := Median, noise_sd_max := Max}}, bartmachine:glance(Model)),
    {ok, Loaded} = bartmachine:from_binary(file(heteroskedastic)),
    ?assertMatch({ok, #{sigma := undefined, noise_sd_max := undefined}}, bartmachine:glance(Loaded)),
    Few = #{num_burn_in => 5, num_samples => 10, num_chains => 1, seed => 1, variance_prior_sd => 0.5},
    has(bartmachine:bart_machine_extended(X, Y, Few#{random_intercepts => g}), "needs heteroskedastic"),
    has(bartmachine:k_fold_cv(X, Y, Few), "needs heteroskedastic"),
    has(bartmachine:bart_machine_cv(X, Y, Few#{num_trees_cvs => [5], k_cvs => [2]}), "needs heteroskedastic")
end).

extended(Name, Kind) ->
    Want = expected(Name),
    Bytes = file(Name),
    #{x := X} = data(),
    ?assert({ok, Bytes} =:= bartmachine:to_binary(fit(Name, options(1)))),
    Self = self(),
    Fitted = fit(Name, (options(2))#{progress => Self}),
    Shares = (fun Collect() -> receive {bartmachine_progress, Self, Share} -> [Share | Collect()] after 0 -> [] end end)(),
    ?assert({ok, Bytes} =:= bartmachine:to_binary(Fitted) andalso lists:all(fun(S) -> S >= 0 andalso S =< 1 end, Shares)),
    ?assertEqual({ok, Kind}, bartmachine:kind_of(Bytes)),
    {ok, Loaded} = bartmachine:bart_machine_load(path(["extended", atom_to_list(Name) ++ ".bart"])),
    ?assert({ok, Bytes} =:= bartmachine:to_binary(Loaded)),
    Known = ten(X),
    {ok, #{random_intercepts := Group}} = bartmachine:extended_info(Fitted),
    New = case Group of
              undefined -> Known;
              _ -> lists:keyreplace(g, 1, Known, {g, lists:sublist(element(2, lists:keyfind(g, 1, Known)), 9) ++ [d]})  % a new group
          end,
    [check_extended(Name, Kind, State, M, Want, Known, New) || {State, M} <- [{<<"fit">>, Fitted}, {<<"loaded">>, Loaded}]],
    %% the engine standardizes the linear covariates and turns them back for the in-sample means, which rounds: then not to the last bit
    {ok, #{in_sample_mean := InSample} = OfFit} = bartmachine:extended_fit_results(Fitted),
    {ok, #{mean := Mean} = Predicted} = bartmachine:predict(Fitted, X, #{}),
    Tolerance = case Want of #{beta := _} -> 1.0e-12; _ -> 0 end,
    %% the fitted values of a model of the logarithm are on its scale
    Kind =:= log_response orelse ?assertEqual([], [{A, B} || {A, B} <- lists:zip(InSample, Mean), abs(A - B) > Tolerance * abs(A)]),
    ?assertEqual(length(InSample), length(Mean)),
    Kind =:= ordinal andalso ?assertEqual(maps:get(class, OfFit), maps:get(class, Predicted)),
    ?assertEqual({ok, #{}}, bartmachine:extended_fit_results(Loaded)).

check_extended(Name, Kind, State, M, Want, Known, New) ->
    {ok, #{kind := Kind, num_samples := 100, labels := Labels, classification := Classification, censored := Censored, heteroskedastic := Heteroskedastic, log_response := OfLog,
           linear_covariates := Linear, random_intercepts := Group}} = bartmachine:extended_info(M),
    ?assertEqual(Kind, bartmachine:kind(M)),
    ?assertEqual(Kind =:= log_response, OfLog),
    ?assertEqual({lists:member(Name, [censored, interval]), lists:member(Name, [heteroskedastic, heteroskedastic_prior, of_log_mixed]), Name =:= mixed_class}, {Censored, Heteroskedastic, Classification}),
    {ok, R} = bartmachine:predict(M, New, #{keep_draws => true}),
    [begin
         ?assertEqual({Key, is_map_key(Key, Want)}, {Key, is_map_key(Key, R)}),
         is_map_key(Key, R) andalso same(Key, Want, maps:get(Key, R))
     end || Key <- [mean, lower, upper, draws, prediction_lower, prediction_upper, sd_mean, sd_draws, class_probs]],
    {ok, Without} = bartmachine:predict(M, New, #{}),
    ?assertNot(is_map_key(draws, Without)),
    case maps:keys(maps:with([beta, tau_sq], Want)) of
        [] -> has(bartmachine:get_linear_part(M), "neither");
        _ ->
            {ok, Part} = bartmachine:get_linear_part(M),
            ?assertEqual(lists:sort(maps:keys(maps:with([beta, random_intercepts, tau_sq], Want))), lists:sort(maps:keys(Part))),
            [same(Key, Want, Values) || Key := Values <- Part]
    end,
    case Kind of
        ordinal ->
            #{class := Class, class_draws := Draws} = R,
            same(class, Want, [C - 1 || C <- Class]),  % the levels are numbered from 1 here
            {ok, Cuts} = bartmachine:get_cutpoints(M),
            same(cutpoints, Want, Cuts),
            ?assertEqual({10, 100, 3}, {length(Draws), length(hd(Draws)), length(hd(hd(Draws)))}),
            ?assert(lists:all(fun(P) -> abs(lists:sum(P) - 1) < 1.0e-9 end, lists:append(Draws))),
            ?assertEqual([<<"low">>, <<"mid">>, <<"high">>], Labels),
            ?assertEqual({ok, [lists:nth(C, Labels) || C <- Class]}, bartmachine:predict_class(M, New, #{}));
        _ -> has(bartmachine:get_cutpoints(M), "ordinal")
    end,
    case Name of
        mixed_class ->
            ?assertEqual([<<"1">>, <<"0">>], Labels),
            ?assertEqual({ok, [case P > 0.7 of true -> <<"1">>; false -> <<"0">> end || P <- maps:get(mean, R)]},
                         bartmachine:predict_class(M, New, #{prob_rule_class => 0.7}));
        _ when Kind =/= ordinal -> has(bartmachine:predict_class(M, New, #{}), "no classes");
        _ -> ok
    end,
    case Name of
        censored ->
            {ok, Curves} = bartmachine:bart_machine_aft_survival(M, Known, [0.5, 1, 2], #{keep_draws => true}),
            [same(Key, Want, maps:get(binary_to_atom(What), Curves)) || Key := _ <- Want, <<"aft.", What/binary>> <- [atom_to_binary(Key)]],
            {ok, Short} = bartmachine:bart_machine_aft_survival(M, Known, [0.5, 1], #{rmst_horizon => 0.8}),
            ?assertNot(is_map_key(rmst, Short));
        interval -> {ok, #{survival_mean := [_, _, _]}} = bartmachine:bart_machine_aft_survival(M, Known, [0.5, 1, 2], #{});  % y_upper is censoring too
        _ -> {error, {invalid, _}} = bartmachine:bart_machine_aft_survival(M, Known, [0.5, 1, 2], #{})
    end,
    case Heteroskedastic of
        true ->
            {ok, Sds} = bartmachine:bart_machine_get_sd_posterior(M, New),
            same(sd_draws, Want, Sds),
            [?assert(abs(bartmachine:mean(Draws1) - Sd) < 1.0e-12) || {Draws1, Sd} <- lists:zip(Sds, maps:get(sd_mean, Want))];  % R's sd_hat
        false -> has(bartmachine:bart_machine_get_sd_posterior(M, New), "This model was not built with heteroskedastic")
    end,
    same_text(Name, State, bartmachine:summary(M)),
    {ok, Trees} = bartmachine:extended_trees(M),
    {ok, Splits} = bartmachine:get_var_counts_over_chain(Trees),
    {ok, Columns} = bartmachine:training_columns(Trees),
    ?assert(lists:sum(lists:append(Splits)) > 0),
    ?assertEqual(3 - length(Linear) - (case Group of undefined -> 0; _ -> 1 end), length(Columns)),
    Extra = New ++ [{extra, lists:seq(1, 10)}],
    {[Warning], {ok, _}} = warned(fun() -> bartmachine:predict(M, Extra, #{verbose => true}) end),
    ?assertNotEqual(nomatch, string:find(Warning, "    extra\n")),
    {[], {ok, _}} = warned(fun() -> bartmachine:predict(M, Extra, #{}) end),
    {[], {ok, _}} = warned(fun() -> bartmachine:predict(M, Known, #{verbose => true}) end).

%% the convergence diagnostics, whose f(x) is that of the whole model, against R's (convergence.txt and convergence_messages.txt)
convergence_test_() ->
    [?T(convergence(Name)) || Name <- [mixed, mixed_class, censored, interval, ordinal, ordinal_cloglog, heteroskedastic, heteroskedastic_prior, of_log, of_log_mixed]].

convergence(Name) ->
    #{x := X} = data(),
    M = fit(Name, options(2)),
    same_diagnostics(atom_to_binary(Name), bartmachine:bart_machine_convergence_diagnostics(M, X)),
    None = #{num_rows => 0},
    lists:member(Name, [mixed, ordinal, of_log]) andalso begin
        {ok, Loaded} = bartmachine:bart_machine_load(path(["extended", atom_to_list(Name) ++ ".bart"])),
        same_diagnostics(<<(atom_to_binary(Name))/binary, "_loaded">>, bartmachine:bart_machine_convergence_diagnostics(Loaded, undefined, None))
    end,
    Name =:= mixed andalso begin
        Few = #{rows => [5, 1, 60, 22, 37], rhat_threshold => 1.05, geweke_frac1 => 0.2, geweke_frac2 => 0.4, geweke_z_threshold => 1, max_rows_shown => 1},
        same_diagnostics(<<"mixed_rows">>, bartmachine:bart_machine_convergence_diagnostics(M, X, Few)),
        has(bartmachine:bart_machine_convergence_diagnostics(M, undefined), "training data"),
        has(bartmachine:bart_machine_convergence_diagnostics(M, lists:keydelete(x2, 1, X)), "x2")
    end.

same_diagnostics(Name, {ok, #{results := Results, text := Text}}) ->
    Size = byte_size(Name) + 1,
    Want = #{binary_to_atom(binary:part(atom_to_binary(Key), Size, byte_size(atom_to_binary(Key)) - Size)) => Values
             || Key := Values <- expected(convergence), binary:match(atom_to_binary(Key), <<Name/binary, ".">>) =:= {0, Size}},
    ?assertEqual({Name, lists:sort(maps:keys(Want))}, {Name, lists:sort(maps:keys(Results))}),
    [same(Key, Want, Values) || Key := Values <- Results],
    {ok, Bin} = file:read_file(path(["extended", "convergence_messages.txt"])),
    ?assertNotEqual({Name, nomatch}, {Name, binary:match(<<Bin/binary, "== ">>, <<"== ", Name/binary, "\n", Text/binary, "== ">>)}).

%% models of the logarithm of the response: cross-validation, and what refuses them
log_response_test_() ->
    ?T(begin
           #{x := X, time := Time, event := Event} = data(),
           #{response_transform := none} = bartmachine:default_options(),
           Want = expected(of_log_cv),
           Folds = [1 + I rem 3 || I <- lists:seq(0, length(Time) - 1)],
           O = fun(Threads) -> (options(Threads))#{response_transform => log} end,
           [begin
                {ok, Cv} = bartmachine:k_fold_cv(X, Time, (O(Threads))#{folds_vec => Folds}),
                [same(Key, Want, maps:get(Name, Cv)) || {Key, Name} <- [{'cv.y_hat', predictions}, {'cv.L1_err', l1}, {'cv.L2_err', l2}, {'cv.rmse', rmse},
                                                                       {'cv.PseudoRsq', pseudo_rsq}]]
            end || Threads <- [1, 3]],
           Tries = maps:remove(num_trees, (O(2))#{folds_vec => Folds, num_trees_cvs => [5, 10], k_cvs => [2, 3], nu_q_cvs => [{3, 0.9}]}),
           {ok, #{model := Tuned, cv_stats := Stats}} = bartmachine:bart_machine_cv(X, Time, Tries),
           same('tuned.stats', Want, lists:append([maps:get(Key, Stats) || Key <- [k, nu, q, num_trees, oos_error, alpha]])),
           {ok, #{mean := Mean}} = bartmachine:predict(Tuned, [{Name, lists:sublist(Values, 9)} || {Name, Values} <- X], #{}),
           same('tuned.mean', Want, Mean),
           ?assertEqual(log_response, bartmachine:kind(Tuned)),

           {ok, #{predictions := [P], pointwise_log_density := [Pointwise]} = Hetero} =
               bartmachine:k_fold_cv(X, Time, (O(2))#{folds_vec => Folds, heteroskedastic => true, num_variance_trees => 5, loss_function => log_density}),
           same('cv_hetero.y_hat', Want, P),
           same('cv_hetero.pointwise_log_density', Want, Pointwise),
           [same(Key, Want, maps:get(Name, Hetero)) || {Key, Name} <- [{'cv_hetero.L1_err', l1}, {'cv_hetero.L2_err', l2}, {'cv_hetero.rmse', rmse},
                                                                      {'cv_hetero.PseudoRsq', pseudo_rsq}, {'cv_hetero.log_density', log_density}]],
           {ok, #{model := Either, cv_stats := Compared}} = bartmachine:bart_machine_cv(X, Time, Tries#{heteroskedastic_cvs => [false, true], num_variance_trees => 5}),
           same('tuned_hetero.stats', Want, lists:append([maps:get(Key, Compared) || Key <- [k, nu, q, num_trees, oos_error, alpha, heteroskedastic]])),
           {ok, #{mean := EitherMean}} = bartmachine:predict(Either, [{Name, lists:sublist(Values, 9)} || {Name, Values} <- X], #{}),
           same('tuned_hetero.mean', Want, EitherMean),
           {ok, #{log_response := true, heteroskedastic := IsHetero}} = bartmachine:extended_info(Either),
           ?assertEqual(hd(maps:get(heteroskedastic, Compared)) == 1, IsHetero),
           WithZero = [0 | tl(Time)],
           has(bartmachine:bart_machine(X, WithZero, O(1)), "needs y > 0"),
           has(bartmachine:k_fold_cv(X, WithZero, O(1)), "needs y > 0"),
           has(bartmachine:bart_machine(X, Event, O(1)), "for regression"),
           has(bartmachine:bart_machine_extended(X, Time, (O(1))#{censored => [E =:= <<"0">> || E <- Event]}), "does not support censored"),
           has(bartmachine:cov_importance_test(X, Time, (O(1))#{num_permutations => 2}), "response_transform"),
           has(bartmachine:replicates(X, Time, 1, O(1)), "response_transform"),
           {error, {invalid, _}} = bartmachine:bart_machine(X, Time, (O(1))#{response_transform => sqrt})
       end).

refusals_test_() ->
    ?T(begin
           #{x := X, y := Y, level := Level} = data(),
           O = options(1),
           Fit = fun(Opts) -> bartmachine:bart_machine_extended(X, Y, maps:merge(O, Opts)) end,
           has(Fit(#{}), "none of the parts"),
           has(Fit(#{linear_covariates => [x9]}), "x9"),
           has(Fit(#{linear_covariates => [g]}), "numbers"),
           has(Fit(#{linear_covariates => [x1, x1]}), "twice"),
           has(Fit(#{linear_covariates => x1}), "list of names"),
           has(Fit(#{random_intercepts => x1}), "factor"),
           has(Fit(#{y_upper => [V - 1 || V <- Y]}), "below y"),
           has(Fit(#{y_upper => tl(Y)}), "rows"),
           has(Fit(#{y_upper => Y, censored => [false || _ <- Y]}), "not both"),
           has(Fit(#{censored => [true]}), "per row"),
           has(Fit(#{censored => Y}), "true or false"),
           has(Fit(#{linear_covariates => [x1, x2], random_intercepts => g}), "at least one predictor"),
           has(Fit(#{heteroskedastic => true, no_such_option => 1}), "no option"),
           Ordinal = fun(Levels, Opts) -> bartmachine:bart_machine_ordinal(X, Level, Levels, maps:merge(O, Opts)) end,
           has(Ordinal([low, mid, top], #{}), "not one of the levels"),
           has(Ordinal([low, mid, high, top], #{}), "every level"),
           has(Ordinal([low, low, high], #{}), "different"),
           has(Ordinal([low, mid, high], #{ordinal_link => logit}), "ordinal_link must be one of"),
           Flag = bartmachine:new_stop(),
           bartmachine:stop(Flag),
           ?assertEqual({error, interrupted}, Fit(#{heteroskedastic => true, stop => Flag})),
           ?assertEqual({error, interrupted}, Ordinal([low, mid, high], #{stop => Flag})),
           {ok, Mixed} = bartmachine:from_binary(file(mixed)),
           {ok, #{linear_covariates := [<<"x2">>], random_intercepts := <<"g">>, groups := [<<"a">>, <<"b">>, <<"c">>], labels := []}} =
               bartmachine:extended_info(Mixed),
           {error, {invalid, _}} = bartmachine:extended_info(3)
       end).

%% ---- Bayesian causal forests

forest_test_() ->
    #{x := X} = data(),
    [?T(forest(Name, Scores)) || {Name, Scores} <- [{bcf, undefined}, {bcf_given, [0.3 + 0.4 * V || V <- element(2, hd(X))]}]].

forest(Name, Scores) ->
    #{x := X, y := Y, treatment := Treatment} = data(),
    Want = expected(Name),
    Make = fun(Threads) -> {ok, M} = bartmachine:bart_machine_bcf(X, Treatment, Y, (options(Threads))#{num_effect_trees => 5, propensity => Scores}), M end,
    Fitted = Make(2),
    {ok, Bytes} = bartmachine:to_binary(Fitted),
    ?assert({ok, Bytes} =:= bartmachine:to_binary(Make(1))),
    case Name of
        bcf -> ?assertEqual(maps:get(<<"bcf.md5">>, texts()), binary:encode_hex(erlang:md5(Bytes), lowercase));  % R's file is too large to keep
        _ -> ?assert(Bytes =:= file(Name))
    end,
    {ok, Loaded} = bartmachine:from_binary(Bytes),
    ?assert({ok, Bytes} =:= bartmachine:to_binary(Loaded)),
    ?assertEqual({ok, bcf}, bartmachine:kind_of(Bytes)),
    Nine = [{Column, lists:sublist(Values, 9)} || {Column, Values} <- X],
    Given = case Scores of undefined -> #{}; _ -> #{propensity => lists:sublist(Scores, 9)} end,
    [begin
         {ok, Effects} = bartmachine:bcf_effects(M, Nine, Given),
         [same(Key, Want, maps:get(Key, Effects)) || Key <- [ate_draws, cate_mean, cate_draws, cate_lower, cate_upper, mu_0, mu_1]],
         {ok, #{ate_draws := Draws, num_units := [Units], num_treated := [Treated]}} = bartmachine:summary_values(M),
         same(ate_draws_training, Want, Draws),
         ?assertEqual({80, round(lists:sum(Treatment))}, {round(Units), round(Treated)}),
         same_text(Name, State, bartmachine:summary(M)),
         ?assertEqual({ok, #{kind => bcf, num_samples => 100, num_trees => 10, num_effect_trees => 5, estimated_propensity => Scores =:= undefined,
                             columns => [{<<"x1">>, []}, {<<"x2">>, []}, {<<"g">>, [<<"a">>, <<"b">>, <<"c">>]}]}}, bartmachine:bcf_info(M)),
         {[Warning], {ok, _}} = warned(fun() -> bartmachine:bcf_effects(M, Nine ++ [{extra, lists:seq(1, 9)}], Given#{verbose => true}) end),
         ?assertNotEqual(nomatch, string:find(Warning, "    extra\n")),
         {[], {ok, _}} = warned(fun() -> bartmachine:bcf_effects(M, Nine, Given#{verbose => true}) end)
     end || {State, M} <- [{<<"fit">>, Fitted}, {<<"loaded">>, Loaded}]],
    {ok, Averages} = bartmachine:summary_values(Fitted),
    {ok, AtTraining} = bartmachine:bcf_fit_results(Fitted),
    All = maps:merge(AtTraining, Averages),
    [same(Key, Want, maps:get(binary_to_atom(What), All)) || Key := _ <- Want, <<"causal.", What/binary>> <- [atom_to_binary(Key)]],
    same(propensity, Want, maps:get(propensity, AtTraining)),
    {ok, Effects} = bartmachine:tidy(Fitted),  % R's estimates, column by column
    same('causal.estimates', Want, [maps:get(Key, Row) || Key <- [estimate, std_error, conf_low, conf_high], Row <- Effects]),
    same('causal.num_averaged', Want, [N || #{n := N} <- Effects]),
    {ok, Units} = bartmachine:augment(Fitted, Treatment),
    ?assertEqual(maps:get(cate_mean, AtTraining), [C || #{cate := C} <- Units]),
    ?assertEqual([case Z == 1 of true -> B; false -> A end || {Z, A, B} <- lists:zip3(Treatment, maps:get(mu_0, AtTraining), maps:get(mu_1, AtTraining))],
                 [F || #{fitted := F} <- Units]),
    has(bartmachine:tidy(Loaded), "fitted in this node"),
    has(bartmachine:augment(Loaded, Treatment), "training rows"),
    ?assertEqual({ok, #{}}, bartmachine:bcf_fit_results(Loaded)),
    Scores =:= undefined orelse has(bartmachine:bcf_effects(Fitted, Nine, #{}), "propensity scores"),
    {error, {invalid, _}} = bartmachine_nif:extended_deserialize(Bytes),
    {error, {invalid, _}} = bartmachine:extended_info(Fitted).

forest_options_test_() ->
    ?T(begin
           #{x := X, y := Y, treatment := Treatment} = data(),
           #{num_trees := 200, num_burn_in := 500, num_samples := 1000, num_effect_trees := 50, effect_alpha := 0.25, overlap_rule := sd,
             propensity := undefined} = bartmachine:default_bcf_options(),
           O = options(1),
           Fit = fun(Z, Opts) -> bartmachine:bart_machine_bcf(X, Z, Y, maps:merge(O, Opts)) end,
           has(Fit([1 || _ <- Y], #{}), "both values"),
           has(Fit(tl(Treatment), #{}), "rows"),
           has(Fit(Treatment, #{propensity => [0.5]}), "rows"),
           has(Fit(Treatment, #{overlap_rule => other}), "overlap_rule"),
           has(Fit(Treatment, #{num_variance_trees => 5}), "no option"),
           Flag = bartmachine:new_stop(),
           bartmachine:stop(Flag),
           ?assertEqual({error, interrupted}, Fit(Treatment, #{stop => Flag})),
           {ok, Small} = bartmachine:bart_machine_bcf(X, Treatment, Y, #{num_samples => 4, num_burn_in => 2, num_chains => 1, seed => 1}),
           {ok, #{num_trees := 200, num_effect_trees := 50}} = bartmachine:bcf_info(Small)
       end).

%% A column in which everything is missing has no type of its own: in new data it is what it was in training, and in training it is a column of numbers.
%% infinity is a number. (The crash corpus, scripts/crash_corpus/languages/, found them refused.)
missing_columns_and_infinity_test_() ->
    ?T(begin
        N = 40,
        Y = [(I rem 7) + 0.1 * I || I <- lists:seq(1, N)],
        X = [{a, [float(I * 17 rem N) || I <- lists:seq(1, N)]}, {g, [lists:nth(1 + I rem 3, [<<"u">>, <<"v">>, <<"w">>]) || I <- lists:seq(1, N)]},
             {h, [lists:nth(1 + I rem 2, [<<"p">>, <<"q">>]) || I <- lists:seq(1, N)]}],
        Opts = #{num_trees => 5, num_burn_in => 5, num_samples => 10, num_chains => 1, seed => 1, use_missing_data => true},
        New = [{a, [nan, nan]}, {g, [nan, nan]}, {h, [nan, nan]}],
        {ok, M} = bartmachine:bart_machine(X, Y, Opts),
        {ok, [_, _]} = bartmachine:predict(M, New),
        {ok, E} = bartmachine:bart_machine_extended(X, Y, Opts#{heteroskedastic => true}),
        {ok, #{mean := [_, _]}} = bartmachine:predict(E, New),
        {ok, R} = bartmachine:bart_machine_extended(X, Y, Opts#{random_intercepts => h}),
        {ok, #{mean := [_, _]}} = bartmachine:predict(R, New),
        {ok, C} = bartmachine:bart_machine_count(X, [I rem 5 || I <- lists:seq(1, N)], Opts),
        {ok, _} = bartmachine:predict(C, New),
        {ok, Empty} = bartmachine:bart_machine([{m, lists:duplicate(N, nan)} | X], Y, Opts),
        {ok, #{columns := Columns}} = bartmachine:info(Empty),
        ?assertEqual({<<"m">>, []}, lists:keyfind(<<"m">>, 1, Columns)),
        {ok, I} = bartmachine:bart_machine([{i, [infinity, neg_infinity | lists:seq(3, N)]} | X], Y, Opts#{s_sq_y => variance}),
        {ok, [_]} = bartmachine:predict(I, [{i, [infinity]}, {a, [1.0]}, {g, [<<"u">>]}, {h, [<<"p">>]}]),
        {error, _} = bartmachine:bart_machine([{i, [<<"text">> | lists:seq(2, N)]} | X], Y, Opts)
    end).

forest_imputes_test_() ->
    ?T(begin
           #{x := [{x1, X1}, {x2, X2}, {g, G}] = X, y := Y, treatment := Treatment} = data(),
           Few = (options(2))#{num_trees => 5, num_effect_trees => 3, num_burn_in => 10, num_samples => 20, num_chains => 1},
           #{impute := true} = bartmachine:default_bcf_options(),
           Rows = fun(From, To) -> [{Name, lists:sublist(V, From, To - From + 1)} || {Name, V} <- X] end,
           Holes = [{x1, X1}, {x2, lists:duplicate(9, nan) ++ lists:nthtail(9, X2)}, {g, lists:sublist(G, 4) ++ lists:duplicate(8, undefined) ++ lists:nthtail(12, G)}],
           {ok, Model} = bartmachine:bart_machine_bcf(Holes, Treatment, Y, Few),
           {ok, Text} = bartmachine:summary(Model),
           ?assertNotEqual(nomatch, string:find(Text, "missing values imputed: 9 of x2, 8 of g")),
           {ok, One} = bartmachine:bart_machine_bcf(Holes, Treatment, Y, Few#{num_threads => 1}),
           ?assertEqual(bartmachine:to_binary(Model), bartmachine:to_binary(One)),
           {ok, #{cate_mean := Effects}} = bartmachine:bcf_effects(Model, Holes, #{}),
           {ok, #{cate_mean := Fitted}} = bartmachine:bcf_fit_results(Model),
           ?assert(lists:all(fun({A, B}) -> abs(A - B) < 1.0e-12 end, lists:zip(Effects, Fitted))),
           Blank = fun(Missing) -> {ok, #{cate_mean := R}} = bartmachine:bcf_effects(Model, [hd(Rows(1, 3)), {x2, [Missing, Missing, Missing]}, {g, [Missing, Missing, Missing]}], #{}), R end,
           ?assert(lists:all(fun is_float/1, Blank(nan))),  % the columns keep the types of the training data
           ?assertEqual(Blank(nan), Blank(undefined)),
           has(bartmachine:bcf_effects(Model, [{x1, [nan]}, {x2, [0.5]}, {g, [a]}], #{}), "had none"),
           {ok, _} = bartmachine:check_causal_assumptions(Model, Holes, #{k_folds => 2, seed => 1, plot => false}),
           has(bartmachine:bart_machine_bcf(Holes, Treatment, Y, Few#{impute => false}), "missing values"),
           {ok, Bytes} = bartmachine:to_binary(Model),
           {ok, Loaded} = bartmachine:from_binary(Bytes),
           Draws = fun(M) -> {ok, #{cate_draws := R}} = bartmachine:bcf_effects(M, Rows(20, 25), #{}), R end,
           ?assertEqual(Draws(Model), Draws(Loaded)),
           has(bartmachine:bcf_effects(Loaded, Holes, #{}), "no models to impute")
       end).
