-module(bartmachine_posterior_summary_tests).
-include_lib("eunit/include/eunit.hrl").

%% summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R): every number exactly, and R's two warnings

-export([log/2]).  % a handler of logger

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).
-define(NO, "is for regression: the predictions of this model are the posterior means of class probabilities").

read(Parts) -> {ok, Bin} = file:read_file(filename:join([?REFERENCE | Parts])), Bin.

number(Text) ->
    try binary_to_float(Text)
    catch error:badarg ->
        case binary:split(Text, <<"e">>) of
            [Mantissa, Exponent] -> binary_to_float(<<Mantissa/binary, ".0e", Exponent/binary>>);
            _ -> float(binary_to_integer(Text))
        end
    end.

want() ->
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global]), {binary_to_list(Key), [number(V) || V <- Values]} end
                    || Line <- binary:split(read(["posterior_summary", "numbers.txt"]), <<"\n">>, [global, trim_all])]).

warnings() -> binary:split(read(["posterior_summary", "warnings.txt"]), <<"\n">>, [global, trim_all]).

data(Folder, Group) ->
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(read([Folder, "data.csv"]), <<"\n">>, [global, trim_all])],
    D = maps:from_list([{H, [lists:nth(J, R) || R <- Rows]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)]),
    Numbers = fun(Name) -> [number(V) || V <- maps:get(Name, D)] end,
    {[{x1, Numbers(<<"x1">>)}, {x2, Numbers(<<"x2">>)}, {Group, maps:get(atom_to_binary(Group), D)}], Numbers}.

same(Want, Key, Values) -> ?assertEqual({Key, maps:get(Key, Want)}, {Key, Values}).

key(Parts) -> lists:flatten(lists:join(".", [case P of _ when is_atom(P) -> atom_to_list(P); _ -> P end || P <- Parts])).

log(#{level := warning, msg := {Format, Arguments}}, #{config := #{to := Pid}}) when is_list(Arguments) ->
    Pid ! {logged, unicode:characters_to_binary(io_lib:format(Format, Arguments))}, ok;
log(_, _) -> ok.

%% {the warnings of Call(), its value}
warned(Call) ->
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => #{to => self()}}),
    Value = try Call() after logger:remove_handler(?MODULE) end,
    {(fun Collect() -> receive {logged, Text} -> [Text | Collect()] after 0 -> [] end end)(), Value}.

refused({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

plain_test_() -> ?T(plain()).

plain() ->
    Want = want(),
    {X, Numbers} = data("regression", group),
    {ok, Model} = bartmachine:from_binary(read(["regression", "model.bart"])),
    [begin
         Opts = #{summarize_posterior_via => Via},
         {ok, YHat} = bartmachine:predict(Model, X, Opts),
         same(Want, key(["regression", Via]), YHat),
         {ok, #{l1 := L1, l2 := L2, rmse := Rmse}} = bartmachine:bart_predict_for_test_data(Model, X, lists:reverse(Numbers(<<"y">>)), Opts),
         [same(Want, key(["test", Via, What]), [V]) || {What, V} <- [{"L1_err", L1}, {"L2_err", L2}, {"rmse", Rmse}]]
     end || Via <- [mean, median, mode]],
    refused(bartmachine:predict(Model, X, #{summarize_posterior_via => average}), "must be one of mean, median, mode").

extended_test_() ->
    [?T(extended(Name, Path)) || {Name, Path} <- [{"upper", ["quantile", "upper.bart"]}, {"heteroskedastic", ["extended", "heteroskedastic.bart"]},
                                                  {"of_log", ["extended", "of_log.bart"]}, {"unreliable", ["posterior_summary", "unreliable.bart"]}]].

extended(Name, Path) ->
    Want = want(),
    {X, Numbers} = data("wrappers", g),
    {ok, Model} = bartmachine:from_binary(read(Path)),
    [begin
         Bad = Name =:= "unreliable" andalso Via =:= mean,
         {Said, {ok, #{y_hat := YHat, mean := Mean} = P}} = warned(fun() -> bartmachine:predict(Model, X, #{summarize_posterior_via => Via, verbose => true}) end),
         ?assertEqual([hd(warnings()) || Bad], Said),
         same(Want, key([Name, Via]), YHat),
         same(Want, key([Name, mean]), Mean),
         Bad andalso same(Want, "unreliable_means", maps:get(unreliable_means, P)),
         Name =:= "upper" andalso begin
             {ok, #{check_loss := Loss, pseudo_r1 := R1, share_below := Below}} =
                 bartmachine:bart_predict_for_test_data(Model, X, lists:reverse(Numbers(<<"y">>)), #{summarize_posterior_via => Via}),
             [same(Want, key(["test_upper", Via, What]), [V]) || {What, V} <- [{"check_loss", Loss}, {"PseudoR1", R1}, {"share_below", Below}]]
         end
     end || Via <- [mean, median, mode]],
    (Name =:= "of_log" orelse Name =:= "unreliable") andalso begin %% the held-out RMSE is that of the means
        Given = #{new_data => X, new_y => Numbers(<<"time">>)},
        Warning = [hd(warnings()) || Name =:= "unreliable"],
        {Warning, {ok, #{unreliable_means := Count}}} = warned(fun() -> bartmachine:summary_values(Model, Given#{verbose => true}) end),
        ?assertEqual(case Name of "of_log" -> 0; _ -> round(hd(maps:get("unreliable_means", Want))) end, Count),
        {Warning, {ok, _}} = warned(fun() -> bartmachine:summary(Model, Given#{verbose => true}) end),
        {[], {ok, _}} = warned(fun() -> bartmachine:summary(Model, Given) end)
    end.

k_fold_test_() -> [?T(k_fold(Name)) || Name <- ["cv", "cv_hetero", "cv_log", "cv_unreliable"]].

k_fold(Name) ->
    Want = want(),
    {X, Numbers} = data("wrappers", g),
    Y = Numbers(case Name of "cv" -> <<"y">>; "cv_hetero" -> <<"y">>; _ -> <<"time">> end),
    Noise = #{heteroskedastic => true, num_variance_trees => 5},
    Given = case Name of
                "cv" -> #{};
                "cv_hetero" -> Noise;
                "cv_log" -> #{response_transform => log};
                "cv_unreliable" -> Noise#{response_transform => log, variance_prior_sd => 10}
            end,
    Opts = maps:merge(Given, #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 2, seed => 7, num_threads => 2, k_folds => 3,
                               folds_vec => [1 + I rem 3 || I <- lists:seq(0, length(Y) - 1)], verbose => true}),
    [begin
         {Said, {ok, #{predictions := [YHat], l1 := L1, l2 := L2, rmse := Rmse, pseudo_rsq := Rsq}}} =
             warned(fun() -> bartmachine:k_fold_cv(X, Y, Opts#{summarize_posterior_via => Via}) end),
         ?assertEqual([lists:last(warnings()) || Name =:= "cv_unreliable", Via =:= mean], Said),
         [same(Want, key([Name, Via, What]), V) || {What, V} <- [{"y_hat", YHat}, {"L1_err", L1}, {"L2_err", L2}, {"rmse", Rmse}, {"PseudoRsq", Rsq}]]
     end || Via <- [mean, median, mode]].

refused_test_() -> ?T(refusals()).

refusals() ->
    {X, Numbers} = data("wrappers", g),
    Y = Numbers(<<"y">>),
    {ok, Ordinal} = bartmachine:from_binary(read(["extended", "ordinal.bart"])),
    refused(bartmachine:predict(Ordinal, X, #{summarize_posterior_via => mode}), ?NO),
    Few = #{num_trees => 5, num_samples => 20, num_burn_in => 5, summarize_posterior_via => median},
    refused(bartmachine:k_fold_cv(X, [case V > 1 of true -> a; false -> b end || V <- Y], Few), ?NO),
    refused(bartmachine:k_fold_cv(X, [case V > 1.5 of true -> c; false when V > 0.8 -> b; false -> a end || V <- Y], Few#{levels => [a, b, c]}), ?NO).
