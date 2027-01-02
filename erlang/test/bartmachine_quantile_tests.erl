-module(bartmachine_quantile_tests).
-include_lib("eunit/include/eunit.hrl").

%% The models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers and texts, fitted and loaded.

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).

read(Parts) -> {ok, Bin} = file:read_file(filename:join([?REFERENCE | Parts])), Bin.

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
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global]), {Key, [number(V) || V <- Values]} end
                    || Line <- binary:split(read(["quantile", Name ++ ".txt"]), <<"\n">>, [global, trim_all])]).

same(Want, Key, [Row | _] = Rows) when is_list(Row) -> same(Want, Key, lists:append(transpose(Rows)));
same(Want, Key, Values) ->
    Expected = maps:get(Key, Want),
    ?assertEqual({Key, length(Expected)}, {Key, length(Values)}),
    ?assertEqual({Key, []}, {Key, [{A, B} || {A, B} <- lists:zip(Expected, Values), A /= B]}).

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

data() ->
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(read(["wrappers", "data.csv"]), <<"\n">>, [global, trim_all])],
    D = maps:from_list([{H, [lists:nth(J, R) || R <- Rows]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)]),
    Numbers = fun(Name) -> [number(V) || V <- maps:get(Name, D)] end,
    {[{x1, Numbers(<<"x1">>)}, {x2, Numbers(<<"x2">>)}, {g, maps:get(<<"g">>, D)}], Numbers(<<"y">>)}.

options() -> #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 2, seed => 7, num_threads => 2}.

has({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

models_test_() ->
    [?T(model(Name, Given)) || {Name, Given} <- [{"upper", #{quantile => 0.8}}, {"upper_k2", #{quantile => 0.8, k => 2}},
                                                 {"mixed", #{quantile => 0.3, linear_covariates => [x2], random_intercepts => g}}]].

model(Name, #{quantile := Quantile} = Given) ->
    {X, Y} = data(),
    Want = expected(Name),
    File = read(["quantile", Name ++ ".bart"]),
    Opts = maps:merge(options(), Given),
    {ok, One} = bartmachine:bart_machine_extended(X, Y, Opts#{num_threads => 1}),
    {ok, Fitted} = bartmachine:bart_machine_extended(X, Y, Opts),
    ?assertEqual({ok, File}, bartmachine:to_binary(One)),
    Name =:= "mixed" orelse begin
        {ok, Plain} = bartmachine:bart_machine(X, Y, Opts),
        ?assertEqual({ok, File}, bartmachine:to_binary(Plain))
    end,
    {ok, Loaded} = bartmachine:from_binary(File),
    Last = fun([A | _] = V, x) -> lists:sublist(V, 9) ++ [A]; (V, g) -> lists:sublist(V, 9) ++ [case Name of "mixed" -> <<"d">>; _ -> hd(V) end] end,
    New = [{Column, Last(V, case Column of g -> g; _ -> x end)} || {Column, V} <- X],
    Texts = [binary:split(Part, <<"\n">>) || Part <- binary:split(<<"\n", (read(["quantile", "messages.txt"]))/binary>>, <<"\n== ">>, [global, trim_all])],
    [begin
         ?assertEqual({ok, File}, bartmachine:to_binary(M)),
         {ok, Info} = bartmachine:extended_info(M),
         ?assertMatch(#{kind := quantile, quantile := Quantile, log_response := false}, Info),
         {ok, #{y_hat := Predicted, mean := Predicted} = All} = bartmachine:predict(M, New, #{keep_draws => true}),
         P = maps:remove(y_hat, All),
         ?assertEqual([draws, lower, mean, upper], lists:sort(maps:keys(P))),
         [same(Want, atom_to_binary(Key), Values) || Key := Values <- P],
         Name =:= "mixed" andalso begin
             {ok, Part} = bartmachine:get_linear_part(M),
             [same(Want, atom_to_binary(Key), Values) || Key := Values <- Part]
         end,
         {ok, Text} = bartmachine:summary(M),
         Masked = re:replace(Text, "built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", [{return, binary}]),
         [OfR] = [T || [N, T] <- Texts, N =:= iolist_to_binary([Name, ".", State])],
         ?assertEqual(string:trim(OfR, trailing, "\n"), string:trim(Masked, trailing, "\n")),
         {ok, Test} = bartmachine:bart_predict_for_test_data(M, X, lists:reverse(Y)),
         #{y_hat := YHat, e := E, check_loss := Loss, pseudo_r1 := R1, share_below := Below} = Test,
         [same(Want, Key, V) || {Key, V} <- [{<<"test.y_hat">>, YHat}, {<<"test.e">>, E}, {<<"test.check_loss">>, [Loss]}, {<<"test.PseudoR1">>, [R1]}, {<<"test.share_below">>, [Below]}]],
         {ok, S} = bartmachine:summary_values(M),
         {ok, G} = bartmachine:glance(M),
         Keys = [quantile, prior_k, sigsq_mean] ++ [K || State =:= "fit", K <- [check_loss, 'PseudoR1', share_below, rhat, sig_sq_est]],
         [same(Want, <<"summary.", (atom_to_binary(K))/binary>>, [maps:get(K, S)]) || K <- Keys],
         ?assertNot(is_map_key(rmse, S)),
         ?assertMatch(#{sigma := undefined, rmse := undefined, r_squared := undefined, quantile := Quantile}, G),
         [GLoss, GR1] = [case State of "fit" -> hd(maps:get(K, Want)); _ -> undefined end || K <- [<<"glance.check_loss">>, <<"glance.pseudo.r1">>]],
         ?assertMatch(#{check_loss := GLoss, pseudo_r1 := GR1}, G),
         {ok, Trees} = bartmachine:extended_trees(M),
         {ok, Sigsqs} = bartmachine:get_sigsqs(Trees),
         same(Want, <<"sigsqs">>, Sigsqs),
         No = "does not support quantile models (this one was built with quantile = 0.",
         has(bartmachine:calc_prediction_intervals(Trees, X), No),
         has(bartmachine:check_assumption_error_normality(M, #{plot => false}), No),
         has(bartmachine:summary(M, #{new_data => X, new_y => Y}), No)
     end || {State, M} <- [{"fit", Fitted}, {"loaded", Loaded}]].

cross_validation_test_() ->
    ?T(begin
        {X, Y} = data(),
        Want = expected("cv"),
        Folds = [1 + I rem 3 || I <- lists:seq(0, length(Y) - 1)],
        [begin
             {ok, #{predictions := [P], check_loss := Loss, pseudo_r1 := R1, share_below := Below, oos_error := Error} = R} =
                 bartmachine:k_fold_cv(X, Y, maps:merge((options())#{quantile => 0.8, folds_vec => Folds, k_folds => 3}, Given)),
             [same(Want, <<Name/binary, ".", Key/binary>>, V) || {Key, V} <- [{<<"y_hat">>, P}, {<<"check_loss">>, Loss}, {<<"PseudoR1">>, R1}, {<<"share_below">>, Below}]],
             ?assertEqual({Loss, false}, {Error, is_map_key(rmse, R)})
         end || {Name, Given} <- [{<<"upper">>, #{}}, {<<"upper_k2">>, #{k => 2}}]]
    end).

refusals_test_() ->
    ?T(begin
        {X, Y} = data(),
        File = fun(Given) -> {ok, M} = bartmachine:bart_machine(X, Y, maps:merge(options(), Given)), {ok, Bin} = bartmachine:to_binary(M), Bin end,
        ?assertEqual(File(#{quantile => 0.8}), File(#{quantile => 0.8, k => 5})),
        ?assertNotEqual(File(#{quantile => 0.8}), File(#{quantile => 0.8, k => 2})),
        ?assertEqual(File(#{}), File(#{k => 2, quantile => undefined})),
        ?assertMatch(#{k := undefined, quantile := undefined}, bartmachine:default_options()),
        Refused = fun(Part, Given) -> has(bartmachine:bart_machine_extended(X, Y, maps:merge((options())#{quantile => 0.5}, Given)), Part) end,
        [Refused("strictly between 0 and 1", #{quantile => P}) || P <- [0, 1, -0.1, 1.1]],
        Refused("k must be positive", #{k => 0}),
        Refused("censored", #{censored => [true || _ <- Y]}),
        Refused("heteroskedastic", #{heteroskedastic => true}),
        Refused("exp() of the predictions", #{response_transform => log}),
        Refused("num_warm_start", #{num_warm_start => 2}),
        Half = (options())#{quantile => 0.5},
        has(bartmachine:bart_machine(X, [case V > 1 of true -> <<"a">>; false -> <<"b">> end || V <- Y], Half), "must be numeric"),
        has(bartmachine:bart_machine_cv(X, Y, Half#{k_folds => 2}), "check loss"),
        {ok, Plain} = bartmachine:bart_machine_extended(X, Y, (options())#{linear_covariates => [x2]}),
        has(bartmachine:bart_predict_for_test_data(Plain, X, Y), "for quantile models")
    end).
