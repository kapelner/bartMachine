-module(bartmachine_nonparametric_errors_tests).
-include_lib("eunit/include/eunit.hrl").

%% Models with nonparametric errors against bindings/reference/dpm (what R gives: make_dpm_reference.R): the same model files, numbers (==) and texts, fitted and loaded

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).

path(Parts) -> filename:join([?REFERENCE | Parts]).
file(Name) -> {ok, Bin} = file:read_file(path(["dpm", atom_to_list(Name) ++ ".bart"])), Bin.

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
    {ok, Bin} = file:read_file(path(["dpm", atom_to_list(Name) ++ ".txt"])),
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global]), {Key, [number(V) || V <- Values]} end
                    || Line <- binary:split(Bin, <<"\n">>, [global, trim_all])]).

same_text(Key, Text) ->
    {ok, Bin} = file:read_file(path(["dpm", "messages.txt"])),
    Texts = maps:from_list([begin [Name, T] = binary:split(Part, <<"\n">>), {Name, string:trim(T, trailing, "\n")} end
                            || Part <- binary:split(<<"\n", Bin/binary>>, <<"\n== ">>, [global, trim_all])]),
    Masked = re:replace(Text, "built in [0-9.e-]+ secs on [0-9]+ cores?,", "built in <time> secs on 2 cores,", [{return, binary}]),
    ?assertEqual({Key, maps:get(Key, Texts)}, {Key, string:trim(Masked, trailing, "\n")}).

%% a matrix (a list of rows) column by column, as the file has it
transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) when is_list(Values) -> Values;
flat(Value) -> [Value].

same(Key, Want, Values) ->
    Expected = maps:get(Key, Want),
    Got = flat(Values),
    ?assertEqual({Key, length(Expected)}, {Key, length(Got)}),
    ?assertEqual({Key, []}, {Key, [{A, B} || {A, B} <- lists:zip(Expected, Got), A /= B]}).

%% of a map of results those named
same_all(Prefix, Keys, Want, Results) -> [same(<<Prefix/binary, (atom_to_binary(Key))/binary>>, Want, maps:get(Key, Results)) || Key <- Keys].

has({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

options(Threads) -> (bartmachine_extended_tests:options(Threads))#{nonparametric_errors => true}.

%% the predictors and the options of a model
model(plain, X) -> {X, #{}};
model(linear, X) -> {X, #{linear_covariates => [x2], error_prior => #{nu => 5, q => 0.9, mean_scale => 5, concentration => 0.7}}};
model(missing, X) ->
    {x2, X2} = lists:keyfind(x2, 1, X),
    With = [case I rem 7 of 2 -> undefined; _ -> V end || {I, V} <- lists:zip(lists:seq(0, length(X2) - 1), X2)],
    {lists:keyreplace(x2, 1, X, {x2, With}), #{use_missing_data => true, error_prior => #{max_clusters => 20, power => 0}}};
model(mean, X) -> {X, #{s_sq_y => variance}}.

reference_test_() -> [?T(reference(Name)) || Name <- [plain, linear, missing, mean]].

reference(Name) ->
    #{x := Data, y := Y} = bartmachine_extended_tests:data(),
    {X, More} = model(Name, Data),
    Want = expected(Name),
    Bytes = file(Name),
    {ok, One} = bartmachine:bart_machine_extended(X, Y, maps:merge(options(1), More)),
    {ok, Fitted} = case Name of
                       linear -> bartmachine:bart_machine_extended(X, Y, maps:merge(options(2), More));
                       _ -> bartmachine:bart_machine(X, Y, maps:merge(options(2), More))
                   end,
    ?assert({ok, Bytes} =:= bartmachine:to_binary(One)),
    ?assertEqual({ok, nonparametric_errors}, bartmachine:kind_of(Bytes)),
    {ok, Loaded} = bartmachine:bart_machine_load(path(["dpm", atom_to_list(Name) ++ ".bart"])),
    Rows = [{Column, lists:sublist(Values, 9)} || {Column, Values} <- X],
    HeldOut = #{new_data => X, new_y => lists:reverse(Y)},
    [begin
         ?assert({ok, Bytes} =:= bartmachine:to_binary(M)),
         {ok, #{kind := nonparametric_errors, nonparametric_errors := true, heteroskedastic := false}} = bartmachine:extended_info(M),
         {ok, Predicted} = bartmachine:predict(M, Rows, #{keep_draws => true}),
         same_all(<<>>, [mean, lower, upper, draws, prediction_lower, prediction_upper], Want, Predicted),
         {ok, #{prediction_lower := Lower, prediction_upper := Upper}} = bartmachine:predict(M, Rows, #{conf_level => 0.8}),
         same(<<"prediction_80_lower">>, Want, Lower),
         same(<<"prediction_80_upper">>, Want, Upper),
         {ok, #{density_posterior_samples := Draws} = Density} = bartmachine:get_error_density(M),
         ?assertEqual({6, 201, 100}, {map_size(Density), length(Draws), length(hd(Draws))}),
         same_all(<<"density.">>, [grid, density, intervals, num_clusters, concentration], Want, Density),
         {ok, At} = bartmachine:get_error_density(M, #{grid => [-1, -0.5, 0, 0.5, 1], conf_level => 0.8}),
         same_all(<<"density_at.">>, [density, intervals, density_posterior_samples], Want, At),
         {ok, Trees} = bartmachine:extended_trees(M),
         {ok, Sigsqs} = bartmachine:get_sigsqs(Trees),
         same(<<"sigsqs">>, Want, Sigsqs),
         Name =:= linear andalso begin {ok, #{beta := Beta}} = bartmachine:get_linear_part(M), same(<<"beta">>, Want, Beta) end,
         {ok, Text} = bartmachine:summary(M),
         same_text(<<(atom_to_binary(Name))/binary, ".", State/binary>>, Text),
         {ok, Errors} = bartmachine:summary_values(M, HeldOut),
         same_all(<<"errors.">>, [held_out_n, held_out_rmse, held_out_coverage], Want, Errors)
     end || {State, M} <- [{<<"fit">>, Fitted}, {<<"loaded">>, Loaded}]],
    Name =:= plain andalso begin {ok, With} = bartmachine:summary(Fitted, HeldOut), same_text(<<"plain.held_out">>, With) end,
    {ok, Summary} = bartmachine:summary_values(Fitted),
    ?assertNot(is_map_key(normality_p_val, Summary)),
    same_all(<<"summary.">>, [sigsq_mean, num_clusters_mean, rmse, rhat], Want, Summary),
    [PValue] = maps:get(<<"summary.zero_mean_p_val">>, Want),
    ?assert(abs(maps:get(zero_mean_p_val, Summary) - PValue) < 1.0e-9),  % R's own t-test
    {ok, #{text := Convergence}} = bartmachine:bart_machine_convergence_diagnostics(Fitted, X),
    same_text(<<(atom_to_binary(Name))/binary, ".convergence">>, Convergence),
    has(bartmachine:check_assumption_error_normality(Fitted), "does not assume normal errors").

refusals_test_() ->
    ?T(begin
           #{x := X, y := Y} = bartmachine_extended_tests:data(),
           #{nonparametric_errors := false, error_prior := undefined} = bartmachine:default_options(),
           Fit = fun(More) -> bartmachine:bart_machine_extended(X, Y, maps:merge(options(2), More)) end,
           has(Fit(#{heteroskedastic => true}), "heteroskedastic"),
           has(Fit(#{random_intercepts => g}), "random_intercepts"),
           has(Fit(#{censored => [V > 1 || V <- Y]}), "censored"),
           has(Fit(#{response_transform => log}), "response_transform"),
           has(Fit(#{num_warm_start => 2}), "num_warm_start"),
           has(Fit(#{error_prior => #{nu => 2}}), "above 2"),
           has(Fit(#{error_prior => #{max_clusters => 1}}), "max_clusters"),
           has(Fit(#{error_prior => #{df => 2}}), "it has df"),
           has(Fit(#{error_prior => 3}), "must be a map"),
           has(bartmachine:bart_machine(X, Y, (options(2))#{nonparametric_errors => false, error_prior => #{nu => 5}}), "only used with"),
           has(bartmachine:bart_machine(X, [case V > 1 of true -> a; false -> b end || V <- Y], options(2)), "numeric response"),
           [has(Refused, "nonparametric_errors") || Refused <- [bartmachine:k_fold_cv(X, Y, options(2)), bartmachine:bart_machine_cv(X, Y, maps:remove(num_trees, options(2))),
                                                                bartmachine:cov_importance_test(X, Y, (options(2))#{num_permutations => 2}),
                                                                bartmachine:replicates(X, Y, 1, options(2))]],
           {ok, Other} = bartmachine:bart_machine_load(path(["extended", "heteroskedastic.bart"])),
           has(bartmachine:get_error_density(Other), "not built with nonparametric_errors"),
           {ok, Model} = bartmachine:from_binary(file(plain)),
           has(bartmachine:get_error_density(Model, #{grid => []}), "grid"),
           has(bartmachine:get_error_density(Model, #{conf_level => 1}), "conf_level")
       end).
