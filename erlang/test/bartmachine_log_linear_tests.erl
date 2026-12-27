-module(bartmachine_log_linear_tests).
-include_lib("eunit/include/eunit.hrl").

%% The log-linear models (Murray 2021), counts (bart_machine_count/3) and the multiclass method logit, against what R gives (bindings/reference/log_linear,
%% make_log_linear_reference.R): the bytes of the files, every number with == and R's texts.

-define(T(Body), {timeout, 900, fun() -> Body end}).

path(File) -> bartmachine_wrappers_tests:file(["log_linear", File]).
bytes(Name) -> {ok, B} = file:read_file(path(Name ++ ".bart")), B.

number(<<"nan">>) -> nan;
number(Text) -> [V] = bartmachine_wrappers_tests:nums([Text]), V.

expected(Name) ->
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global]), {Key, [number(V) || V <- Values]} end
                    || Line <- bartmachine_wrappers_tests:lines(path(Name ++ ".txt"))]).

text(Name) ->
    {ok, Bin} = file:read_file(path("messages.txt")),
    [Text] = [T || Part <- binary:split(<<"\n", Bin/binary>>, <<"\n== ">>, [global, trim_all]), [N, T] <- [binary:split(Part, <<"\n">>)], N =:= Name],
    string:trim(Text, trailing, "\n").

same_text(Name, Text) ->
    Masked = re:replace(Text, "built in [0-9.]+ secs", "built in <time> secs", [{return, binary}]),
    ?assertEqual({Name, text(Name)}, {Name, string:trim(Masked, trailing, "\n")}).

%% a matrix (a list of rows) column by column, as the file has it
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) when is_list(Values) -> Values;
flat(Value) -> [Value].
transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% every result <Prefix><what> of the reference is that of the map
same(Want, Prefix, Got) ->
    Names = [{Key, binary_to_atom(What)} || Key := _ <- Want, [<<>>, What] <- [binary:split(Key, Prefix)]],
    ?assertNotEqual([], Names),
    [?assert({Key, true} =:= {Key, maps:get(Key, Want) == flat(maps:get(What, Got))}) || {Key, What} <- Names].

settings() -> #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 2, seed => 7}.
data() -> bartmachine_wrappers_tests:csv(path("data.csv")).
column(D, Name) -> bartmachine_wrappers_tests:nums(maps:get(Name, D)).

%% the first rows of the covariates; with holes, x2 is missing in the rows 1, 4, 7, ...
rows(D, N, Holes) ->
    X2 = [case Holes andalso I rem 3 =:= 1 of true -> nan; false -> V end || {I, V} <- lists:enumerate(column(D, <<"x2">>))],
    [{x1, lists:sublist(column(D, <<"x1">>), N)}, {x2, lists:sublist(X2, N)}, {g, lists:sublist(maps:get(<<"g">>, D), N)}].

has({error, {invalid, Message}}, Part) -> ?assertNotEqual({Message, nomatch}, {Message, string:find(Message, Part)}).

counts_test_() -> [?T(counts(Name)) || Name <- ["poisson", "negative_binomial", "poisson_missing"]].

counts(Name) ->
    D = data(),
    Want = expected(Name),
    Holes = Name =:= "poisson_missing",
    Negative = Name =:= "negative_binomial",
    Exposure = case Holes of true -> undefined; false -> column(D, <<"exposure">>) end,
    Own = case Name of
              "poisson" -> #{exposure => Exposure};
              "negative_binomial" -> #{family => negative_binomial, exposure => Exposure, prior_sd => 0.7, dispersion_prior => [4, 2], conf_level => 0.9};
              "poisson_missing" -> #{use_missing_data => true, missing_indicators => true, k => 3, cov_prior_vec => [1, 2, 1, 1, 1, 1], interaction_constraints => [[x1], [x2, g]]}
          end,
    Y = column(D, case Negative of true -> <<"y_nb">>; false -> <<"y_poisson">> end),
    Key = fun(End) -> iolist_to_binary([Name, End]) end,
    {ok, Loaded} = bartmachine:bart_machine_load(path(Name ++ ".bart")),
    {ok, LoadedText} = bartmachine:summary(Loaded),
    same_text(Key(".loaded"), LoadedText),
    ?assertEqual({ok, #{}}, bartmachine:fit_results(Loaded)),
    Fits = [begin
                {ok, W} = bartmachine:bart_machine_count(rows(D, 80, Holes), Y, maps:merge(settings(), Own#{num_threads => Threads})),
                {ok, Text} = bartmachine:summary(W),
                same_text(Key(".fit"), Text),
                {ok, Fitted} = bartmachine:fit_results(W),
                case Negative of
                    true ->
                        ?assertEqual([dispersion_trace], maps:keys(Fitted)),
                        ?assert(flat(maps:get(dispersion_trace, Fitted)) == maps:get(<<"dispersion_trace">>, Want));
                    false -> ?assertEqual(#{}, Fitted)
                end,
                W
            end || Threads <- [1, 4]],
    First = rows(D, 10, Holes),
    Ten = case Exposure of undefined -> undefined; _ -> lists:sublist(Exposure, 10) end,
    [begin
         ?assertEqual(count, bartmachine:kind(W)),
         ?assert(bartmachine:to_binary(W) =:= {ok, bytes(Name)}),
         {ok, #{roles := [_]}} = bartmachine:wrapper_info(W),
         {ok, Expected} = bartmachine:predict(W, First, #{exposure => Ten, keep_draws => true}),
         same(Want, <<"expected.">>, Expected),
         {ok, Rates} = bartmachine:predict(W, First, #{conf_level => 0.8}),
         ?assertNot(maps:is_key(mean_draws, Rates)),
         same(Want, <<"rates.">>, Rates),
         {ok, #{num_rows := N, negative_binomial := [Flag], dispersion := Dispersion} = Summary} = bartmachine:summary_values(W),
         same(Want, <<"summary.">>, Summary#{n => N}),
         ?assert(Flag == case Negative of true -> 1; false -> 0 end),
         ?assert(Dispersion == maps:get(<<"dispersion">>, Want, []))
     end || W <- [Loaded | Fits]].

refusals_test_() ->
    ?T(begin
           D = data(),
           {X, First, Y, Exposure} = {rows(D, 80, false), rows(D, 10, false), column(D, <<"y_poisson">>), column(D, <<"exposure">>)},
           {ok, W} = bartmachine:bart_machine_load(path("poisson.bart")),
           ?assertEqual(bartmachine:predict(W, First, #{exposure => lists:duplicate(10, 10)}), bartmachine:predict(W, First, #{exposure => 10})),
           has(bartmachine:predict(W, First, #{exposure => 0}), "exposure must be positive"),
           has(bartmachine:predict(W, First, #{exposure => [1, 2]}), "exposure"),
           has(bartmachine:predict(W, First, #{seed => 1}), "seed"),
           Fit = fun(Counts, Opts) -> bartmachine:bart_machine_count(X, Counts, maps:merge(settings(), Opts)) end,
           has(Fit([V + 0.5 || V <- Y], #{}), "whole numbers"),
           has(Fit([-V || V <- Y], #{}), "not negative"),
           has(Fit([0 || _ <- Y], #{}), "All counts are 0"),
           has(Fit(tl(Y), #{}), "y must have"),
           has(bartmachine:bart_machine_count(rows(D, 80, true), Y, settings()), "missing"),
           [has(Fit(Y, Opts), Part)
            || {Opts, Part} <- [{#{exposure => [-V || V <- Exposure]}, "exposure must be positive"}, {#{exposure => tl(Exposure)}, "exposure must have"},
                                {#{family => binomial}, "family"}, {#{prior_sd => 0}, "prior_sd"}, {#{dispersion_prior => [0, 3]}, "dispersion_prior"},
                                {#{dispersion_prior => [1]}, "dispersion_prior"}, {#{sample_k => true}, "does not support sample_k"},
                                {#{num_warm_start => 5}, "does not support num_warm_start"}, {#{dispersed_starts => true}, "does not support dispersed_starts"},
                                {#{q => 0.99}, "q is for the error variance"}]],
           Flag = bartmachine:new_stop(),
           bartmachine:stop(Flag),
           ?assertEqual({error, interrupted}, Fit(Y, #{stop => Flag}))
       end).

three_classes() ->
    D = bartmachine_wrappers_tests:csv(bartmachine_wrappers_tests:file(["multiclass", "data.csv"])),
    {rows(D, 90, false), rows(D, 10, false), maps:get(<<"y">>, D)}.

logit_test_() ->
    ?T(begin
           Want = expected("logit"),
           {X, First, Y} = three_classes(),
           Opts = (settings())#{multiclass_method => logit},
           {ok, Loaded} = bartmachine:bart_machine_load(path("logit.bart")),
           {ok, LoadedText} = bartmachine:summary(Loaded),
           same_text(<<"logit.loaded">>, LoadedText),
           Fits = [begin
                       {Said, {ok, M}} = bartmachine_studies_tests:printed(fun() -> bartmachine:bart_machine(X, Y, Opts#{num_threads => Threads, verbose => true}) end),
                       same_text(<<"logit.messages">>, Said),
                       {ok, Text} = bartmachine:summary(M),
                       same_text(<<"logit.fit">>, Text),
                       {ok, Fitted} = bartmachine:multiclass_fit_results(M),
                       same(Want, <<"fit.">>, Fitted),
                       {ok, #{results := Results, text := Diagnosis}} = bartmachine:bart_machine_convergence_diagnostics(M, X, #{num_rows => 5}),
                       same_text(<<"logit.convergence">>, Diagnosis),
                       same(Want, <<"convergence.">>, Results),
                       M
                   end || Threads <- [1, 4]],
           [begin
                ?assertEqual(multiclass_logit, bartmachine:kind(M)),
                ?assert(bartmachine:to_binary(M) =:= {ok, bytes("logit")}),
                {ok, #{method := logit, reference_class := undefined}} = bartmachine:multiclass_info(M),
                {ok, Mean} = bartmachine:predict(M, First),
                ?assert(flat(Mean) == maps:get(<<"probabilities.mean">>, Want)),
                {ok, Draws} = bartmachine:bart_machine_get_posterior(M, First),
                Flat = [lists:nth(K, lists:nth(S, Row)) || K <- [1, 2, 3], S <- lists:seq(1, 100), Row <- Draws],
                ?assert(Flat == maps:get(<<"probabilities.draws">>, Want)),
                {ok, Intervals} = bartmachine:calc_credible_intervals(M, First, #{}),
                ?assert(lists:append([lists:append([[L || {L, _} <- Col], [U || {_, U} <- Col]]) || Col <- transpose(Intervals)]) == maps:get(<<"credible_intervals">>, Want)),
                [begin
                     {ok, #{forests := [<<"hi">>, <<"lo">>, <<"mid">>]} = Importance} = bartmachine:investigate_var_importance(M, #{type => Type}),
                     same(Want, Prefix, Importance)
                 end || {Prefix, Type} <- [{<<"importance.">>, splits}, {<<"importance_trees.">>, trees}]],
                {ok, #{averages := Averages}} = bartmachine:pd_plot(M, X, x1, maps:get(<<"pd.values">>, Want), #{plot => false}),
                ?assert(lists:append([flat(A) || {_, A} <- Averages]) == maps:get(<<"pd.draws">>, Want)),
                {ok, #{multiclass_method := logit} = Values} = bartmachine:summary_values(M, #{new_data => X, new_y => lists:reverse(Y)}),
                same(Want, <<"errors.">>, Values)
            end || M <- [Loaded | Fits]],
           {ok, #{fit := Fit, permuted_fits := Permuted, p_value := P}} = bartmachine:cov_importance_test(X, Y, Opts#{covariates => [g], num_permutations => 7}),
           ?assert({[Fit], Permuted, [P]} == {maps:get(<<"test_g.fit">>, Want), maps:get(<<"test_g.permuted_fits">>, Want), maps:get(<<"test_g.p_value">>, Want)})
       end).

logit_cv_test_() ->
    ?T(begin
           Want = expected("logit"),
           {X, First, Y} = three_classes(),
           Opts = (settings())#{multiclass_method => logit, num_threads => 2},
           Cv = #{num_trees_cvs => [5, 10], folds_vec => [round(F) || F <- maps:get(<<"cv.folds">>, Want)], k_folds => 3},
           {Said, {ok, #{model := Model, cv_stats := #{k := Ks} = Stats, folds := Folds}}} =
               bartmachine_studies_tests:printed(fun() -> bartmachine:bart_machine_cv(X, Y, maps:merge(Opts, Cv#{verbose => true})) end),
           Messages = text(<<"logit.cv">>),
           ?assertEqual(Messages, binary:part(Said, 0, byte_size(Messages))),
           ?assert(lists:usort(Ks) == [1, 2, 3.5]),
           {ok, Mean} = bartmachine:predict(Model, First),
           same(Want, <<"cv.">>, Stats#{folds => Folds, mean => Mean}),
           [begin
                has(bartmachine:bart_machine(X, Y, maps:merge(Opts, Bad)), Part),
                has(bartmachine:bart_machine_cv(X, Y, maps:merge(maps:merge(Opts, Cv), Bad)), Part)
            end || {Bad, Part} <- [{#{sample_k => true}, "does not support sample_k"}, {#{num_warm_start => 5}, "does not support num_warm_start"},
                                   {#{dispersed_starts => true}, "does not support dispersed_starts"}]],
           has(bartmachine:bart_machine(X, Y, Opts#{reference_class => lo}), "only"),
           has(bartmachine:bart_machine(X, Y, Opts#{class_order => [lo, hi]}), "only")
       end).
