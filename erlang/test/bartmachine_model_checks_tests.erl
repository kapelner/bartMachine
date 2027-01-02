-module(bartmachine_model_checks_tests).
-include_lib("eunit/include/eunit.hrl").

%% The checks of fitted models against bindings/reference/diagnostics (what R gives: make_diagnostics_reference.R): every number (==) and text of every kind of
%% model. The calls are those of cpp_tests/test_model_checks.py.

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).
-define(LEVELS, [low, mid, high]).

read(File) -> {ok, Bin} = file:read_file(filename:join([?REFERENCE, "diagnostics", File])), Bin.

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

%% What R gives of some of the checks: numbers by <<"calibration/regression.pit">>, texts by <<"regions.deep">> and <<"print/regions.deep">>. The names that were
%% compared are kept in the process dictionary.
expected(Parts) ->
    put(used, #{}),
    Numbers = [{<<Part/binary, "/", Name/binary>>, [number(V) || V <- Values]}
               || Part <- Parts, Prefix <- [<<>>, <<"more_">>],
                  Line <- binary:split(read(<<Prefix/binary, Part/binary, ".txt">>), <<"\n">>, [global, trim_all]),
                  [Name | Values] <- [binary:split(Line, <<" ">>, [global])],
                  hd(binary:split(Name, <<".">>)) =/= <<"soft">>],  % no language has soft splits
    Texts = [{<<Prefix/binary, Name/binary>>, Text}
             || {File, Prefix} <- [{"texts.txt", <<>>}, {"more_texts.txt", <<>>}, {"printed.txt", <<"print/">>}],
                Content <- [read(File)], $\n <- [binary:last(Content)],
                Block <- binary:split(<<"\n", (binary:part(Content, 0, byte_size(Content) - 1))/binary>>, <<"\n== ">>, [global, trim_all]),
                [Name, Text] <- [binary:split(Block, <<"\n">>)], lists:member(hd(binary:split(Name, <<".">>)), Parts)],
    maps:from_list(Numbers ++ Texts).

used(Key) -> put(used, (get(used))#{Key => true}).

all_used(Want) -> ?assertEqual([], [Key || Key <- lists:sort(maps:keys(Want)), not maps:is_key(Key, get(used))]).

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% a matrix (a list of rows) column by column, as the file has it
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) when is_list(Values) -> Values;
flat(Value) -> [Value].

same(Want, Key, Values) ->
    Expected = maps:get(Key, Want),
    Got = flat(Values),
    ?assertEqual({Key, length(Expected)}, {Key, length(Got)}),
    ?assertEqual({Key, []}, {Key, [{A, B} || {A, B} <- lists:zip(Expected, Got), A /= B]}),
    used(Key).

same_text(Want, Key, Got) -> ?assertEqual({Key, maps:get(Key, Want)}, {Key, Got}), used(Key).

lines(Texts) -> iolist_to_binary(lists:join("\n", Texts)).

%% what is printed, where R's text is there, also with 5 digits
printed(Want, Key, #{text := Text} = Check) ->
    %% this application sorts the classes of a multiclass model by their names: "nigh" stands for R's "high", see labels/1
    R = fun(T) -> string:trim(binary:replace(T, <<"nigh">>, <<"high">>, [global]), trailing, "\n") end,
    maps:is_key(<<"print/", Key/binary>>, Want) andalso same_text(Want, <<"print/", Key/binary>>, R(Text)),
    Five = <<"print/", Key/binary, ".digits5">>,
    maps:is_key(Five, Want) andalso begin {ok, Longer} = bartmachine:check_text(Check, 5), same_text(Want, Five, R(Longer)) end.

data() ->
    {ok, Bin} = file:read_file(filename:join([?REFERENCE, "wrappers", "data.csv"])),
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(Bin, <<"\n">>, [global, trim_all])],
    maps:from_list([{H, [case H of <<"g">> -> V; _ -> number(V) end || V <- Values]} || {H, Values} <- lists:zip(Header, transpose(Rows))]).

col(D, Name) -> maps:get(Name, D).
table(D) -> [{x1, col(D, <<"x1">>)}, {x2, col(D, <<"x2">>)}, {g, col(D, <<"g">>)}].
first(Table, N) -> [{Name, lists:sublist(Values, N)} || {Name, Values} <- Table].
%% with missing values
incomplete(D) ->
    Without = fun(Rows, Values) -> [case lists:member(I, Rows) of true -> undefined; false -> V end || {I, V} <- lists:enumerate(0, Values)] end,
    [{x1, Without(lists:seq(2, 72, 10), col(D, <<"x1">>))}, {x2, col(D, <<"x2">>)}, {g, Without(lists:seq(4, 64, 20), col(D, <<"g">>))}].
events(D) -> [round(E) || E <- col(D, <<"event">>)].
classes(D) -> [case E of 1 -> <<"1">>; 0 -> <<"0">> end || E <- events(D)].
counts(D) -> [round(3 * V) || V <- col(D, <<"y_hurdle">>)].
upper(D, Time) -> [case E of 1 -> T; 0 -> infinity end || {T, E} <- lists:zip(Time, events(D))].
levels(D, [Low, Mid, High]) -> [if V =< 0.8 -> Low; V =< 1.6 -> Mid; true -> High end || V <- col(D, <<"y">>)].
%% the classes of the multiclass models, whose order by name is R's order of the levels
labels(D) -> levels(D, [low, mid, nigh]).

small() -> #{num_trees => 10, num_burn_in => 50, num_samples => 100, num_chains => 1, seed => 11, num_threads => 2}.

%% the model of the reference of this name, and the table it was fitted to
model(D, Name) ->
    {X, Y, Time} = {table(D), col(D, <<"y">>), col(D, <<"time">>)},
    Extended = fun(Response, More) -> bartmachine:bart_machine_extended(X, Response, maps:merge(small(), More)) end,
    Multiclass = fun(More) -> bartmachine:bart_machine_multiclass(X, labels(D), maps:merge(small(), More)) end,
    Both = #{linear_covariates => [x2], random_intercepts => g},
    {ok, Model} = case Name of
        regression -> bartmachine:bart_machine(X, Y, small());
        settings -> bartmachine:bart_machine(X, Y, (small())#{s_sq_y => variance, num_trees => 5, num_chains => 2});
        incomplete -> bartmachine:bart_machine(incomplete(D), Y, (small())#{use_missing_data => true, missing_indicators => true});
        class -> bartmachine:bart_machine(X, classes(D), small());
        heteroskedastic -> Extended(Y, #{heteroskedastic => true, num_variance_trees => 5});
        nonparametric -> Extended(Y, #{nonparametric_errors => true});
        log -> Extended(Time, #{response_transform => log});
        log_parts -> Extended(Time, #{response_transform => log, heteroskedastic => true, num_variance_trees => 5, linear_covariates => [x2]});
        mixed -> Extended(Y, Both);
        class_parts -> Extended(classes(D), Both);
        censored -> Extended(Time, #{y_upper => upper(D, Time)});
        quantile -> Extended(Y, #{quantile => 0.3, k => 5.0});
        ordinal -> bartmachine:bart_machine_ordinal(X, levels(D, ?LEVELS), ?LEVELS, small());
        ordinal_parts -> bartmachine:bart_machine_ordinal(X, levels(D, ?LEVELS), ?LEVELS, (small())#{linear_covariates => [x2]});
        multiclass -> Multiclass(#{});
        sequential -> Multiclass(#{multiclass_method => sequential});
        probit -> Multiclass(#{multiclass_method => probit, num_mc => 50});
        logit -> Multiclass(#{multiclass_method => logit});
        poisson -> bartmachine:bart_machine_count(X, counts(D), small());
        negative_binomial -> bartmachine:bart_machine_count(X, counts(D), (small())#{family => negative_binomial, exposure => [1 + V || V <- col(D, <<"x1">>)]});
        hurdle -> bartmachine:bart_machine_hurdle(X, col(D, <<"y_hurdle">>), small())
    end,
    {Model, case Name of incomplete -> incomplete(D); _ -> X end}.

%% the test data: the training rows with the responses in the other order
new(D, Name, X) ->
    Y = case Name of
            _ when Name =:= class; Name =:= class_parts -> classes(D);
            ordinal -> levels(D, ?LEVELS);
            multiclass -> labels(D);
            _ when Name =:= log; Name =:= log_parts; Name =:= censored -> col(D, <<"time">>);
            _ when Name =:= poisson; Name =:= negative_binomial -> counts(D);
            hurdle -> col(D, <<"y_hurdle">>);
            _ -> col(D, <<"y">>)
        end,
    More = case Name of
               _ when Name =:= poisson; Name =:= negative_binomial -> #{new_exposure => [1 + V || V <- col(D, <<"x2">>)]};
               _ -> #{}
           end,
    More#{new_data => X, new_y => lists:reverse(Y)}.

loaded(Model) -> {ok, Bytes} = bartmachine:to_binary(Model), {ok, Loaded} = bartmachine:from_binary(Bytes), Loaded.

folds() -> lists:append(lists:duplicate(20, [7, 2, 9, 2])).

has({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

%% every {Name in the file, values} of a check
compare(Want, Part, Name, Values) -> [same(Want, <<Part/binary, "/", Name/binary, ".", What/binary>>, V) || {What, V} <- Values].

drawn(Figure) -> {ok, Json} = bartmachine:figure_json(Figure), ?assertNotEqual(nomatch, string:find(Json, "\"panels\"")).

%% ---- calibration and the log predictive density

calibration(Want, Name, {ok, #{table := #{test := Tests, statistic := S, df := Df, p_value := P, n := N}} = Check}) ->
    Of = fun(Values) -> compare(Want, <<"calibration">>, Name, Values) end,
    Of([{<<"statistic">>, S}, {<<"df">>, Df}, {<<"p_value">>, P}]),
    ?assertEqual([80], lists:usort(N)),
    ?assertEqual(maps:is_key(<<"calibration/", Name/binary, ".folds">>, Want), maps:is_key(folds, Check)),
    maps:is_key(folds, Check) andalso Of([{<<"folds">>, maps:get(folds, Check)}]),
    drawn(maps:get(figure, Check)),
    case Check of
        #{pit := Pit, histogram := H, coverage := C, coverage_by_prediction := G} ->
            ?assertEqual([<<"location">>, <<"spread">>, <<"skewness">>, <<"omnibus">>, <<"coverage">>], Tests),
            Some = fun(Key) -> [lists:nth(I + 1, maps:get(Key, C)) || I <- [9, 24, 49, 74, 89, 94, 98]] end,
            Of([{<<"pit">>, Pit}, {<<"density">>, maps:get(density, H)}, {<<"density_lower">>, hd(maps:get(lower, H))}, {<<"density_upper">>, hd(maps:get(upper, H))},
                {<<"coverage">>, Some(coverage)}, {<<"coverage_lower">>, Some(lower)}, {<<"coverage_upper">>, Some(upper)}]),
            Of([{iolist_to_binary(["group_", atom_to_list(Column)]), maps:get(Column, G)} || Column <- [from, to, n, coverage, lower, upper]]),
            ?assertEqual({99, false}, {length(maps:get(level, C)), maps:is_key(bins, Check)});
        #{bins := B, levels := Levels, p_hat := PHat, calibration_error := E} ->
            Code = maps:from_list(lists:enumerate(0, Levels)),
            Back = maps:from_list([{L, I} || I := L <- Code]),
            Of([{<<"bin_level">>, [maps:get(L, Back) || L <- maps:get(level, B)]}, {<<"predicted">>, maps:get(predicted, B)}, {<<"observed">>, maps:get(observed, B)},
                {<<"lower">>, maps:get(lower, B)}, {<<"upper">>, maps:get(upper, B)}, {<<"bin_n">>, maps:get(n, B)}, {<<"calibration_error">>, E}, {<<"p_hat">>, PHat}]),
            ?assertEqual({80, length(Levels)}, {length(PHat), length(hd(PHat))})
    end,
    printed(Want, <<"calibration.", Name/binary>>, Check).

density(Want, Name, {ok, #{table := #{log_density := L, se := Se, mean := Mean, n := [80]}, pointwise := Pointwise} = Check}) ->
    compare(Want, <<"density">>, Name, [{<<"log_density">>, L}, {<<"se">>, Se}, {<<"mean">>, Mean}, {<<"pointwise">>, Pointwise}]),
    ?assertNot(maps:is_key(figure, Check)),
    printed(Want, <<"density.", Name/binary>>, Check).

calibration_test_() ->
    ?T(begin
           {Want, D} = {expected([<<"calibration">>, <<"density">>]), data()},
           Names = [Name || <<"density/", Rest/binary>> <- maps:keys(Want), [Name, <<>>] <- [binary:split(Rest, <<".pointwise">>)]],
           Kinds = lists:usort([hd(binary:split(Name, <<"_new">>)) || Name <- Names]),
           [begin
                {Model, X} = model(D, binary_to_atom(Kind)),
                New = <<Kind/binary, "_new">>,
                Kind =:= <<"settings">> andalso density(Want, Kind, bartmachine:log_predictive_density(Model, X, #{k_folds => infinity, seed => 3})),
                Kind =:= <<"regression">> andalso
                    calibration(Want, <<"given_folds">>, bartmachine:check_calibration(Model, X, #{num_bins => 5, folds_vec => folds(), seed => 3})),
                Kind =:= <<"regression">> andalso
                    calibration(Want, <<"given_groups">>,
                                bartmachine:check_calibration(Model, X, #{num_bins => 5, num_groups => 3, coverage_level => 0.8, k_folds => 3, seed => 3})),
                Kind =/= <<"settings">> andalso lists:member(Kind, Names) andalso begin
                    calibration(Want, Kind, bartmachine:check_calibration(Model, X, #{k_folds => 3, num_bins => 5, seed => 3})),
                    density(Want, Kind, bartmachine:log_predictive_density(Model, X, #{k_folds => 3, seed => 3}))
                end,
                lists:member(New, Names) andalso begin
                    Given = (new(D, binary_to_atom(Kind), X))#{seed => 3},
                    Opts = case Kind of <<"censored">> -> Given#{new_y_upper => lists:reverse(upper(D, col(D, <<"time">>)))}; _ -> Given end,
                    %% new data need no training data, and neither does a model from a file, which refuses what needs them
                    Models = case Kind of <<"censored">> -> [Model]; _ -> [Model, loaded(Model)] end,
                    [begin
                         calibration(Want, New, bartmachine:check_calibration(M, undefined, Opts#{num_bins => 5})),
                         density(Want, New, bartmachine:log_predictive_density(M, undefined, Opts))
                     end || M <- Models],
                    [has(bartmachine:check_calibration(M, X), "needs the training data, which") || M <- tl(Models)]
                end
            end || Kind <- Kinds],
           all_used(Want)
       end).

%% ---- the posterior predictive check

predictive(Want, Name, {ok, #{table := #{observed := O, mean := M, lower := L, upper := U, p_value := P}, replicated := R, figure := Figure} = Check}) ->
    compare(Want, <<"predictive">>, Name, [{<<"observed">>, O}, {<<"mean">>, M}, {<<"lower">>, L}, {<<"upper">>, U}, {<<"p_value">>, P}, {<<"replicated">>, R}]),
    drawn(Figure),
    Check.

predictive_test_() ->
    ?T(begin
           {Want, D} = {expected([<<"predictive">>]), data()},
           All = [mean, variance, skewness, min, max, share_zeros],
           [begin
                {Model, X} = model(D, Name),
                Opts = #{statistics => All, k_folds => 3, num_draws => 40, seed => 3},
                Key = atom_to_binary(Name),
                #{table := #{statistic := Statistics, num_draws := Draws}} = predictive(Want, Key, bartmachine:check_posterior_predictive(Model, X, Opts)),
                ?assertEqual({[atom_to_binary(S) || S <- All], [40]}, {Statistics, lists:usort(Draws)}),
                predictive(Want, <<Key/binary, "_folds">>, bartmachine:check_posterior_predictive(Model, X, Opts#{predictions => out_of_fold}))
            end || Name <- [regression, heteroskedastic, nonparametric, log, mixed, poisson, negative_binomial, hurdle]],
           [begin
                {Model, X} = model(D, Name),
                #{table := #{statistic := Statistics}} = Check = predictive(Want, Key, bartmachine:check_posterior_predictive(Model, X, #{seed => 3})),
                same_text(Want, <<"predictive.", Key/binary>>, lines(Statistics)),
                printed(Want, <<"predictive.", Key/binary>>, Check)
            end || {Key, Name} <- [{<<"log_parts">>, log_parts}, {<<"poisson_default">>, poisson}]],
           %% functions of the user's, with and without names
           {Poisson, X} = model(D, poisson),
           Above = fun(Y) -> length([V || V <- Y, V > 2]) / length(Y) end,
           Squares = fun(Y) -> lists:sum([V * V || V <- Y]) end,
           Own = #{statistics => [{above, Above}, max, Squares, {<<"max">>, min}, max], num_draws => 40, conf_level => 0.8, seed => 3},
           #{table := #{statistic := Named}} = Check = predictive(Want, <<"functions">>, bartmachine:check_posterior_predictive(Poisson, X, Own)),
           same_text(Want, <<"predictive.functions">>, lines(Named)),
           printed(Want, <<"predictive.functions">>, Check),
           With = fun(F) -> bartmachine:check_posterior_predictive(Poisson, X, #{statistics => [{bad, F}], num_draws => 5}) end,
           has(With(fun(_) -> nan end), "not defined for the data or for a simulated set: bad."),
           ?assertEqual({error, {invalid, <<"The statistic \"bad\" must return one number for a vector of responses.">>}}, With(fun(Y) -> Y end)),
           ?assertError(mine, With(fun(_) -> error(mine) end)),
           has(With(not_a_statistic), "statistics must have names of statistics"),
           has(bartmachine:check_posterior_predictive(Poisson, X, #{statistics => [1]}), "statistics must be names"),
           has(bartmachine:check_posterior_predictive(Poisson, X, #{predictions => in_fold}), "in_sample, out_of_fold"),
           all_used(Want)
       end).

%% ---- survival

survival_test_() ->
    ?T(begin
           {Want, D} = {expected([<<"survival">>]), data()},
           {X, Time, Event} = {table(D), col(D, <<"time">>), events(D)},
           {ok, Discrete} = bartmachine:bart_machine_survival(X, Time, Event, small()),
           {ok, Grid} = bartmachine:bart_machine_survival(X, Time, Event, (small())#{num_time_points => 8}),
           %% log() of another platform can differ from that of the reference by a last bit
           LogTime = maps:get(<<"survival/aft.response">>, Want),
           used(<<"survival/aft.response">>),
           {ok, Aft} = bartmachine:bart_machine_extended(X, LogTime, (small())#{y_upper => upper(D, LogTime)}),
           {Censored, _} = model(D, censored),
           New = #{new_data => X, new_time => lists:reverse(Time), new_event => lists:reverse(Event), seed => 3},
           Folds = #{k_folds => 3, seed => 3},
           Check = fun(M, #{new_data := _} = Opts) -> bartmachine:check_survival_predictions(M, undefined, Opts);
                      (M, Opts) -> bartmachine:check_survival_predictions(M, X, Opts)
                   end,
           [begin
                {ok, #{title := Title, summary := S, risk_groups := G, brier := B, curves := C, survival := Survival, figures := Figures} = Found} = Check(M, Opts),
                Of = fun(Table, Pairs) -> compare(Want, <<"survival">>, Name, [{What, maps:get(Column, Table)} || {What, Column} <- Pairs]) end,
                Of(S, [{<<"estimate">>, estimate}, {<<"lower">>, lower}, {<<"upper">>, upper}]),
                Of(G, [{<<"n">>, n}, {<<"observed">>, observed}, {<<"expected">>, expected}, {<<"statistic">>, statistic}, {<<"p_value">>, p_value}]),
                Of(B, [{<<"time">>, time}, {<<"brier">>, brier}, {<<"brier_km">>, brier_km}, {<<"scaled_brier">>, scaled_brier}]),
                Of(C, [{<<"predicted">>, predicted}, {<<"km">>, observed}, {<<"km_lower">>, lower}, {<<"km_upper">>, upper}, {<<"at_risk">>, at_risk}]),
                Name =:= <<"grid">> andalso same(Want, <<"survival/grid.survival">>, Survival),
                ?assertEqual({80, length(maps:get(time, B))}, {length(Survival), length(hd(Survival))}),
                ?assert(is_binary(Title)),
                printed(Want, <<"survival.", Name/binary>>, Found),
                [drawn(maps:get(F, Figures)) || F <- [brier, risk_groups]],
                Name =:= <<"new">> andalso begin
                    {ok, #{summary := Again}} = Check(loaded(M), Opts),
                    ?assertEqual(S, Again)
                end
            end || {Name, M, Opts} <- [{<<"discrete">>, Discrete, Folds}, {<<"grid">>, Grid, Folds#{times => [0.5, 1, 2]}}, {<<"aft">>, Aft, Folds},
                                       {<<"new">>, Discrete, New#{num_groups => 2}}, {<<"aft_new">>, Aft, New}, {<<"time">>, Censored, Folds#{log_scale => false}},
                                       {<<"time_new">>, Censored, New#{log_scale => false, times => [0.5, 1], num_groups => 1}},
                                       {<<"settings">>, Discrete, #{conf_level => 0.8, num_groups => 5, folds_vec => folds(), seed => 3}}]],
           has(Check(Discrete, #{new_time => Time}), "Give new_data, new_time and new_event together."),
           has(Check(Discrete, New#{new_event => [0 || _ <- Event]}), "There are no events, so there is nothing to compare"),
           has(Check(Discrete, New#{new_event => [2 || _ <- Event]}), "new_event must be 1 (or TRUE) for an event"),
           has(Check(element(1, model(D, regression)), #{}), "needs a model of bart_machine_survival()"),
           has(Check(loaded(Discrete), #{}), "check_survival_predictions() needs the training data, which a model loaded from a file does not have"),
           has(bartmachine:check_calibration(Discrete, X), "check_calibration() does not support survival models: see check_survival_predictions()."),
           all_used(Want)
       end).

%% ---- causal effects

causal_test_() ->
    ?T(begin
           {Want, D} = {expected([<<"causal">>]), data()},
           {X, Z, Y} = {table(D), col(D, <<"treatment">>), col(D, <<"y">>)},
           Given = [0.3 + 0.4 * V || V <- col(D, <<"x1">>)],
           Fit = fun(Response, More) -> {ok, M} = bartmachine:bart_machine_causal(X, Z, Response, maps:merge(small(), More)), M end,
           {ok, Bcf} = bartmachine:bart_machine_bcf(X, Z, Y, (small())#{num_effect_trees => 5}),
           {Effect, None, Folds} = {Fit(Y, #{}), Fit(Y, #{propensity => false, conf_level => 0.9}), #{k_folds => 3, seed => 3}},
           [begin
                {ok, #{title := Title, figures := Figures} = Found} = bartmachine:check_causal_assumptions(M, X, Opts),
                Prefix = <<"causal/", Name/binary, ".">>,
                [same(Want, <<Prefix/binary, What/binary>>, case binary:split(What, <<".">>) of
                                                                [Table, Column] -> maps:get(binary_to_atom(Column), maps:get(binary_to_atom(Table), Found));
                                                                [_] -> maps:get(binary_to_atom(What), Found)
                                                            end) || Key <- maps:keys(Want), [<<>>, What] <- [binary:split(Key, Prefix)]],
                #{overlap := #{arm := Arms}, balance := #{covariate := Covariates}, sensitivity := #{estimand := _}, benchmarks := #{covariate := _}} = Found,
                ?assertEqual({2, true}, {length(Arms), is_binary(Title) andalso is_binary(hd(Covariates))}),
                printed(Want, <<"causal.", Name/binary>>, Found),
                [drawn(maps:get(F, Figures)) || F <- [overlap, balance, sensitivity]]
            end || {Name, M, Opts} <- [{<<"folds">>, Effect, Folds}, {<<"model">>, Effect, #{propensity => model, estimand => att, seed => 3}},
                                       {<<"given">>, Effect, #{propensity => Given, estimand => atc, seed => 3}},
                                       {<<"binary">>, Fit(events(D), #{binary => true}), Folds}, {<<"bcf">>, Bcf, Folds}, {<<"scores">>, Fit(Y, #{propensity => Given}), Folds},
                                       {<<"none">>, None, Folds}]],
           Check = fun(M, Opts) -> bartmachine:check_causal_assumptions(M, X, Opts) end,
           has(Check(None, #{propensity => model}), "propensity = FALSE"),
           has(Check(Effect, #{propensity => [0 || _ <- Y]}), "above 0 and below 1"),
           has(Check(Effect, #{propensity => [0.5]}), "a score, not missing, for each of the 80 training rows"),
           has(Check(Effect, #{propensity => forest}), "model or a list of scores"),
           has(Check(Effect, #{estimand => atx}), "ate, att, atc"),
           has(Check(element(1, model(D, poisson)), #{}), "this object has the class \"bartMachineCount\""),
           has(bartmachine:check_calibration(Bcf, X), "this object has the class \"bartMachineBCF\""),
           has(Check(loaded(Effect), #{}), "check_causal_assumptions() needs the training data, which a model loaded from a file does not have"),
           all_used(Want)
       end).

%% ---- the regions of errors, and extrapolation

regions_test_() ->
    ?T(begin
           {Want, D} = {expected([<<"regions">>]), data()},
           Elsewhere = #{search_in => [{time, col(D, <<"time">>)}, {end_time, col(D, <<"end_time">>)}]},
           [begin
                {Model, X} = model(D, Kind),
                Opts = maps:merge(#{num_sign_flips => 39, k_folds => 3, seed => 3}, case More of new -> new(D, Kind, X); _ -> More end),
                {ok, #{table := T, errors := Errors, region_of_record := Of, figure := Figure} = Found} = bartmachine:check_systematic_error_regions(Model, X, Opts),
                compare(Want, <<"regions">>, Name, [{<<"errors">>, Errors}, {<<"region_of_record">>, Of} |
                                                    [{atom_to_binary(C), maps:get(C, T)} || C <- [n, mean_error, lower, upper, statistic, p_value, share_of_mse]]]),
                same_text(Want, <<"regions.", Name/binary>>, lines(maps:get(region, T))),
                printed(Want, <<"regions.", Name/binary>>, Found),
                drawn(Figure),
                ?assertEqual(not maps:is_key(new_data, Opts), maps:is_key(folds, Found)),
                (Name =:= <<"class_new">> orelse Name =:= <<"hurdle_new">>) andalso
                    ?assertMatch({ok, #{table := T}}, bartmachine:check_systematic_error_regions(loaded(Model), undefined, Opts))
            end || {Name, Kind, More} <-
                       [{atom_to_binary(K), K, #{}} || K <- [regression, class, poisson, hurdle, mixed, incomplete]] ++
                       [{<<(atom_to_binary(K))/binary, "_new">>, K, new} || K <- [negative_binomial, hurdle, class, censored]] ++
                       [{<<"deep">>, regression, maps:merge(new(D, regression, table(D)), #{max_depth => 3, min_size => 5})}, {<<"elsewhere">>, regression, Elsewhere}]],
           all_used(Want)
       end).

extrapolation_test_() ->
    ?T(begin
           {Want, D} = {expected([<<"extrapolation">>]), data()},
           Far = [{x1, [-1, 0.2, 0.5, 3, 0.7]}, {x2, [0.5, 0.5, 9, -9, 0.1]}, {g, lists:sublist(col(D, <<"g">>), 5)}],
           [begin
                {Model, X} = model(D, Name),
                Key = atom_to_binary(Name),
                New = case Name of incomplete -> first(X, 5); _ -> Far end,
                {ok, #{table := T, threshold := Threshold, training := Training, features := Features, weights := Weights, figure := Figure} = Found} =
                    bartmachine:check_extrapolation(Model, X, New),
                Flagged = [case F of undefined -> nan; true -> 1; false -> 0 end || F <- maps:get(flagged, T)],
                compare(Want, <<"extrapolation">>, Key, [{<<"dissimilarity">>, maps:get(dissimilarity, T)}, {<<"flagged">>, Flagged}, {<<"nearest">>, maps:get(nearest, T)},
                                                         {<<"training">>, Training}, {<<"threshold">>, Threshold}, {<<"weights">>, Weights}]),
                ?assertEqual(length(Features), length(Weights)),
                same_text(Want, <<"extrapolation.", Key/binary>>, lines(maps:get(outside, T))),
                printed(Want, <<"extrapolation.", Key/binary>>, Found),
                drawn(Figure),
                Name =:= regression andalso begin
                    has(bartmachine:check_extrapolation(loaded(Model), X, X), "check_extrapolation() needs the training data, which an imported model does not have"),
                    has(bartmachine:check_extrapolation(Model, X, undefined), "new_data")
                end
            end || Name <- [regression, multiclass, mixed, heteroskedastic, class_parts, ordinal, quantile, incomplete]],
           all_used(Want)
       end).

%% ---- refusals, stopping, threads

refusals_test_() ->
    ?T(begin
           D = data(),
           {Model, X} = model(D, regression),
           Of = fun(Name) -> element(1, model(D, Name)) end,
           Y = lists:reverse(col(D, <<"y">>)),
           New = #{new_data => X, new_y => Y},
           [has(bartmachine:check_calibration(M, X, Opts), Words)
            || {M, Opts, Words} <-
                   [{Model, #{new_y => Y}, "Give new_data and new_y together."},
                    {Model, New#{new_y => lists:sublist(Y, 5)}, "new_y must have a value, not missing, for each row of new_data."},
                    {Model, New#{new_y_upper => Y}, "new_y_upper is for models built with censored or y_upper"},
                    {Model, New#{new_exposure => [1]}, "new_exposure is for count models."},
                    {Model, New#{new_data => incomplete(D)}, "new_data has rows with missing values"},
                    {Model, #{k_folds => 81}, "k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out)."},
                    {Model, #{k_folds => nan}, "k_folds must be at least 2"},
                    {Model, #{folds_vec => [4 || _ <- Y]}, "folds_vec must have at least two folds."},
                    {Model, #{folds_vec => [1, 2]}, "folds_vec must have the fold of each of the 80 training rows"},
                    {Model, #{conf_level => 1}, "conf_level"},
                    {Model, #{num_bins => 1}, "num_bins"},
                    {Model, #{num_groups => 1}, "there is no option num_groups"},
                    {Model, #{verbose => 1}, "verbose must be true or false"},
                    {Of(log), New#{new_y => [0 || _ <- Y]}, "new_y must be positive: the model is one of log(y)."},
                    {Of(poisson), New#{new_y => [0.5 || _ <- Y]}, "new_y must have whole numbers: the model is of counts."},
                    {Of(multiclass), New#{new_y => [what, 'else', what | lists:nthtail(3, labels(D))]}, "new_y has levels the model was not trained on: what, else."},
                    {Of(ordinal), New, "new_y must be classes"},
                    {Of(quantile), #{}, "does not support quantile models (this one was built with quantile = 0.3)"}]],
           has(bartmachine:check_calibration(Model, undefined), "give the table the model was fitted to"),
           Censored = Of(censored),
           has(bartmachine:check_posterior_predictive(Of(class), X), "for the probabilities of a classification model see check_calibration()."),
           has(bartmachine:check_posterior_predictive(Censored, X), "check_posterior_predictive() does not support censored responses"),
           has(bartmachine:check_posterior_predictive(loaded(Of(poisson)), X), "needs the training data, which a model loaded from a file does not have: rebuild the model."),
           has(bartmachine:check_systematic_error_regions(Of(ordinal), X), "binary classification models, not for ordinal ones, which have an error per level."),
           has(bartmachine:check_systematic_error_regions(Censored, X), "does not support censored responses, whose errors are not known"),
           has(bartmachine:check_systematic_error_regions(Model, X, #{search_in => [{a, [1, 1, 1, 1, 1]}]}), "search_in must have a row for each of the 80 records; it has 5."),
           has(bartmachine:check_extrapolation(Of(poisson), X, X), "for models of bartMachine()")
       end).

stop_and_threads_test_() ->
    ?T(begin
           D = data(),
           {Model, X} = model(D, mixed),
           Flag = bartmachine:new_stop(),
           bartmachine:stop(Flag),
           [?assertEqual({error, interrupted}, bartmachine:check_calibration(element(1, model(D, Name)), X, #{stop => Flag}))
            || Name <- [regression, mixed, ordinal, multiclass, poisson, hurdle]],
           Opts = #{k_folds => 3, seed => 3},
           {ok, Two} = bartmachine:check_calibration(Model, X, Opts#{progress => self(), verbose => true}),
           receive {bartmachine_progress, _, Share} -> ?assert(Share >= 0 andalso Share =< 1) after 0 -> ?assert(false) end,
           {ok, One} = bartmachine:check_calibration(element(1, fit_mixed(X, D, 1)), X, Opts#{plot => false}),
           ?assertEqual(maps:without([check, figure], Two), maps:without([check], One)),
           {ok, Later} = bartmachine:plot_check_calibration(One),
           ?assertEqual(bartmachine:figure_json(maps:get(figure, Two)), bartmachine:figure_json(Later)),
           {ok, <<137, "PNG", _/binary>>} = bartmachine:figure_png(Later, #{width => 600, height => 700}),
           has(bartmachine:plot_check_extrapolation(One), "these are not results of check_extrapolation"),
           ?assertEqual(ok, bartmachine:print(One))
       end).

fit_mixed(X, D, Threads) ->
    {ok, M} = bartmachine:bart_machine_extended(X, col(D, <<"y">>), (small())#{linear_covariates => [x2], random_intercepts => g, num_threads => Threads}),
    {M, X}.
