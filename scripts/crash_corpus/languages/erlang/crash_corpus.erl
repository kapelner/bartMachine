%% The crash corpus in Erlang: runs the cases and writes what the package makes of them (../README.md has the format)
%%     erl -noshell -pa EBIN RUNNER -s crash_corpus -extra CORPUS_DIR RESULTS_FILE [FIRST_CASE]
-module(crash_corpus).
-export([start/0]).

start() ->
    [Corpus, Results | More] = init:get_plain_arguments(),
    First = case More of [F | _] -> list_to_integer(F); [] -> 0 end,
    ok = logger:set_primary_config(level, error),
    {ok, Out} = file:open(Results, [append, raw, binary]),  % every line is written at once: a crash must not lose what came before it
    put(out, Out),
    put(analyses, maps:groups_from_list(fun hd/1, fun tl/1, read_lines(filename:join(Corpus, "analyses.txt")))),
    cases(read_lines(filename:join(Corpus, "cases.txt")), Corpus, First, {none, none}),
    say([<<"finished">>]),
    halt(0).

cases([], _, _, _) -> ok;
cases([[<<"case">>, Id, DataSet, Model, Function] | Lines], Corpus, First, Loaded) ->
    {Case, Rest} = read_case(Lines, #{id => Id, dataset => DataSet, model => Model, function => binary_to_atom(Function), arguments => #{}, levels => []}),
    case binary_to_integer(Id) < First of
        true -> cases(Rest, Corpus, First, Loaded);
        false ->
            X = case Loaded of
                    {DataSet, Table} -> Table;
                    _ -> {Table, _} = read_table(tl(read_lines(filename:join([Corpus, "data", <<DataSet/binary, ".txt">>]))), []), Table
                end,
            run_case(Case, X),
            cases(Rest, Corpus, First, {DataSet, X})
    end.

run_case(#{id := Id, dataset := DataSet, model := Model, arguments := Arguments, training := Training} = Case, X) ->
    say([<<"case">>, Id, DataSet, Model]),
    case attempt(<<"fit">>, fun() -> fit(Case, X, 2) end) of
        {ok, M} ->
            say([<<"fit">>, <<"ok">>]),
            write_predictions(<<"training">>, Case, M, Training),
            write_predictions(<<"odd">>, Case, M, maps:get(odd, Case)),
            is_map_key(factor_orders, Arguments) orelse begin  % no language can write a model with them
                case attempt(<<"saved">>, fun() -> saved(<<"saved">>, M) end) of
                    {ok, Loaded} -> write_predictions(<<"loaded">>, Case, Loaded, Training);
                    failed -> ok
                end,
                case attempt(<<"threads">>, fun() -> fit(Case, X, 1) end) of
                    {ok, Again} -> attempt(<<"threads">>, fun() -> saved(<<"threads">>, Again) end);
                    failed -> ok
                end
            end,
            [write_analysis(Case, M, X, Name, Values) || [Name | Values] <- maps:get(Id, get(analyses), [])],
            length(X) > 1 andalso attempt(<<"lacking">>, fun() -> predictions(Case, M, tl(Training)) end) =/= failed andalso say([<<"lacking">>, <<"ok">>]),
            attempt(<<"text">>, fun() -> bartmachine:summary(M) end) =/= failed andalso say([<<"text">>, <<"ok">>]);
        failed -> ok
    end,
    say([<<"end">>]).

say(Fields) ->
    Clean = [re:replace(F, "[\t\n\r]", " ", [global]) || F <- Fields],
    ok = file:write(get(out), [lists:join($\t, Clean), $\n]).

%% {ok, Value}, or failed when the error is written. The package's own errors are {error, {invalid | failed, Message}}; a crash ends the process
attempt(What, Action) ->
    try Action() of
        {ok, Value} -> {ok, Value};
        {error, {invalid, <<"there is no option", _/binary>> = Message}} -> say([What, <<"error">>, Message]), failed;  % the runner's
        {error, {Kind, Message}} when Kind =:= invalid; Kind =:= failed -> say([What, <<"refused">>, Message]), failed;
        Other -> say([What, <<"error">>, print(Other)]), failed
    catch
        Class:Reason -> say([What, <<"error">>, print({Class, Reason})]), failed
    end.

print(Term) -> unicode:characters_to_binary(io_lib:format("~0tP", [Term, 30])).

%% ---- the package

%% the arguments of a case by this package's names, the response and the like among them
arguments_of(#{arguments := Given}, Threads) ->
    maps:map(fun(s_sq_y, <<"var">>) -> variance;  % the package's names of R's
                (s_sq_y, <<"mse">>) -> ols;
                (s_sq_y, <<"mse_df">>) -> ols_df;
                (linear_covariates, V) when is_binary(V) -> [V];
                (random_intercepts, V) -> V;
                (_, V) when is_binary(V) -> binary_to_atom(V);  % a choice
                (_, V) -> V
             end, Given#{num_threads => Threads}).

fit(#{function := Function, levels := Levels} = Case, X, Threads) ->
    A = arguments_of(Case, Threads),
    Options = fun(Names) -> maps:without(Names, A) end,
    Y = maps:get(y, A, undefined),
    case Function of
        bart_machine when Levels =/= [] -> bartmachine:bart_machine(X, Y, (Options([y]))#{target => hd(Levels)});  % R predicts the probability of the first level
        bart_machine_cv ->
            #{nu_cvs := Nu, q_cvs := Q, folds_vec := Folds} = A,
            case bartmachine:bart_machine_cv(X, Y, (Options([y, nu_cvs, q_cvs]))#{nu_q_cvs => lists:zip(Nu, Q), k_folds => 2, folds_vec => [F + 1 || F <- Folds]}) of  % folds from 1 here
                {ok, #{model := M}} -> {ok, M};
                Error -> Error
            end;
        bart_machine_ordinal -> bartmachine:bart_machine_ordinal(X, Y, Levels, Options([y]));
        bart_machine_recurrent -> bartmachine:bart_machine_recurrent(X, maps:get(event_times, A), maps:get(end_time, A), Options([event_times, end_time]));
        _ when Function =:= bart_machine_causal; Function =:= bart_machine_bcf -> bartmachine:Function(X, maps:get(treatment, A), Y, Options([treatment, y]));
        _ when Function =:= bart_machine_survival; Function =:= bart_machine_competing_risks ->
            bartmachine:Function(X, maps:get(time, A), maps:get(event, A), Options([time, event]));
        _ -> bartmachine:Function(X, Y, Options([y]))
    end.

%% {ok, [{Name, Numbers row by row}]}
predictions(#{function := Function, levels := Levels}, M, X) when Function =:= bart_machine; Function =:= bart_machine_cv ->
    maybe
        {ok, Mean} ?= bartmachine:predict(M, X),
        {ok, Ci} ?= bartmachine:calc_credible_intervals(M, X),
        {Lower, Upper} = lists:unzip(Ci),
        R = [{mean, Mean}, {lower, Lower}, {upper, Upper}],
        case Levels of
            [] ->
                maybe
                    {ok, Pi} ?= bartmachine:calc_prediction_intervals(M, X),
                    {PiLower, PiUpper} = lists:unzip(Pi),
                    {ok, R ++ [{prediction_lower, PiLower}, {prediction_upper, PiUpper}]}
                end;
            _ -> {ok, R}
        end
    end;
predictions(#{function := bart_machine_multiclass}, M, X) ->
    maybe
        {ok, Rows} ?= bartmachine:predict(M, X),
        {ok, [{mean, lists:append(Rows)}]}
    end;
predictions(#{function := Function, arguments := A} = Case, M, X) ->
    maybe
        {ok, R} ?= case Function of
                       bart_machine_bcf -> bartmachine:bcf_effects(M, X, #{});
                       bart_machine_count -> bartmachine:predict(M, X, #{exposure => 1.0});
                       bart_machine_recurrent ->
                           Of = fun(Name) -> [lists:nth(I + 1, maps:get(Name, A)) || I <- maps:get(rows, Case)] end,
                           bartmachine:predict(M, X, Of(event_times), Of(end_time), #{});
                       _ -> bartmachine:predict(M, X, #{})
                   end,
        {ok, [{Name, in_order(Function, maps:get(Name, R))} || Name <- wanted(Function), is_map_key(Name, R)]}
    end.

%% the curves have a list per time with an element per row (and event): here all times of the first row come first
in_order(Function, V) when Function =:= bart_machine_survival; Function =:= bart_machine_competing_risks -> lists:append(transpose(V));
in_order(_, [Row | _] = V) when is_list(Row) -> lists:append(V);
in_order(_, V) -> V.

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

wanted(bart_machine_extended) -> [mean, lower, upper, prediction_lower, prediction_upper];
wanted(bart_machine_ordinal) -> [class_probs];
wanted(bart_machine_count) -> [mean, lower, upper, pi_lower, pi_upper, prob_zero];
wanted(bart_machine_hurdle) -> [mean, lower, upper, pi_lower, pi_upper];
wanted(bart_machine_survival) -> [survival_mean, survival_lower, survival_upper];
wanted(bart_machine_competing_risks) -> [survival_mean, incidence_mean];
wanted(bart_machine_recurrent) -> [expected_mean];
wanted(bart_machine_causal) -> [cate_mean, mu_0, mu_1];
wanted(bart_machine_bcf) -> [cate_mean, cate_lower, cate_upper].

%% {ok, [{Name, Numbers, a matrix column by column}]} of an analysis function, on one thread as R's: refits of a classification have a chain per thread
analysis(#{levels := Levels, training := Training, odd := Odd} = Case, Fitted, X, Name, Values) ->
    M = bartmachine:set_num_threads(Fitted, 1),
    {Y, Given} = maps:take(y, arguments_of(Case, 1)),
    A = case Levels of [] -> Given; [Target | _] -> Given#{target => Target} end,
    Fewer = A#{num_replicates => 2, num_trees => 5},
    Check = #{k_folds => 2, seed => 1, plot => false},
    Permuted = [fit, permuted_fits, p_value],
    case Name of
        <<"get_var_counts_over_chain">> -> by_type(fun(Type) -> bartmachine:get_var_counts_over_chain(M, Type) end);
        <<"get_var_props_over_chain">> ->
            by_type(fun(Type) -> maybe {ok, Props} ?= bartmachine:get_var_props_over_chain(M, Type), {ok, [V || {_, V} <- Props]} end end);
        <<"get_sigsqs">> -> maybe {ok, Sigsqs} ?= bartmachine:get_sigsqs(M), {ok, [{sigsqs, Sigsqs}]} end;
        <<"bart_machine_convergence_diagnostics">> ->
            maybe
                {ok, #{results := R}} ?= bartmachine:bart_machine_convergence_diagnostics(M, X, #{num_rows => 5}),
                picked({ok, R}, [rhat, ess_bulk, ess_tail, geweke_z_max, max_rhat])
            end;
        <<"check_assumption_homoskedasticity">> ->
            picked(bartmachine:check_assumption_homoskedasticity(M, X, #{num_permutations => 3, num_trees => 5, seed => 1, plot => false}), [statistic, p_value, residuals]);
        <<"check_assumption_independence">> ->
            Order = lists:seq(length(element(2, hd(X))), 1, -1),
            picked(bartmachine:check_assumption_independence(M, #{order => Order, num_permutations => 9, bart_permutations => 3, num_trees => 5, seed => 1}), [statistic, p_value]);
        <<"check_assumption_error_normality">> -> picked(bartmachine:check_assumption_error_normality(M, #{plot => false}), [statistic, p_value]);
        <<"check_calibration">> -> picked(bartmachine:check_calibration(M, X, Check#{num_bins => 5}), [statistic, p_value, folds, pit, p_hat]);
        <<"log_predictive_density">> -> picked(bartmachine:log_predictive_density(M, X, maps:remove(plot, Check)), [log_density, se, mean, pointwise]);
        <<"check_posterior_predictive">> ->
            picked(bartmachine:check_posterior_predictive(M, X, #{statistics => [mean, variance, min, max], num_draws => 20, seed => 1, plot => false}),
                   [observed, mean, lower, upper, p_value, replicated]);
        <<"check_systematic_error_regions">> ->
            picked(bartmachine:check_systematic_error_regions(M, X, Check#{num_sign_flips => 9}), [n, mean_error, lower, upper, statistic, p_value, share_of_mse, errors]);
        <<"check_extrapolation">> -> picked(bartmachine:check_extrapolation(M, X, Odd, #{plot => false}), [dissimilarity, flagged, threshold]);
        <<"cov_importance_test">> -> picked(bartmachine:cov_importance_test(X, Y, A#{covariates => Values, num_permutations => 3}), Permuted);
        <<"linearity_test">> -> picked(bartmachine:linearity_test(X, Y, A#{num_permutations => 3}), Permuted);
        <<"k_fold_cv">> ->
            maybe
                {ok, #{predictions := [P], folds := Folds} = R} ?= bartmachine:k_fold_cv(X, Y, A#{k_folds => 2}),
                picked({ok, R#{predictions := P, folds := [F - 1 || F <- Folds]}}, [predictions, folds, rmse, {'L1_err', l1}, brier_score, log_loss])  % folds from 1 here
            end;
        <<"investigate_var_importance">> -> picked(bartmachine:investigate_var_importance(X, Y, Fewer), [mean]);
        <<"interaction_investigator">> -> picked(bartmachine:interaction_investigator(X, Y, Fewer), [mean]);
        <<"var_selection_by_permute">> ->
            Own = #{num_replicates => 2, num_permutations => 3, num_trees => 5, options => Given},
            picked(bartmachine:var_selection_by_permute(X, Y, maps:merge(Own, maps:with([target], A))), [inclusion]);
        <<"rmse_by_num_trees">> -> picked(bartmachine:rmse_by_num_trees(X, Y, A#{num_trees => [2, 5], num_replicates => 1}), [{rmses, rmse}]);
        <<"pd_plot">> ->
            [Column | At] = Values,
            picked(bartmachine:pd_plot(M, X, Column, [real(V) || V <- At], #{plot => false}), [averages]);
        <<"get_projection_weights">> -> maybe {ok, Weights} ?= bartmachine:get_projection_weights(M, X, Training), {ok, [{weights, Weights}]} end;
        <<"tidy.bartMachine">> ->
            maybe {ok, Rows} ?= bartmachine:tidy(M), {ok, [{K, [maps:get(K, Row) || Row <- Rows]} || K <- [inclusion_proportion, count]]} end;
        <<"glance.bartMachine">> ->
            picked(bartmachine:glance(M), [nobs, num_predictors, num_trees, num_samples, num_chains, rhat, sigma, rmse, {'r.squared', r_squared}, misclassification_error]);
        <<"bartMachineArr">> ->
            maybe
                {ok, Models} ?= bartmachine:bart_machine_arr(X, Y, 2, A),
                {ok, Mean} ?= bartmachine:predict_bart_machine_arr(Models, Training),
                {ok, [{mean, Mean}]}
            end
    end.

by_type(Of) ->
    maybe
        {ok, Splits} ?= Of(#{type => splits}),
        {ok, Trees} ?= Of(#{type => trees}),
        {ok, [{splits, Splits}, {trees, Trees}]}
    end.

%% those of the results that there are, {its name in R, here} where they differ; the columns of the table, or of the list of tests, of a check are results too
picked({ok, #{tests := Tests} = R}, Names) -> pick(maps:merge(R, #{K => [maps:get(K, T) || T <- Tests] || K <- [statistic, p_value]}), Names);
picked({ok, #{table := Table} = R}, Names) -> pick(maps:merge(R, Table), Names);
picked({ok, R}, Names) -> pick(R, Names);
picked(Error, _) -> Error.

pick(R, Names) ->
    {ok, [{Name, maps:get(Key, R)} || {Name, Key} <- [case N of {_, _} -> N; _ -> {N, N} end || N <- Names], is_map_key(Key, R)]}.

write_analysis(Case, M, X, Name, Values) ->
    What = <<"fn:", Name/binary>>,
    attempt(What, fun() ->
        maybe
            {ok, R} ?= analysis(Case, M, X, Name, Values),
            [say([What, atom_to_binary(Result) | [written(V) || V <- by_column(Of)]]) || {Result, Of} <- R],
            {ok, written}
        end
    end).

by_column([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
by_column(V) when is_list(V) -> V;
by_column(V) -> [V].

write_predictions(What, Case, M, X) ->
    attempt(What, fun() ->
        maybe
            {ok, R} ?= predictions(Case, M, X),
            [say([What, atom_to_binary(Name) | [written(V) || V <- Values]]) || {Name, Values} <- R],
            {ok, written}
        end
    end).

written(V) when V =:= nan; V =:= undefined -> <<"NaN">>;
written(true) -> <<"1">>;
written(false) -> <<"0">>;
written(infinity) -> <<"Inf">>;
written(neg_infinity) -> <<"-Inf">>;
written(V) -> float_to_binary(float(V), [short]).

saved(What, M) ->
    Path = filename:join(os:getenv("TMPDIR", "/tmp"), "crash_corpus_" ++ os:getpid() ++ ".bart"),
    try
        maybe
            ok ?= bartmachine:bart_machine_save(M, Path),
            {ok, Bytes} ?= file:read_file(Path),
            say([What, <<"sha256">>, binary:encode_hex(crypto:hash(sha256, Bytes), lowercase)]),
            bartmachine:bart_machine_load(Path)
        end
    after
        file:delete(Path)
    end.

%% ---- reading

read_lines(Path) ->
    {ok, Text} = file:read_file(Path),
    [binary:split(Line, <<"\t">>, [global]) || Line <- lists:droplast(binary:split(Text, <<"\n">>, [global]))].

%% The columns until a line that is none, as [{Name, Values}], and the other lines
read_table([[<<"number">>, Name | Values] | Lines], Columns) -> read_table(Lines, [{Name, [real(V) || V <- Values]} | Columns]);
read_table([[<<"factor">>, Name, K | More] | Lines], Columns) ->
    {Levels, Codes} = lists:split(binary_to_integer(K), More),
    Level = list_to_tuple(Levels),
    read_table(Lines, [{Name, [case C of <<"-1">> -> undefined; _ -> element(binary_to_integer(C) + 1, Level) end || C <- Codes]} | Columns]);
read_table(Lines, Columns) -> {lists:reverse(Columns), Lines}.

read_case([[<<"end">>] | Lines], Case) -> {Case, Lines};
read_case([[Kind | _] | Lines], Case) when Kind =:= <<"training">>; Kind =:= <<"odd">> ->
    {Table, Rest} = read_table(Lines, []),
    read_case(Rest, Case#{binary_to_atom(Kind) => Table});
read_case([[<<"rows">> | Rows] | Lines], Case) -> read_case(Lines, Case#{rows => [binary_to_integer(V) || V <- Rows]});
read_case([[Kind, Name, Count | _] | Lines], Case) when Kind =:= <<"events">>; Kind =:= <<"groups">> ->
    {Of, Rest} = lists:split(binary_to_integer(Count), Lines),
    Values = [[case Kind of <<"events">> -> real(V); _ -> V end || V <- L, V =/= <<>>] || [<<"of">> | L] <- Of],
    read_case(Rest, argument(Name, Values, Case));
read_case([[<<"classes">>, Name, K | More] | Lines], Case) ->
    {Levels, Codes} = lists:split(binary_to_integer(K), More),
    read_case(Lines, argument(Name, [lists:nth(binary_to_integer(C) + 1, Levels) || C <- Codes], Case#{levels => Levels}));
read_case([[Kind, Name | Values] | Lines], Case) ->
    Converted = [case Kind of
                     <<"real", _/binary>> -> real(V);
                     <<"integer", _/binary>> -> binary_to_integer(V);
                     <<"flag", _/binary>> -> V =:= <<"1">>;
                     <<"text", _/binary>> -> V
                 end || V <- Values],
    Plural = lists:member(Kind, [<<"reals">>, <<"integers">>, <<"flags">>, <<"texts">>]),
    read_case(Lines, argument(Name, case Converted of [One] when not Plural -> One; _ -> Converted end, Case)).

argument(Name, Value, #{arguments := A} = Case) -> Case#{arguments => A#{binary_to_atom(Name) => Value}}.

%% binary_to_float() wants a point
real(<<"NaN">>) -> nan;
real(<<"Inf">>) -> infinity;
real(<<"-Inf">>) -> neg_infinity;
real(V) ->
    case {binary:match(V, <<".">>), binary:split(V, <<"e">>)} of
        {nomatch, [Digits]} -> binary_to_float(<<Digits/binary, ".0">>);
        {nomatch, [Digits, Exponent]} -> binary_to_float(<<Digits/binary, ".0e", Exponent/binary>>);
        _ -> binary_to_float(V)
    end.
