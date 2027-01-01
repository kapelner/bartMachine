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

fit(#{function := Function, arguments := Given, levels := Levels}, X, Threads) ->
    A = maps:map(fun(s_sq_y, <<"var">>) -> variance;  % the package's names of R's
                    (s_sq_y, <<"mse">>) -> ols;
                    (s_sq_y, <<"mse_df">>) -> ols_df;
                    (linear_covariates, V) when is_binary(V) -> [V];
                    (random_intercepts, V) -> V;
                    (_, V) when is_binary(V) -> binary_to_atom(V);  % a choice
                    (_, V) -> V
                 end, Given#{num_threads => Threads}),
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

write_predictions(What, Case, M, X) ->
    attempt(What, fun() ->
        maybe
            {ok, R} ?= predictions(Case, M, X),
            [say([What, atom_to_binary(Name) | [written(V) || V <- Values]]) || {Name, Values} <- R],
            {ok, written}
        end
    end).

written(nan) -> <<"NaN">>;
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
