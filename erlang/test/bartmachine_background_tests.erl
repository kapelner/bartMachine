-module(bartmachine_background_tests).
-include_lib("eunit/include/eunit.hrl").

%% Models that are built in the background: wait => false, bart_machine_progress, bart_machine_stop and bart_machine_wait

-define(T(Body), {timeout, 900, fun() -> Body end}).
-define(LONG, 2000000).  % far more samples than any test waits for

parts(By) -> [begin V = I * By, V - trunc(V) end || I <- lists:seq(1, 120)].

x() -> [{a, parts(0.6180339887)}, {b, parts(0.7548776662)}].
y() -> [1 + 5 * A + N || {A, N} <- lists:zip(parts(0.6180339887), parts(0.5698402910))].
levels() -> [if V < 3 -> low; V < 5 -> mid; true -> high end || V <- y()].

options() -> #{num_trees => 10, num_burn_in => 20, num_samples => 40, num_chains => 2, seed => 3, num_threads => 2}.
fit(Opts) -> bartmachine:bart_machine(x(), y(), maps:merge(options(), Opts)).
extended(Opts) -> bartmachine:bart_machine_extended(x(), y(), maps:merge(options(), Opts)).

has({error, {Kind, Message}}, Kind, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

until_samples(Build, End) ->
    {ok, #{num_samples_completed := N} = Now} = bartmachine:bart_machine_progress(Build, #{convergence => false}),
    case N >= 5 orelse erlang:monotonic_time(second) > End of
        true -> Now;
        false -> timer:sleep(10), until_samples(Build, End)
    end.
until_samples(Build) -> until_samples(Build, erlang:monotonic_time(second) + 60).

the_same_model_test_() ->
    [{Name, ?T(same(Make))} || {Name, Make} <- [
        {"regression", fun fit/1}, {"thin", fun(O) -> fit(O#{thin => 2}) end},
        {"classes", fun(O) -> bartmachine:bart_machine(x(), [if V > 4 -> high; true -> low end || V <- y()], maps:merge(options(), O)) end},
        {"quantile", fun(O) -> fit(O#{quantile => 0.8}) end}, {"log", fun(O) -> fit(O#{response_transform => log}) end},
        {"nonparametric", fun(O) -> fit(O#{nonparametric_errors => true}) end}, {"heteroskedastic", fun(O) -> extended(O#{heteroskedastic => true}) end},
        {"linear", fun(O) -> extended(O#{linear_covariates => [b]}) end}, {"censored", fun(O) -> extended(O#{censored => [V > 5 || V <- y()]}) end},
        {"ordinal", fun(O) -> bartmachine:bart_machine_ordinal(x(), levels(), [low, mid, high], maps:merge(options(), O)) end}]].

same(Make) ->
    {ok, Build} = Make(#{wait => false}),
    {ok, Model} = bartmachine:bart_machine_wait(Build),
    {ok, Waited} = Make(#{wait => true}),
    ?assertEqual(element(1, Waited), element(1, Model)),
    ?assertEqual(bartmachine:to_binary(Waited), bartmachine:to_binary(Model)),
    {ok, Again} = bartmachine:bart_machine_wait(Build),
    ?assertEqual(bartmachine:to_binary(Model), bartmachine:to_binary(Again)),
    {ok, Now} = bartmachine:bart_machine_progress(Build),
    ?assertMatch(#{done := true, stopped := false, failed := false, num_samples_completed := 40, num_samples := 40, time_remaining_estimate := undefined}, Now),
    ?assert(maps:get(progress, Now) == 1).

stopped_test_() ->
    [?T(stopped(fun(O) -> Fit(maps:merge(O, More)) end)) || {Fit, More} <- [{fun fit/1, #{}}, {fun fit/1, #{thin => 3}}, {fun extended/1, #{heteroskedastic => true}}]].

stopped(Make) ->
    {ok, Build} = Make(#{num_chains => 1, num_samples => ?LONG, wait => false}),
    #{done := false, stopped := false, progress := Share, iterations := [_], num_samples := ?LONG, time_remaining_estimate := Remaining} = until_samples(Build),
    ?assert(Share > 0 andalso Share < 1 andalso Remaining > 0),
    ok = bartmachine:bart_machine_stop(Build),
    {ok, Model} = bartmachine:bart_machine_wait(Build),
    {ok, #{num_samples := N}} = case element(1, Model) of
                                    bartmachine_extended -> bartmachine:extended_info(Model);
                                    _ -> bartmachine:info(Model)
                                end,
    ?assert(N >= 5 andalso N < ?LONG),
    {ok, Shorter} = Make(#{num_chains => 1, num_samples => N}),
    ?assertEqual(bartmachine:to_binary(Shorter), bartmachine:to_binary(Model)),
    ?assertMatch({ok, #{stopped := true, done := true}}, bartmachine:bart_machine_progress(Build)),
    ok = bartmachine:print(Build).

in_the_burn_in_test_() ->
    ?T(begin
           {ok, Build} = fit(#{num_burn_in => ?LONG, wait => false}),
           ok = bartmachine:bart_machine_stop(Build, #{verbose => true}),
           has(bartmachine:bart_machine_wait(Build), failed, "burn-in")
       end).

waiting_test_() ->
    ?T(begin
           {ok, Build} = fit(#{num_samples => ?LONG, wait => false}),
           ?assertEqual({error, interrupted}, bartmachine:bart_machine_wait(Build, 50)),
           ?assertMatch({ok, #{done := false}}, bartmachine:bart_machine_progress(Build, #{verbose => true})),
           %% another process stops it
           Self = self(),
           spawn_link(fun() -> Self ! {waited, bartmachine:bart_machine_wait(Build)} end),
           until_samples(Build),
           ok = bartmachine:bart_machine_stop(Build),
           receive {waited, {ok, _}} -> ok end,
           %% builds that nothing refers to, and of a process that ends
           [{ok, _} = fit(#{num_samples => ?LONG, wait => false}) || _ <- [1, 2, 3]],
           {Pid, Monitor} = spawn_monitor(fun() -> {ok, _} = fit(#{num_samples => ?LONG, wait => false}) end),
           receive {'DOWN', Monitor, process, Pid, normal} -> ok end,
           erlang:garbage_collect()
       end).

refused_test_() ->
    ?T(begin
           has(fit(#{wait => false, progress => self()}), invalid, "progress and stop"),
           has(fit(#{wait => false, stop => bartmachine:new_stop()}), invalid, "progress and stop"),
           has(fit(#{wait => 1}), invalid, "wait must be"),
           has(fit(#{wait => false, num_trees => 0}), invalid, "num_trees"),
           has(bartmachine:k_fold_cv(x(), y(), #{wait => false}), invalid, "wait"),
           {ok, Model} = fit(#{}),
           has(bartmachine:bart_machine_wait(Model), invalid, "wait => false"),
           has(bartmachine:bart_machine_progress(Model), invalid, "wait => false"),
           has(bartmachine:bart_machine_stop(Model), invalid, "wait => false")
       end).

watched_test_() ->
    Same = [{"regression", true, fun fit/1},
            {"classes", false, fun(O) -> bartmachine:bart_machine(x(), [if V > 4 -> high; true -> low end || V <- y()], maps:merge(options(), O)) end},
            {"heteroskedastic", false, fun(O) -> extended(O#{heteroskedastic => true}) end}, {"linear", true, fun(O) -> extended(O#{linear_covariates => [b]}) end},
            {"ordinal", false, fun(O) -> bartmachine:bart_machine_ordinal(x(), levels(), [low, mid, high], maps:merge(options(), O)) end}],
    [{Name, ?T(watched(OfSigsq, Make))} || {Name, OfSigsq, Make} <- Same].

watched(OfSigsq, Make) ->
    {ok, Build} = Make(#{num_samples => 300, wait => false}),
    Self = self(),
    %% the build may have ended before the first look
    {ok, #{figure := Figure, draws := Draws, num_iterations := N} = Last} =
        bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => 0.1, on_plot => fun(Now) -> Self ! {plot, Now} end}),
    ?assertMatch(#{done := true, failed := false, num_samples_completed := 300}, Last),
    ?assertEqual(Last, lists:last(plots())),
    ?assertEqual(lists:append([lists:duplicate(N + 1, C) || C <- [1, 2]]), maps:get(chain, Draws)),
    ?assertEqual(lists:append([lists:seq(0, N) || _ <- [1, 2]]), maps:get(iteration, Draws)),
    ?assertEqual(2 * (N + 1), length(maps:get(num_leaves, Draws))),
    ?assertEqual(OfSigsq, is_map_key(sigsq, Draws)),
    {ok, Json} = bartmachine:figure_json(Figure),
    ?assertNotEqual(nomatch, string:find(Json, case OfSigsq of true -> "Sigsq by MCMC Iteration"; false -> "Number of Leaves by MCMC Iteration" end)),
    {ok, <<137, "PNG", _/binary>>} = bartmachine:figure_png(Figure, #{width => 400, height => 300}),
    {ok, Model} = bartmachine:bart_machine_wait(Build),
    {ok, Waited} = Make(#{num_samples => 300}),
    ?assertEqual(bartmachine:to_binary(Waited), bartmachine:to_binary(Model)),
    ?assertMatch({ok, #{done := true}}, bartmachine:bart_machine_watch(Build)).  % after the end: one look, whatever the delay

plots() -> receive {plot, Now} -> [Now | plots()] after 0 -> [] end.

watching_a_build_that_runs_test_() ->
    ?T(begin
           {ok, Build} = fit(#{num_samples => ?LONG, wait => false}),
           until_samples(Build),
           Self = self(),
           Tell = fun(Now) -> Self ! {plot, Now} end,
           {ok, #{done := false, convergence := #{}, draws := #{chain := Chain}}} = bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => undefined, on_plot => Tell, verbose => true}),
           ?assert(length(Chain) > 20),
           ?assertEqual(1, length(plots())),
           {ok, Progress} = bartmachine:bart_machine_progress(Build),
           ?assertNot(is_map_key(draws, Progress)),
           Calls = counters:new(1, []),
           {ok, #{done := false}} = bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => 0.1,  % false ends the watching
                                                                            on_plot => fun(_) -> counters:add(Calls, 1, 1), counters:get(Calls, 1) < 3 end}),
           ?assertEqual(3, counters:get(Calls, 1)),
           ?assertError(badarg, bartmachine:bart_machine_watch(Build, #{on_plot => fun(_) -> error(badarg) end})),  % its own error
           ?assertEqual({error, interrupted}, bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => 60, timeout => 200})),
           ?assertMatch({ok, #{done := false, stopped := false}}, bartmachine:bart_machine_progress(Build)),  % the build goes on
           [has(bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => Wrong}), invalid, "time_delay_in_seconds") || Wrong <- [0, 0.05, -1, infinity]],
           has(bartmachine:bart_machine_watch(Build, #{on_plot => 5}), invalid, "on_plot"),
           %% not the long one: after a stop the convergence is that of all its draws, which takes long
           {ok, Small} = fit(#{wait => false}),
           {ok, Model} = bartmachine:bart_machine_wait(Small),
           {ok, Record} = bartmachine:sigsq_record(Model),
           {ok, #{draws := #{sigsq := Sigsq}}} = bartmachine:bart_machine_watch(Small, #{time_delay_in_seconds => undefined}),
           ?assertEqual(lists:append(Record), Sigsq),
           has(bartmachine:bart_machine_watch(Model), invalid, "wait => false"),
           {ok, Several} = bartmachine:bart_machine(x(), levels(), (options())#{wait => false}),  % of three classes, so of several forests
           ?assertEqual({error, {invalid, <<"There is nothing to plot: this kind of model does not show its draws while it is built.">>}},
                        bartmachine:bart_machine_watch(Several, #{time_delay_in_seconds => undefined}))
       end).
