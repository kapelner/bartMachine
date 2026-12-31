-module(bartmachine_background_kinds_tests).
-include_lib("eunit/include/eunit.hrl").

%% wait => false of the models that have several forests or fits, and of cross-validations; bartmachine_background_tests has the others

-define(T(Body), {timeout, 900, fun() -> Body end}).
-define(LONG, 2000000).  % far more samples than any test waits for

parts(By) -> [begin V = I * By, V - trunc(V) end || I <- lists:seq(1, 120)].
a() -> parts(0.6180339887).
b() -> parts(0.7548776662).
noise() -> parts(0.5698402910).
other() -> parts(0.4142135624).

x() -> [{a, a()}, {b, b()}, {c, parts(0.7320508076)}].
y() -> [5 * A + 0.5 * N || {A, N} <- lists:zip(a(), noise())].
binary() -> [if V > 2.5 -> high; true -> low end || V <- y()].
classes() -> [if V < 1.7 -> a; V < 3.5 -> b; true -> c end || V <- lists:zipwith(fun(V, O) -> V + O end, y(), other())].
varying() -> [V + 4 * (N - 0.5) * (if B > 0.5 -> 3; true -> 0.1 end) || {V, N, B} <- lists:zip3(y(), noise(), b())].
treatment() -> [if O < 0.3 + 0.4 * B -> 1; true -> 0 end || {O, B} <- lists:zip(other(), b())].
times() -> [1 + trunc(4 * V) || V <- noise()].
events() -> [if V < 0.7 -> 1; true -> 0 end || V <- other()].
causes() -> [trunc(3 * V) || V <- other()].
histories() -> [if T > 2 -> [1, 2]; true -> [] end || T <- times()].
positive() -> [case C of a -> 0; _ -> V + 0.1 end || {C, V} <- lists:zip(classes(), y())].
counts() -> [trunc(5 * A * O) || {A, O} <- lists:zip(a(), other())].

options() -> #{num_trees => 8, num_burn_in => 20, seed => 3, num_threads => 2}.
with(Opts) -> maps:merge(options(), Opts).

%% {Name, Fit(Options), Results(Model), Info(Model)}
kinds() ->
    Several = [{atom_to_list(M), fun(O) -> bartmachine:bart_machine(x(), classes(), with(O#{multiclass_method => M})) end}
               || M <- [sequential, probit_independent, probit, logit]],
    Several ++ [
        {"survival", fun(O) -> bartmachine:bart_machine_survival(x(), times(), events(), with(O)) end},
        {"competing_risks", fun(O) -> bartmachine:bart_machine_competing_risks(x(), times(), causes(), with(O)) end},
        {"recurrent", fun(O) -> bartmachine:bart_machine_recurrent(x(), histories(), times(), with(O)) end},
        {"hurdle", fun(O) -> bartmachine:bart_machine_hurdle(x(), positive(), with(O)) end},
        {"count", fun(O) -> bartmachine:bart_machine_count(x(), counts(), with(O#{family => negative_binomial})) end},
        {"causal without scores", fun(O) -> bartmachine:bart_machine_causal(x(), treatment(), y(), with(O#{propensity => false})) end}].

causal() ->
    [{"causal", fun(O) -> bartmachine:bart_machine_causal(x(), treatment(), y(), with(O)) end},
     {"bcf", fun(O) -> bartmachine:bart_machine_bcf(x(), treatment(), y(), with(O#{num_effect_trees => 5})) end}].

fit_of(Name) -> {_, Fit} = lists:keyfind(Name, 1, kinds() ++ causal()), Fit.

results(Model) ->
    {ok, Results} = case element(1, Model) of
                        bartmachine_multiclass -> bartmachine:multiclass_fit_results(Model);
                        bartmachine_bcf -> bartmachine:bcf_fit_results(Model);
                        bartmachine_wrapper -> bartmachine:fit_results(Model)
                    end,
    Results.
num_samples(Model) ->
    {ok, #{num_samples := N}} = case element(1, Model) of
                                    bartmachine_multiclass -> bartmachine:multiclass_info(Model);
                                    bartmachine_bcf -> bartmachine:bcf_info(Model);
                                    bartmachine_wrapper -> bartmachine:wrapper_info(Model);
                                    bartmachine_extended -> bartmachine:extended_info(Model);
                                    bartmachine_model -> bartmachine:info(Model)
                                end,
    N.
is_same(A, B) -> element(1, A) =:= element(1, B) andalso bartmachine:to_binary(A) =:= bartmachine:to_binary(B) andalso results(A) =:= results(B).

has({error, {Kind, Message}}, Kind, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

now_of(Build) -> {ok, Now} = bartmachine:bart_machine_progress(Build, #{convergence => false}), Now.
until(Build, Reached) -> until(Build, Reached, erlang:monotonic_time(second) + 60).
until(Build, Reached, End) ->
    case Reached(now_of(Build)) orelse erlang:monotonic_time(second) > End of
        true -> ok;
        false -> timer:sleep(10), until(Build, Reached, End)
    end.
stop_after_samples(Build) ->
    until(Build, fun(#{num_samples_completed := N}) -> N >= 5 end),
    ok = bartmachine:bart_machine_stop(Build),
    {ok, Made} = bartmachine:bart_machine_wait(Build),
    Made.

the_same_model_test_() -> [{Name, ?T([same(Fit, Chains) || Chains <- [1, 2]])} || {Name, Fit} <- kinds() ++ causal()].

same(Fit, Chains) ->
    {ok, Build} = Fit(#{num_samples => 31, num_chains => Chains, wait => false}),
    ?assertEqual(bartmachine_build, element(1, Build)),
    {ok, Model} = bartmachine:bart_machine_wait(Build),
    {ok, Waited} = Fit(#{num_samples => 31, num_chains => Chains}),
    ?assert(is_same(Waited, Model)),
    {ok, Again} = bartmachine:bart_machine_wait(Build),
    ?assert(is_same(Again, Model)),
    {ok, Now} = bartmachine:bart_machine_progress(Build),
    ?assertMatch(#{done := true, stopped := false, num_samples_completed := 31, convergence := undefined, sampling_error := undefined, cross_validated := undefined}, Now),
    ?assert(maps:get(progress, Now) == 1).

stopped_test_() -> [{Name, ?T([stopped(Fit, Chains) || Chains <- [1, 2]])} || {Name, Fit} <- kinds()].

stopped(Fit, Chains) ->
    {ok, Build} = Fit(#{num_samples => ?LONG, num_chains => Chains, wait => false}),
    Model = stop_after_samples(Build),
    N = num_samples(Model),
    ?assert(N >= 2 andalso N < ?LONG),
    %% a chain that had not begun is left out where the forests are updated in turn
    ?assert(lists:any(fun(C) -> {ok, Shorter} = Fit(#{num_samples => N, num_chains => C}), is_same(Shorter, Model) end, lists:seq(1, Chains))),
    ?assertMatch(#{stopped := true}, now_of(Build)).

%% the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
stopped_causal_test_() ->
    [{Name, ?T(begin
                   Fit = fit_of(Name),
                   {ok, Build} = Fit(#{num_samples => Samples, num_chains => 1, wait => false}),
                   Model = stop_after_samples(Build),
                   ?assert(num_samples(Model) >= 5),
                   #{propensity := Scores} = Fitted = results(Model),
                   {ok, Shorter} = Fit(#{num_samples => num_samples(Model), num_chains => 1, propensity => lists:flatten(Scores)}),
                   ?assertEqual(Fitted, results(Shorter))
               end)} || {Name, Samples} <- [{"causal", 20000}, {"bcf", ?LONG}]].

stopped_too_early_test_() ->
    ?T(begin
           [begin
                {ok, Build} = Fit(#{num_samples => 10, num_burn_in => ?LONG, wait => false}),
                ok = bartmachine:bart_machine_stop(Build),
                has(bartmachine:bart_machine_wait(Build), failed, "burn-in"),
                ?assertMatch(#{failed := false}, now_of(Build))
            end || {_, Fit} <- kinds()],
           [begin
                {ok, Build} = Fit(#{num_samples => ?LONG, num_burn_in => ?LONG, num_chains => 1, wait => false}),
                ok = bartmachine:bart_machine_stop(Build),
                %% the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
                has(bartmachine:bart_machine_wait(Build), failed, case Name of "causal" -> "propensity scores"; _ -> "The build was stopped" end)
            end || {Name, Fit} <- causal()],
           {ok, Bcf} = (fit_of("bcf"))(#{num_samples => 10, num_burn_in => ?LONG, num_chains => 1, wait => false}),
           until(Bcf, fun(#{iterations := [[_, Outcome]]}) -> Outcome > 0 end),  % the scores are there, but the outcome model is in its burn-in
           ok = bartmachine:bart_machine_stop(Bcf),
           has(bartmachine:bart_machine_wait(Bcf), failed, "burn-in")
       end).

progress_of_several_test_() ->
    ?T(begin
           {ok, Risks} = (fit_of("competing_risks"))(#{num_samples => ?LONG, num_chains => 2, wait => false}),
           until(Risks, fun(#{num_samples_completed := N}) -> N > 0 end),
           {ok, #{progress := Share} = Now} = bartmachine:bart_machine_progress(Risks, #{verbose => true}),
           ?assertMatch(#{models := [<<"event_1">>, <<"event_2">>], iterations := [[_, _], [_, _]], num_iterations := [_, _]}, Now),
           ?assert(Share > 0 andalso Share < 1),
           ok = bartmachine:print(Risks),
           {ok, Causal} = (fit_of("causal"))(#{num_samples => ?LONG, num_chains => 1, wait => false}),
           until(Causal, fun(#{iterations := [[Propensity, _]]}) -> Propensity > 100 end),
           #{progress := Early} = Scores = now_of(Causal),
           ?assertMatch(#{models := [<<"propensity">>, <<"outcome">>], num_samples_completed := 0}, Scores),
           ?assert(Early > 0 andalso Early < 0.5),
           Models = fun(Name) -> {ok, Build} = (fit_of(Name))(#{num_samples => 10, num_chains => 2, wait => false}), now_of(Build) end,
           ?assertMatch(#{models := [<<"a vs later">>, <<"b vs later">>]}, Models("sequential")),
           ?assertMatch(#{models := [<<"zero">>, <<"positive">>]}, Models("hurdle")),
           #{models := undefined, iterations := [_, _], num_iterations := One} = Models("probit"),
           ?assert(is_integer(One))
       end).

dropped_and_refused_test_() ->
    ?T(begin
           [{ok, _} = Fit(#{num_samples => ?LONG, wait => false}) || {_, Fit} <- kinds() ++ causal()],
           erlang:garbage_collect(),
           has(bartmachine:bart_machine_hurdle(x(), lists:duplicate(118, 0) ++ [1, 2], #{wait => false}), invalid, "at least 5 positive"),  % which the engine finds
           [begin
                has(Fit(#{wait => 1}), invalid, "wait must be"),
                has(Fit(#{wait => false, progress => self()}), invalid, "progress and stop"),
                has(Fit(#{wait => false, stop => bartmachine:new_stop()}), invalid, "progress and stop"),
                has(Fit(#{wait => false, num_trees => 0}), invalid, "num_trees")
            end || {_, Fit} <- kinds() ++ causal()]
       end).

convergence_test_() ->
    ?T(begin
           Options = with(#{num_samples => 60, num_chains => 2, wait => false}),
           {ok, Build} = bartmachine:bart_machine(x(), varying(), Options),
           {ok, Model} = bartmachine:bart_machine_wait(Build),
           {ok, #{convergence := Seen, sampling_error := Error}} = bartmachine:bart_machine_progress(Build, #{verbose => true}),
           ?assertMatch(#{num_rows := 50, num_chains := 2, num_draws_per_chain := 30, every := 1, reason := undefined,
                          diagnostics := #{quantity := [<<"f(x)">>, <<"sigma^2">>], rhat := [_, _], ess_bulk := [_, _], ess_tail := [_, _]}}, Seen),
           {ok, #{rhat := Rhat}} = bartmachine:summary_values(Model),
           ?assertEqual(lists:flatten([Rhat]), [hd(maps:get(rhat, maps:get(diagnostics, Seen)))]),
           ?assert(Error > 0),
           ?assertMatch(#{convergence := undefined, sampling_error := undefined}, now_of(Build)),
           {ok, {_, Text}} = bartmachine_nif:build_progress(element(2, Build), true, false, element(2, bartmachine:new_stop())),
           [?assertNotEqual({Part, nomatch}, {Part, string:find(Text, Part)})
            || Part <- ["Split R-hat (ESS): f(x) ", "; 2 chains of 30 draws.\n", "Sampling error of the mean prediction: 0.", " of the variance of y (2 chains).\n"]],
           {ok, Early} = bartmachine:bart_machine(x(), y(), Options#{num_burn_in => ?LONG}),
           ?assertMatch({ok, #{convergence := #{reason := <<"too few draws after the burn-in">>}, sampling_error := undefined}}, bartmachine:bart_machine_progress(Early)),
           {ok, Ordinal} = bartmachine:bart_machine_ordinal(x(), classes(), [a, b, c], Options),
           {ok, _} = bartmachine:bart_machine_wait(Ordinal),
           ?assertMatch({ok, #{convergence := #{diagnostics := #{quantity := [<<"f(x)">>]}}, sampling_error := undefined}}, bartmachine:bart_machine_progress(Ordinal))
       end).

cv_options() -> with(#{num_trees_cvs => [4, 8], k_cvs => [1, 2], k_folds => 2, num_samples => 30, num_chains => 1}).
cv(Y, Opts) -> bartmachine:bart_machine_cv(x(), Y, maps:merge(cv_options(), Opts)).

same_cv_test_() ->
    Levels = #{levels => [a, b, c]},
    Either = #{heteroskedastic_cvs => [false, true]},
    Exp = fun(Values) -> [math:exp(V / 5) || V <- Values] end,
    [?T(same_cv(Y, Opts)) || {Y, Opts} <- [
        {y(), #{}}, {y(), #{share_models => false, num_cuts_cvs => [0, 5], sparse_cvs => [true, false]}}, {y(), #{sample_k_cvs => [false, true], num_chains => 2}},
        {y(), #{search => random, search_budget => 3, alpha_cvs => [0.5, 0.95]}}, {y(), #{search => halving, search_budget => 3}}, {y(), #{search => bayesopt, search_budget => 4}},
        {y(), #{cv_chain_share => 0.5}}, {y(), #{loss_function => log_density}}, {binary(), #{}}, {binary(), #{loss_function => misclassification}},
        {varying(), Either}, {y(), Either}, {varying(), #{heteroskedastic => true, variance_prior_sd => 0.4}}, {Exp(y()), #{response_transform => log}},
        {Exp(varying()), Either#{response_transform => log}}, {classes(), Levels}, {classes(), Levels#{search => random, search_budget => 3}}, {classes(), #{}},
        {classes(), #{multiclass_method => sequential, loss_function => log}}]].

same_cv(Y, Opts) ->
    {ok, Build} = cv(Y, Opts#{wait => false}),
    {ok, #{model := Model} = Fit} = bartmachine:bart_machine_wait(Build),
    {ok, #{model := Waited} = Expected} = cv(Y, Opts),
    ?assertEqual(maps:remove(model, Expected), maps:remove(model, Fit)),
    ?assertEqual(element(1, Waited), element(1, Model)),
    ?assertEqual(bartmachine:to_binary(Waited), bartmachine:to_binary(Model)),
    {ok, Now} = bartmachine:bart_machine_progress(Build),
    ?assertMatch(#{num_samples_completed := 30, convergence := undefined, done := true}, Now),
    ?assert(maps:get(progress, Now) == 1 andalso maps:get(cross_validated, Now) == 1).

%% the default number of draws is 1500 if k is drawn, else 1000
number_of_draws_test_() ->
    ?T(begin
           Opts = with(#{num_trees_cvs => [4], k_cvs => [2], sample_k_cvs => [true, false], k_folds => 2, num_chains => 1}),
           {ok, Build} = bartmachine:bart_machine_cv(x(), binary(), Opts#{wait => false}),
           {ok, #{model := Model}} = bartmachine:bart_machine_wait(Build),
           {ok, #{model := Waited}} = bartmachine:bart_machine_cv(x(), binary(), Opts),
           ?assertEqual(bartmachine:to_binary(Waited), bartmachine:to_binary(Model)),
           N = num_samples(Model),
           ?assertMatch(#{num_samples := N, num_samples_completed := N}, now_of(Build))
       end).

stopped_cv_test_() ->
    ?T(begin
           {ok, Build} = cv(y(), #{num_samples => ?LONG, wait => false, verbose => true}),
           #{cross_validated := Share, num_samples_completed := 0} = now_of(Build),
           ?assert(Share < 1),
           ok = bartmachine:bart_machine_stop(Build),
           has(bartmachine:bart_machine_wait(Build), failed, "during the cross-validation"),
           %% few and short chains in the folds, so that the last model is the long one
           Short = #{num_samples => 400000, cv_chain_share => 0.0001, wait => false},
           Noise = #{heteroskedastic => true, num_variance_trees => 5},
           last_model(y(), Short, #{}, 12, fun bartmachine:bart_machine/3),
           last_model(varying(), maps:merge(Short, Noise), Noise, 4, fun bartmachine:bart_machine_extended/3)
       end).

last_model(Y, Opts, More, Settings, Fit) ->
    {ok, Build} = cv(Y, Opts),
    #{model := Model, cv_stats := Stats} = stop_after_samples(Build),
    ?assertEqual(Settings, length(maps:get(k, Stats))),
    N = num_samples(Model),
    ?assert(N >= 5 andalso N < 400000),
    Best = maps:from_list([{Key, hd(maps:get(Key, Stats))} || Key <- [k, nu, q, alpha]]),
    {ok, Shorter} = Fit(x(), Y, with(maps:merge(Best, More#{num_trees => round(hd(maps:get(num_trees, Stats))), num_samples => N, num_chains => 1}))),
    ?assertEqual(bartmachine:to_binary(Shorter), bartmachine:to_binary(Model)).

refused_cv_test_() ->
    ?T(begin
           {error, {invalid, _}} = cv(y(), #{k_cvs => [-1], wait => false}),
           has(cv(classes(), #{search => random, wait => false}), invalid, "grid only"),
           {error, {invalid, _}} = cv(binary(), #{loss_function => log_density, wait => false}),
           has(cv(y(), #{wait => 1}), invalid, "wait must be"),
           has(cv(y(), #{wait => false, progress => self()}), invalid, "progress and stop")
       end).
