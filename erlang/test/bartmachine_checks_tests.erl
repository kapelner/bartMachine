-module(bartmachine_checks_tests).
-include_lib("eunit/include/eunit.hrl").

%% The checks of the assumptions about the noise, summary_values/1, glance/1, tidy/2 and augment/2 against bindings/reference/checks (what R gives:
%% make_checks_reference.R): every number with ==, but the p-values of R's own shapiro.test() and t.test(), and the texts line for line.

-define(REFERENCE, "../bindings/reference").
-define(T(Body), {timeout, 900, fun() -> Body end}).

number(<<"nan">>) -> nan;
number(Text) ->
    try binary_to_float(Text)
    catch error:badarg ->
        case binary:split(Text, <<"e">>) of
            [Mantissa, Exponent] -> binary_to_float(<<Mantissa/binary, ".0e", Exponent/binary>>);
            _ -> float(binary_to_integer(Text))
        end
    end.

read(File) -> {ok, Bin} = file:read_file(filename:join([?REFERENCE, "checks", File])), Bin.

expected(Name) ->
    maps:from_list([begin [Key | Values] = binary:split(Line, <<" ">>, [global]), {Key, [number(V) || V <- Values]} end
                    || Line <- binary:split(read(Name ++ ".txt"), <<"\n">>, [global, trim_all])]).

texts() ->
    maps:from_list([begin [Name, Text] = binary:split(Part, <<"\n">>), {Name, string:trim(Text, trailing, "\n")} end
                    || Part <- binary:split(<<"\n", (read("messages.txt"))/binary>>, <<"\n== ">>, [global, trim_all])]).

near(Key, Want, Got, Tolerance) ->
    Expected = maps:get(Key, Want),
    ?assertEqual({Key, length(Expected)}, {Key, length(Got)}),
    Same = fun(A, B) -> A == B orelse (is_number(A) andalso is_number(B) andalso abs(A - B) =< Tolerance * abs(A)) end,
    ?assertEqual({Key, []}, {Key, [{A, B} || {A, B} <- lists:zip(Expected, Got), not Same(A, B)]}).

same(Key, Want, Got) -> near(Key, Want, Got, 0).

checks(Name, Want, {ok, #{tests := Tests, residuals := Residuals}}) ->
    Key = fun(What) -> <<Name/binary, ".", What/binary>> end,
    Names = [breusch_pagan, white, bart, ljung_box, durbin_watson, bart_order, groups, bart_groups, morans_i, bart_coordinates, shapiro_wilk, t_test_mean_zero],
    Code = maps:from_list(lists:zip(Names, lists:seq(0, 11))),
    {Tolerance, Close} = case Name of
        <<"normality">> -> {1.0e-9, 0};
        <<"normality_", _/binary>> -> {1.0e-9, 1.0e-12};  % of the models with additions to the sampler, whose residuals R takes from its own sums
        _ -> {0, 0}
    end,
    same(Key(<<"test">>), Want, [maps:get(T, Code) || #{test := T} <- Tests]),
    near(Key(<<"statistic">>), Want, [S || #{statistic := S} <- Tests], Tolerance),
    near(Key(<<"p_value">>), Want, [P || #{p_value := P} <- Tests], Tolerance),
    same(Key(<<"n">>), Want, [N || #{n := N} <- Tests]),
    Df = [case D of undefined -> nan; _ -> D end || #{df := D} <- Tests],
    case Name of
        <<"normality", _/binary>> -> ?assertEqual([nan, nan], Df);
        _ -> same(Key(<<"df">>), Want, Df)
    end,
    near(Key(<<"residuals">>), Want, Residuals, Close).

flat(true) -> [1];
flat(false) -> [0];
flat([Row | _] = Rows) when is_list(Row) -> lists:append(transpose(Rows));
flat(Values) when is_list(Values) -> Values;
flat(Value) -> [Value].

transpose([[] | _]) -> [];
transpose(Rows) -> [[hd(R) || R <- Rows] | transpose([tl(R) || R <- Rows])].

%% every number of the reference is there, and nothing else is but what is not a number, the time of the build and, of a loaded model, the threads
summary(Name, Want, {ok, Values}) ->
    Prefix = <<Name/binary, ".">>,
    Keys = [binary_to_atom(What) || Key := _ <- Want, [<<>>, What] <- [binary:split(Key, Prefix)]],
    ?assertNotEqual([], Keys),
    [near(<<Prefix/binary, (atom_to_binary(Key))/binary>>, Want, flat(maps:get(Key, Values)),
          case lists:member(Key, [normality_p_val, zero_mean_p_val]) of true -> 1.0e-9; false -> 0 end) || Key <- Keys],
    ?assertEqual([], maps:keys(Values) -- [time_to_build, num_cores, version, pred_type, rhat_of, classes, multiclass_method | Keys]),
    ?assertEqual(bartmachine:engine_version(), maps:get(version, Values)).

has({error, {invalid, Message}}, Part) -> ?assertNotEqual({Part, Message, nomatch}, {Part, Message, string:find(Message, Part)}).

again(Model) -> {ok, Bytes} = bartmachine:to_binary(Model), {ok, Loaded} = bartmachine:from_binary(Bytes), Loaded.

noise_test_() ->
    ?T(begin
           Want = expected("regression"),
           {X, Y} = bartmachine_tests:reference_data("regression"),
           Model = bartmachine_tests:fit_reference("regression", 2),
           Quick = #{num_permutations => 19, num_trees => 5, seed => 3},
           Column = fun(Name) -> element(2, lists:keyfind(Name, 1, X)) end,
           Along = #{order => maps:get(<<"order">>, Want), groups => Column(<<"group">>), num_permutations => 99, bart_permutations => 19, num_trees => 5,
                     coordinates => [[A, B] || {A, B} <- lists:zip(Column(<<"x1">>), Column(<<"x2">>))], seed => 4},
           [begin
                M = bartmachine:set_num_threads(Model, Threads),
                {ok, #{fitted := Fitted, residuals := Residuals}} = H = bartmachine:check_assumption_homoskedasticity(M, X, Quick#{progress => self()}),
                checks(<<"homoskedasticity">>, Want, H),
                ?assertEqual([], [V || {V, F, E} <- lists:zip3(Y, Fitted, Residuals), abs(V - F - E) > 1.0e-12]),
                receive {bartmachine_progress, _, Share} -> ?assert(Share >= 0 andalso Share =< 1) after 0 -> ?assert(false) end,
                checks(<<"homoskedasticity_folds">>, Want, bartmachine:check_assumption_homoskedasticity(M, X, Quick#{residuals => out_of_fold, k_folds => 4})),
                checks(<<"independence">>, Want, bartmachine:check_assumption_independence(M, Along))
            end || Threads <- [1, 3]],
           {ok, #{tests := [#{test := white} = White]}} = bartmachine:check_assumption_homoskedasticity(Model, X, #{tests => [white]}),
           ?assertNot(is_map_key(structure, White)),
           {ok, #{tests := [#{structure := order}, #{structure := coordinates}]} = Some} = SomeOk =
               bartmachine:check_assumption_independence(Model, Along#{tests => [morans_i, ljung_box], max_lag => 3, k_neighbors => 4}),
           checks(<<"independence_some">>, Want, SomeOk),
           ?assertNot(is_map_key(fitted, Some)),
           %% groups by number, in another order of the names
           Numbers = [maps:get(G, #{<<"blue">> => -5, <<"green">> => 2, <<"red">> => 10}) || G <- Column(<<"group">>)],
           {ok, #{tests := ByNumber}} = bartmachine:check_assumption_independence(Model, maps:without([order, coordinates], Along#{groups => Numbers})),
           ?assertEqual(lists:sublist(maps:get(<<"independence.p_value">>, Want), 4, 2), [P || #{p_value := P} <- ByNumber]),
           {ok, Normality} = NormalityOk = bartmachine:check_assumption_error_normality(Model),
           checks(<<"normality">>, Want, NormalityOk),
           %% the plots, drawn unless turned off, with the same tests
           ?assertEqual({ok, maps:remove(figure, Normality)}, bartmachine:check_assumption_error_normality(Model, #{plot => false})),
           drawn({ok, maps:get(figure, Normality)}, <<"Assessment of Normality">>, 1),
           Drawn = fun(Opts) -> {ok, #{figure := F}} = bartmachine:check_assumption_homoskedasticity(Model, X, maps:merge(Quick, Opts)), {ok, Json} = bartmachine:figure_json(F), Json end,
           {ok, Unplotted} = UnplottedOk = bartmachine:check_assumption_homoskedasticity(Model, X, Quick#{plot => false}),
           checks(<<"homoskedasticity">>, Want, UnplottedOk),
           ?assertNot(is_map_key(figure, Unplotted) orelse is_map_key(figure, Some)),
           ByFitted = Drawn(#{}),
           ?assertNotEqual(nomatch, binary:match(ByFitted, <<"Fitted Values">>)),
           %% the plot has the residuals that were tested, against their fitted values or the response
           Folds = #{residuals => out_of_fold, k_folds => 4},
           {ok, #{fitted := OwnF, residuals := OwnE}} = UnplottedOk,
           {ok, #{fitted := FoldF, residuals := FoldE}} = bartmachine:check_assumption_homoskedasticity(Model, X, maps:merge(Quick, Folds)),
           Plotted = fun(At, E, Against) -> {ok, F} = bartmachine:plot_check_assumption_homoskedasticity(At, E, Against), {ok, Json} = bartmachine:figure_json(F), Json end,
           ?assertEqual(Plotted(OwnF, OwnE, fitted), ByFitted),
           ?assertEqual(Plotted(FoldF, FoldE, fitted), Drawn(Folds)),
           ?assertNotEqual(ByFitted, Drawn(Folds)),
           ?assertEqual(Plotted([A + B || {A, B} <- lists:zip(FoldF, FoldE)], FoldE, response), Drawn(Folds#{hetero_plot => ys})),
           has(bartmachine:check_assumption_homoskedasticity(Model, X, #{residuals => other}), "out_of_fold"),
           has(bartmachine:check_assumption_homoskedasticity(Model, X, #{residuals => out_of_fold, k_folds => 1}), "k_folds"),
           ?assertNotEqual(nomatch, binary:match(Drawn(#{hetero_plot => ys}), <<"Actual Values">>)),
           has(bartmachine:check_assumption_homoskedasticity(Model, X, #{hetero_plot => other}), "hetero_plot"),
           has(bartmachine:check_assumption_homoskedasticity(Model, X, #{tests => [levene]}), "test must be one of"),
           has(bartmachine:check_assumption_homoskedasticity(Model, X, #{tests => [ljung_box]}), "ljung_box"),
           has(bartmachine:check_assumption_independence(Model, #{}), "structure"),
           has(bartmachine:check_assumption_independence(Model, #{order => [1, 2]}), "per row"),
           Flag = bartmachine:new_stop(),
           bartmachine:stop(Flag),
           ?assertEqual({error, interrupted}, bartmachine:check_assumption_homoskedasticity(Model, X, #{stop => Flag})),
           Loaded = again(Model),
           has(bartmachine:check_assumption_error_normality(Loaded), "loaded model"),
           has(bartmachine:check_assumption_independence(Loaded, Along), "loaded model")
       end).

%% R's names only
names_test() ->
    Before = [check_homoskedasticity, check_independence, check_error_normality, fit, fit_multiclass, fit_extended, fit_ordinal, fit_cv, fit_array, fit_causal, fit_survival,
              fit_competing_risks, fit_recurrent, fit_hurdle, fit_bcf, average_prediction, cross_validate, select_variables, select_variables_cv, permutation_test,
              replicate_inclusion, var_importance, replicate_interactions, model_matrix, build_info, load, load_any, save, class_probabilities, predict_classes, predict_multiclass,
              extended_classes, extended_predictions, causal_effects, event_curves, recurrent_events, hurdle_predictions, posterior, credible_intervals,
              class_credible_intervals, prediction_intervals, partial_dependence, plot_partial_dependence, sigsqs, split_counts, inclusion_proportions, linear_part, cutpoints,
              aft_survival, node_table, same_leaf, projection_weights, convergence_diagnostics, plot_sigsqs, plot_acceptance, plot_tree_num_nodes, plot_tree_depths, hazard_ratio,
              from_binary_any, wrapper_summary, bcf_summary],
    ?assertEqual([], [Name || {Name, _} <- bartmachine:module_info(exports), lists:member(Name, Before)]).

broom_test_() -> [?T(broom(Kind)) || Kind <- ["regression", "classification"]].

broom(Kind) ->
    Want = expected(Kind),
    Model = bartmachine_tests:fit_reference(Kind, 2),
    Loaded = again(Model),
    {ok, #{pred_type := Type, rhat_of := Of, time_to_build := Time}} = Values = bartmachine:summary_values(Model),
    ?assertEqual({list_to_atom(Kind), 'f(x)', true}, {Type, Of, Time >= 0}),
    summary(<<"summary">>, Want, Values),
    summary(<<"summary_loaded">>, Want, bartmachine:summary_values(Loaded)),
    {ok, Glance} = bartmachine:glance(Model),
    [same(<<"glance.", (case Key of r_squared -> <<"r.squared">>; _ -> atom_to_binary(Key) end)/binary>>, Want, [V]) || Key := V <- Glance, Key =/= pred_type],
    ?assertEqual(map_size(Glance) - 1, length([1 || <<"glance.", _/binary>> := _ <- Want])),
    {ok, #{nobs := undefined, num_trees := 10}} = bartmachine:glance(Loaded),
    {ok, Features} = bartmachine:feature_names(Model),
    Index = maps:from_list(lists:zip(Features, lists:seq(0, length(Features) - 1))),
    [begin
         {ok, Rows} = bartmachine:tidy(Model, Opts),
         same(<<Name/binary, ".term">>, Want, [maps:get(T, Index) || #{term := T} <- Rows]),
         same(<<Name/binary, ".inclusion_proportion">>, Want, [S || #{inclusion_proportion := S} <- Rows]),
         same(<<Name/binary, ".count">>, Want, [C || #{count := C} <- Rows])
     end || {Name, Opts} <- [{<<"tidy">>, #{}}, {<<"tidy_trees">>, #{type => trees}}]],
    %% bart_predict_for_test_data() at the training rows: the errors of R's summary()
    {X, Y} = bartmachine_tests:reference_data(Kind),
    {ok, Predicted} = bartmachine:predict(Model, X),
    {ok, Tested} = bartmachine:bart_predict_for_test_data(Model, X, Y),
    has(bartmachine:bart_predict_for_test_data(Model, X, tl(Y)), "per row"),
    case Kind of
        "regression" ->
            #{y_hat := Predicted, l1 := L1, l2 := L2, rmse := RMSE, pseudo_rsq := Rsq, e := E} = Tested,
            [?assert(abs(V - hd(maps:get(<<"summary.", Name/binary>>, Want))) =< 1.0e-9 * abs(V))
             || {Name, V} <- [{<<"L1_err">>, L1}, {<<"L2_err">>, L2}, {<<"rmse">>, RMSE}, {<<"PseudoRsq">>, Rsq}]],
            ?assertEqual([A - B || {A, B} <- lists:zip(Y, Predicted)], E);
        "classification" ->
            #{y_hat := Labels, p_hat := Predicted, misclassified := Wrong} = Tested,
            ?assertEqual({ok, Labels}, bartmachine:predict_class(Model, X)),
            ?assert(abs(Wrong - hd(maps:get(<<"glance.misclassification_error">>, Want))) =< 5.0e-4),
            {ok, #{y_hat := Strict}} = bartmachine:bart_predict_for_test_data(Model, X, Y, #{prob_rule_class => 0.7}),
            ?assertEqual({ok, Strict}, bartmachine:predict_class(Model, X, #{prob_rule_class => 0.7})),
            has(bartmachine:bart_predict_for_test_data(Model, X, [zebra | tl(Y)]), "new_y has levels the model was not trained on: zebra"),
            ?assertEqual(bartmachine:bart_predict_for_test_data(Model, X, Y), bartmachine:bart_predict_for_test_data(Loaded, X, Y)),
            {ok, Without} = bartmachine:to_binary(Model, 2),
            {ok, Unnamed} = bartmachine:from_binary(Without),
            has(bartmachine:bart_predict_for_test_data(Unnamed, X, Y), "set_classes")
    end,
    case Kind of
        "classification" ->
            has(bartmachine:check_assumption_error_normality(Model), "regression"),
            has(bartmachine:summary_values(Model, #{prob_rule_class => 1}), "prob_rule");
        _ -> ok
    end.

%% the held-out errors of data given as test data, in the list and in the text
errors(Name, Want, Model, X, Y) ->
    Given = #{new_data => X, new_y => lists:reverse(Y)},
    {ok, With} = bartmachine:summary_values(Model, Given),
    {ok, Without} = bartmachine:summary_values(Model),
    Errors = maps:without([unreliable_means | maps:keys(Without)], With),
    ?assertEqual(Name =:= <<"errors_of_log">>, is_map_key(unreliable_means, With)),
    ?assertEqual({Name, 3}, {Name, map_size(Errors)}),
    [same(<<Name/binary, ".", (atom_to_binary(Key))/binary>>, Want, [V]) || Key := V <- Errors],
    {ok, Text} = bartmachine:summary(Model, Given),
    {ok, Before} = bartmachine:summary(Model),
    ?assertNotEqual(nomatch, string:find(Text, "held-out statistics (n = " ++ integer_to_list(length(Y)))),
    ?assertEqual(nomatch, string:find(Text, "held-out error:")),
    ?assertNotEqual(nomatch, string:find(Before, "held-out error:")),
    Text.

held_out_test_() ->
    [?T(begin
            {X, Y} = bartmachine_tests:reference_data(Kind),
            Model = bartmachine_tests:fit_reference(Kind, 2),
            Text = errors(<<"errors">>, expected(Kind), Model, X, Y),
            {ok, File} = file:read_file(filename:join([?REFERENCE, Kind, "summary_held_out.txt"])),
            Lines = fun(T) -> [L || L <- binary:split(T, <<"\n">>, [global]), binary:match(L, <<"built in">>) =:= nomatch] end,
            ?assertEqual(Lines(File), Lines(Text)),
            has(bartmachine:summary(Model, #{new_data => X}), "both new_data and new_y"),
            has(bartmachine:summary(Model, #{new_data => X, new_y => tl(Y)}), "per row")
        end) || Kind <- ["regression", "classification"]]
    ++ [?T(begin
               #{x := X, y := Y, time := Time, event := Event, level := Level} = bartmachine_extended_tests:data(),
               Response = case Name of mixed_class -> Event; ordinal -> Level; of_log -> Time; _ -> Y end,
               Model = bartmachine_extended_tests:fit(Name, bartmachine_extended_tests:options(2)),
               Text = errors(<<"errors_", (atom_to_binary(Name))/binary>>, expected("extended"), Model, X, Response),
               ?assertEqual(Name =:= of_log, string:find(Text, "on the scale of y") =/= nomatch)
           end) || Name <- [mixed, mixed_class, ordinal, heteroskedastic, of_log]]
    ++ [?T(begin
               #{x := X, y := Y} = bartmachine_extended_tests:data(),
               Model = bartmachine_extended_tests:fit(censored, bartmachine_extended_tests:options(2)),
               {ok, Text} = bartmachine:summary(Model),
               ?assertEqual(nomatch, string:find(Text, "held-out error:")),
               has(bartmachine:summary(Model, #{new_data => X, new_y => Y}), "censored")
           end)].

causal_test_() ->
    ?T(begin
           Want = expected("causal"),
           {ok, Loaded} = bartmachine:bart_machine_load(filename:join([?REFERENCE, "wrappers", "causal.bart"])),
           [begin
                {ok, [#{term := ate}, #{term := att}, #{term := atc}] = Rows} = bartmachine:tidy(Loaded, Opts),
                [same(<<Name/binary, ".", What/binary>>, Want, [maps:get(Key, Row) || Row <- Rows])
                 || {What, Key} <- [{<<"estimate">>, estimate}, {<<"std.error">>, std_error}, {<<"conf.low">>, conf_low}, {<<"conf.high">>, conf_high}, {<<"n">>, n}]]
            end || {Name, Opts} <- [{<<"tidy">>, #{}}, {<<"tidy_80">>, #{conf_level => 0.8}}]],
           #{x := X, y := Y, treatment := Z} = bartmachine_extended_tests:data(),
           {ok, Fitted} = bartmachine:bart_machine_causal(X, Z, Y, bartmachine_extended_tests:options(2)),
           {ok, #{mu_0 := Mu0, mu_1 := Mu1, cate_mean := Cate, cate_upper := Upper}} = bartmachine:fit_results(Fitted),
           {ok, Units} = bartmachine:augment(Fitted, Z),
           ?assertEqual([case T == 1 of true -> B; false -> A end || {T, A, B} <- lists:zip3(Z, Mu0, Mu1)], [F || #{fitted := F} <- Units]),
           ?assertEqual({Cate, Upper}, {[C || #{cate := C} <- Units], [U || #{cate_upper := U} <- Units]}),
           ?assert(lists:all(fun(#{flagged := F}) -> is_boolean(F) end, Units)),
           has(bartmachine:augment(Loaded, Z), "training rows"),
           has(bartmachine:augment(Fitted, [1]), "rows"),
           {ok, Hurdle} = bartmachine:bart_machine_load(filename:join([?REFERENCE, "wrappers", "hurdle.bart"])),
           has(bartmachine:tidy(Hurdle), "causal")
       end).

other_models_test_() ->
    [?T(begin
            Said = bartmachine_studies_tests:printed(fun() -> bartmachine_extended_tests:fit(Name, (bartmachine_extended_tests:options(2))#{verbose => true}) end),
            {Text, Model} = Said,
            ?assertEqual(maps:get(atom_to_binary(Name), texts()), string:trim(Text, trailing, "\n")),
            {<<>>, _} = bartmachine_studies_tests:printed(fun() -> bartmachine_extended_tests:fit(Name, bartmachine_extended_tests:options(2)) end),
            {ok, #{pred_type := Type}} = Values = bartmachine:summary_values(Model),
            summary(<<"summary_", (atom_to_binary(Name))/binary>>, expected("extended"), Values),
            {ok, #{pred_type := Type, nobs := 80}} = bartmachine:glance(Model),
            Want = expected("extended"),
            case Type of
                regression ->
                    {ok, #{tests := [#{p_value := Normal}, #{p_value := Zero}]}} = Normality = bartmachine:check_assumption_error_normality(Model),
                    checks(<<"normality_", (atom_to_binary(Name))/binary>>, Want, Normality),
                    near(<<"summary_", (atom_to_binary(Name))/binary, ".normality_p_val">>, Want, [Normal], 1.0e-9),
                    near(<<"summary_", (atom_to_binary(Name))/binary, ".zero_mean_p_val">>, Want, [Zero], 1.0e-9),
                    {ok, Trees} = bartmachine:extended_trees(Model),
                    #{x := X} = bartmachine_extended_tests:data(),
                    has(bartmachine:check_assumption_homoskedasticity(Trees, X), "linear part");
                _ -> has(bartmachine:check_assumption_error_normality(Model), "regression")
            end
        end) || {Name, Type} <- [{mixed, regression}, {mixed_class, classification}, {censored, regression}, {ordinal, ordinal}, {heteroskedastic, regression}]].

other_messages_test_() ->
    [?T(begin
            Said = fun(More) ->
                       {Text, _} = bartmachine_studies_tests:printed(fun() -> bartmachine_extended_tests:fit(Name, maps:merge(bartmachine_extended_tests:options(2), More)) end),
                       string:trim(Text, trailing, "\n")
                   end,
            ?assertEqual({maps:get(atom_to_binary(Name), texts()), <<>>}, {Said(#{verbose => true}), Said(#{})})
        end) || Name <- [interval, ordinal_cloglog]].

option_messages_test_() ->
    ?T(begin
           #{x := X, y := Y} = bartmachine_extended_tests:data(),
           Opts = (bartmachine_extended_tests:options(2))#{num_trees => 7, dispersed_starts => true, thin => 2, num_cuts => 20, sig_sq_est => 2.0,
                                                           use_missing_data => true, missing_indicators => true, random_intercepts => g},
           Said = fun(More) ->
                      {Text, {ok, _}} = bartmachine_studies_tests:printed(fun() -> bartmachine:bart_machine_extended(X, [round(V) || V <- Y], maps:merge(Opts, More)) end),
                      string:trim(Text, trailing, "\n")
                  end,
           ?assertEqual({maps:get(<<"mixed_options">>, texts()), <<>>}, {Said(#{verbose => true}), Said(#{})})
       end).

%% R's plot_y_vs_yhat() of a model with additions to the sampler
plot_test_() ->
    ?T(begin
           #{x := X, y := Y} = bartmachine_extended_tests:data(),
           Model = bartmachine_extended_tests:fit(mixed, bartmachine_extended_tests:options(2)),
           {ok, #{mean := Mean, prediction_lower := Lower, prediction_upper := Upper}} = bartmachine:predict(Model, X, #{}),
           {ok, Figure} = bartmachine:plot_y_vs_yhat(Y, Mean, #{intervals => lists:zip(Lower, Upper), kind => prediction}),
           {ok, Png} = bartmachine:figure_png(Figure, #{width => 300, height => 200}),
           ?assert(byte_size(Png) > 1000)
       end).

forest_messages_test_() ->
    ?T(begin
           #{x := X, y := Y, treatment := Z} = bartmachine_extended_tests:data(),
           Opts = #{num_trees => 5, num_effect_trees => 2, num_burn_in => 5, num_samples => 10, num_chains => 1, seed => 7},
           Said = fun(More) -> {Text, {ok, _}} = bartmachine_studies_tests:printed(fun() -> bartmachine:bart_machine_bcf(X, Z, Y, maps:merge(Opts, More)) end), Text end,
           ?assertEqual(maps:get(<<"bcf">>, texts()), string:trim(Said(#{verbose => true}), trailing, "\n")),
           ?assertEqual({<<>>, <<>>}, {Said(#{}), Said(#{verbose => true, propensity => [0.5 || _ <- Y]})})
       end).

multiclass_data() ->
    {ok, Bin} = file:read_file(filename:join([?REFERENCE, "multiclass", "data.csv"])),
    [Header | Rows] = [binary:split(L, <<",">>, [global]) || L <- binary:split(Bin, <<"\n">>, [global, trim_all])],
    D = maps:from_list([{H, [lists:nth(J, R) || R <- Rows]} || {J, H} <- lists:zip(lists:seq(1, length(Header)), Header)]),
    {[{x1, [number(V) || V <- maps:get(<<"x1">>, D)]}, {x2, [number(V) || V <- maps:get(<<"x2">>, D)]}, {g, maps:get(<<"g">>, D)}], maps:get(<<"y">>, D)}.

%% importance, partial dependence and the permutation test of a multiclass model
multiclass_features_test_() ->
    [?T(begin
            {X, Y} = multiclass_data(),
            Want = expected("multiclass"),
            Key = fun(What, Of) -> <<What/binary, "_", (atom_to_binary(Method))/binary, ".", Of/binary>> end,
            All = maps:merge(bartmachine_extended_tests:options(2), Opts#{multiclass_method => Method}),
            {ok, Model} = bartmachine:bart_machine_multiclass(X, Y, All),
            {ok, Bytes} = bartmachine:to_binary(Model),
            {ok, Loaded} = bartmachine:from_binary(Bytes),
            {ok, #{features := Features}} = bartmachine:multiclass_info(Model),
            Values = maps:get(Key(<<"pd">>, <<"values">>), Want),
            [begin
                 [begin
                      {ok, #{features := Features, forests := Forests, mean := Mean, by_forest := ByForest} = Got} = bartmachine:investigate_var_importance(M, ImportanceOpts),
                      Sorted = lists:sort(fun({A, _, _}, {B, _, _}) -> A >= B end, lists:zip3(Mean, lists:seq(0, length(Mean) - 1), transpose(ByForest))),
                      same(Key(What, <<"term">>), Want, [J || {_, J, _} <- Sorted]),
                      same(Key(What, <<"mean">>), Want, [V || {V, _, _} <- Sorted]),
                      same(Key(What, <<"by_forest">>), Want, lists:append([Shares || {_, _, Shares} <- Sorted])),
                      drawn(bartmachine:plot_investigate_var_importance(Got, #{}), <<"average over the forests">>, 1)
                  end || {What, ImportanceOpts} <- [{<<"importance">>, #{}}, {<<"importance_trees">>, #{type => trees}}]],
                 {ok, #{values := Values, averages := Averages, figure := Panels}} = bartmachine:pd_plot(M, X, x1, Values, #{conf_level => 0.9}),
                 ?assertEqual([<<"hi">>, <<"lo">>, <<"mid">>], [C || {C, _} <- Averages]),
                 same(Key(<<"pd">>, <<"draws">>), Want, lists:append([flat(A) || {_, A} <- Averages])),
                 drawn({ok, Panels}, <<"class probability">>, 3),
                 ?assertEqual({ok, #{values => Values, averages => Averages}}, bartmachine:pd_plot(M, X, x1, Values, #{plot => false})),
                 has(bartmachine:pd_plot(M, X, x9, Values), "x9"),
                 has(bartmachine:pd_plot(M, X, x1, []), "no values")
             end || M <- [Model, Loaded]],
            [begin
                 Self = self(),
                 {ok, #{fit := Fit, permuted_fits := Fits, p_value := P} = Test} =
                     bartmachine:cov_importance_test(X, Y, All#{covariates => Columns, num_permutations => 7, num_threads => Threads, progress => Self}),
                 [same(Key(What, Of), Want, Got) || {Of, Got} <- [{<<"fit">>, [Fit]}, {<<"permuted_fits">>, Fits}, {<<"p_value">>, [P]}]],
                 Title = <<"bartMachine omnibus test for covariate importance (multiclass)">>,
                 drawn(bartmachine:plot_cov_importance_test(Test, #{multiclass => true, title => Title}), <<"Null Samples of Multiclass Brier Scores">>, 1)
             end || {What, Columns} <- [{<<"test_g">>, [g]}, {<<"test_all">>, []}], Threads <- [1, 2]],
            %% bart_predict_for_test_data() at the training rows: the errors that fitting gave
            {ok, #{y_hat := YHat, p_hat := PHat} = Tested} = bartmachine:bart_predict_for_test_data(Model, X, Y),
            ?assertEqual({{ok, YHat}, {ok, PHat}}, {bartmachine:predict_class(Model, X), bartmachine:predict(Model, X)}),
            {ok, InSample} = bartmachine:multiclass_fit_results(Model),
            [[?assert(abs(A - B) =< 1.0e-12) || {A, B} <- lists:zip(flat(maps:get(Error, Tested)), flat(maps:get(Error, InSample)))]
             || Error <- [counts, misclassified, brier, log_loss]],
            has(bartmachine:bart_predict_for_test_data(Model, X, [zebra | tl(Y)]), "new_y has levels the model was not trained on: zebra"),
            has(bartmachine:cov_importance_test(X, Y, All#{covariates => [x9]}), "x9"),
            has(bartmachine:cov_importance_test(X, Y, All#{num_permutations => 0}), "at least one permutation"),
            Flag = bartmachine:new_stop(),
            bartmachine:stop(Flag),
            ?assertEqual({error, interrupted}, bartmachine:cov_importance_test(X, Y, All#{num_permutations => 7, stop => Flag})),
            has(bartmachine:investigate_var_importance(Flag), "multiclass")
        end) || {Method, Opts, Forests} <- [{sequential, #{class_order => [lo, mid, hi]}, [<<"lo vs later">>, <<"mid vs later">>]},
                                            {probit_independent, #{}, [<<"hi">>, <<"lo">>, <<"mid">>]},
                                            {probit, #{reference_class => lo}, [<<"hi">>, <<"mid">>]}]].

drawn({ok, Figure}, Text, Count) ->
    {ok, Json} = bartmachine:figure_json(Figure),
    ?assertEqual({Text, Count}, {Text, length(binary:matches(Json, Text))}),
    {ok, Png} = bartmachine:figure_png(Figure, #{width => 300, height => 200}),
    ?assert(byte_size(Png) > 1000).

%% the ATE of a causal forest that leaves flagged units out is over the others, as the ATT and the ATC
forest_tidy_test_() ->
    ?T(begin
           #{x := [{_, X1} | _] = X, y := Y, treatment := Z} = bartmachine_extended_tests:data(),
           Want = expected("causal"),
           {ok, Model} = bartmachine:bart_machine_bcf(X, Z, Y, (bartmachine_extended_tests:options(2))#{num_effect_trees => 5, overlap_cut => 0.1, exclude_flagged => true,
                                                                                            propensity => [0.3 + 0.4 * V || V <- X1]}),
           {ok, #{num_flagged := Flagged, ate_draws := All, averaged_ate_draws := Averaged}} = bartmachine:summary_values(Model),
           same(<<"forest.num_flagged">>, Want, Flagged),
           ?assertNotEqual(All, Averaged),
           [begin
                {ok, Rows} = bartmachine:tidy(Model, Opts),
                [same(<<Name/binary, ".", What/binary>>, Want, [maps:get(Key, Row) || Row <- Rows])
                 || {What, Key} <- [{<<"estimate">>, estimate}, {<<"std.error">>, std_error}, {<<"conf.low">>, conf_low}, {<<"conf.high">>, conf_high}, {<<"n">>, n}]]
            end || {Name, Opts} <- [{<<"forest">>, #{}}, {<<"forest_80">>, #{conf_level => 0.8}}]]
       end).

multiclass_test_() ->
    ?T(begin
           {X, Y} = multiclass_data(),
           [begin
                {ok, Model} = bartmachine:bart_machine_multiclass(X, Y, maps:merge(bartmachine_extended_tests:options(2), Opts#{multiclass_method => Method})),
                {ok, #{pred_type := multiclass, multiclass_method := Method, classes := Classes}} = Values = bartmachine:summary_values(Model),
                ?assertEqual([<<"hi">>, <<"lo">>, <<"mid">>], Classes),
                summary(<<"summary_", (atom_to_binary(Method))/binary>>, expected("multiclass"), Values),
                errors(<<"errors_", (atom_to_binary(Method))/binary>>, expected("multiclass"), Model, X, Y),
                has(bartmachine:glance(Model), "multiclass")
            end || {Method, Opts} <- [{sequential, #{class_order => [lo, mid, hi]}}, {probit_independent, #{}}, {probit, #{reference_class => lo}}]]
       end).

build_info_test() ->
    #{version := Version, compiler := _, openmp := _, kernels := _, fast_math := <<"false">>} = bartmachine:bart_machine_build_info(),
    ?assertEqual(bartmachine:engine_version(), Version).

choice_of_a_gpu_test() ->
    ok = bartmachine:set_bart_machine_gpu(off),
    ?assertEqual(<<"CPU (no GPU was asked for)">>, bartmachine:bart_machine_gpu_status()),
    ok = bartmachine:set_bart_machine_gpu(),
    ?assertNotEqual(<<>>, bartmachine:bart_machine_gpu_status()),
    [?assert(Memory > 0) || #{memory := Memory} <- bartmachine:bart_machine_gpu_devices()],
    {error, {invalid, Message}} = bartmachine:set_bart_machine_gpu(cuda),
    ?assertMatch({_, _}, binary:match(Message, <<"gpu must be auto, off">>)),
    ok = bartmachine:set_bart_machine_gpu(off).

%% The trees drawn to files in the working directory, with the sizes of R's (bindings/reference/illustrations)
illustrations_test_() ->
    ?T(begin
           {X, Y} = bartmachine_studies_tests:data("regression"),
           {ok, Layouts} = file:read_file(filename:join([?REFERENCE, "illustrations", "layouts.txt"])),
           Sizes = [{binary_to_integer(W), binary_to_integer(H)}
                    || Line <- binary:split(Layouts, <<"\n">>, [global]), [<<"size">>, <<"small">>, _, W, H] <- [binary:split(Line, <<"\t">>, [global])]],
           ?assertEqual(4, length(Sizes)),
           Names = [lists:flatten(io_lib:format("BART_sample_~5..0b.png", [G])) || G <- [1, 2, 3, 4]],
           Files = fun() -> {ok, F} = file:list_dir("."), lists:sort(F) end,
           Clear = fun() -> [ok = file:delete(F) || F <- Files()] end,
           {ok, Before} = file:get_cwd(),
           Folder = filename:join(os:getenv("TMPDIR", "/tmp"), "illustrations-" ++ integer_to_list(erlang:unique_integer([positive])) ++ os:getpid()),
           ok = file:make_dir(Folder),
           ok = file:set_cwd(Folder),
           try
               Fit = #{num_trees => 3, num_burn_in => 50, num_samples => 4, num_chains => 1, seed => 5, num_threads => 1},
               {ok, Plain} = bartmachine:bart_machine(X, Y, Fit),
               ?assertEqual([], Files()),
               {Said, {ok, Drawn}} = bartmachine_studies_tests:printed(fun() ->
                   bartmachine:bart_machine(X, Y, Fit#{verbose => true, print_tree_illustrations => true})
               end),
               Last = <<"printing the illustrations of the trees of 4 posterior samples, which is slow...\n">>,
               ?assertEqual(Last, binary:part(Said, byte_size(Said), -byte_size(Last))),
               ?assertEqual(bartmachine:to_binary(Plain), bartmachine:to_binary(Drawn)),
               ?assertEqual(Names, Files()),
               [begin
                    {ok, <<137, "PNG\r\n", 26, "\n", 13:32, "IHDR", W:32, H:32, _:9/binary, 768:32, "PLTE", _:772/binary, Size:32, "IDAT", Data:Size/binary, _/binary>>} = file:read_file(Name),
                    ?assertEqual(H * (W + 1), byte_size(zlib:uncompress(Data)))
                end || {Name, {W, H}} <- lists:zip(Names, Sizes)],
               Clear(),
               Few = #{num_trees => 2, num_burn_in => 5, num_samples => 2, num_chains => 1, seed => 1, print_tree_illustrations => true},
               Thirds = [if V < 5 -> a; V < 9 -> b; true -> c end || V <- Y],
               [begin
                    {ok, _} = Call(),
                    ?assertEqual(lists:sublist(Names, 2), Files()),
                    Clear()
                end || Call <- [fun() -> bartmachine:bart_machine_extended(X, Y, Few#{heteroskedastic => true}) end,
                                fun() -> bartmachine:bart_machine_ordinal(X, Thirds, [a, b, c], Few) end,
                                fun() -> bartmachine:bart_machine_cv(X, Y, (maps:remove(num_trees, Few))#{num_trees_cvs => [2], k_cvs => [2], k_folds => 2}) end,
                                fun() -> bartmachine:bart_machine_cv(X, Thirds, (maps:remove(num_trees, Few))#{levels => [a, b, c], num_trees_cvs => [2], k_cvs => [2], k_folds => 2}) end]],
               %% with response_transform => log, by bart_machine/3 and by the cross-validation: once
               Positive = [V - lists:min(Y) + 1 || V <- Y],
               OfLog = [{binary_to_integer(W), binary_to_integer(H)}
                        || Line <- binary:split(Layouts, <<"\n">>, [global]), [<<"size">>, <<"small_log">>, _, W, H] <- [binary:split(Line, <<"\t">>, [global])]],
               {ok, LogModel} = bartmachine:bart_machine(X, Positive, Fit#{response_transform => log, print_tree_illustrations => true}),
               {ok, #{log_response := true}} = bartmachine:extended_info(LogModel),
               ?assertEqual(Names, Files()),
               ?assertEqual(OfLog, [begin {ok, <<_:16/binary, W:32, H:32, _/binary>>} = file:read_file(Name), {W, H} end || Name <- Names]),
               Clear(),
               {SaidOfLog, {ok, #{model := Tuned}}} = bartmachine_studies_tests:printed(fun() ->
                   bartmachine:bart_machine_cv(X, Positive, (maps:remove(num_trees, Few))#{num_trees_cvs => [2], k_cvs => [2], k_folds => 2,
                                                                                         response_transform => log, verbose => true})
               end),
               {ok, #{log_response := true}} = bartmachine:extended_info(Tuned),
               ?assertEqual(1, length(binary:matches(SaidOfLog, <<"printing the illustrations of the trees of 2 posterior samples">>))),
               ?assertEqual(lists:sublist(Names, 2), Files()),
               Clear(),
               [begin
                    {error, {invalid, Message}} = Call(),
                    ?assertMatch({_, _}, binary:match(Message, <<"print_tree_illustrations">>))
                end || Call <- [fun() -> bartmachine:bart_machine(X, Thirds, Few) end, fun() -> bartmachine:bart_machine_cv(X, Thirds, maps:remove(num_trees, Few)) end,
                                fun() -> bartmachine:bart_machine_hurdle(X, Y, Few) end, fun() -> bartmachine:bart_machine_arr(X, Y, 2, Few) end]],
               ?assertEqual([], Files())
           after
               Clear(),
               ok = file:set_cwd(Before),
               ok = file:del_dir(Folder)
           end
       end).
