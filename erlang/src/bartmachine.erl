-module(bartmachine).
-moduledoc """
Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with intervals, the importance of variables and more. A thin layer over the C++ engine of the R package bartMachine.

```erlang
X = [{<<"area">>, [35.0, 62.5, 48.0, ...]}, {<<"city">>, [<<"Rome">>, <<"Oslo">>, <<"Rome">>, ...]}],
{ok, Model} = bartmachine:bart_machine(X, Prices, #{seed => 1, num_chains => 4}),
{ok, [Mean]} = bartmachine:predict(Model, [{<<"area">>, [50.0]}, {<<"city">>, [<<"Oslo">>]}]),
{ok, [{Lower, Upper}]} = bartmachine:calc_prediction_intervals(Model, [{<<"area">>, [50.0]}, {<<"city">>, [<<"Oslo">>]}]).
```

**Data.** A table is a list of `{Name, Values}` or a map from names to values; names are binaries or atoms. (The columns of a map are in the order
of their names.) A column whose values are numbers is a column of numbers; one whose values are binaries or atoms is a factor, with levels sorted by
their bytes. The atoms `nan`, `nil`, `undefined` and `null` are missing values. A response of numbers gives a regression, one of binaries or atoms
(two different ones) a classification.

**Results.** Every function returns `{ok, Result}` or `{error, Reason}` with `Reason` being `{invalid, Message}` for a wrong argument,
`{failed, Message}` for anything else, and `interrupted`. Numbers that are not finite come back as `nan`, `infinity` and `neg_infinity`.

**Long calls** run on dirty CPU schedulers, so they do not hold up other processes. They end early, with `{error, interrupted}`, when the calling
process dies or when a flag given as the option `stop` is raised (`new_stop/0`, `stop/1`). With the option `progress => Pid`, `Pid` gets
`{bartmachine_progress, Caller, Share}` now and then.

**Messages.** With the option `verbose => true` (`false` by default) the functions that build models print what R prints before it builds them, to the
standard output, and `var_selection_by_permute/3` and those that predict at new data give R's warnings through `logger`: too few permutations to select
anything; columns or levels of factors that the training data did not have, which predictions ignore. Functions for which R says nothing take the
option and print nothing.

Models are freed by the garbage collector.
""".

-export([reduce/2, mean/1, regression_errors/2, classification_errors/3]).
-export([default_options/0, engine_version/0, new_stop/0, stop/1, reset/1]).
-export([bart_machine_progress/1, bart_machine_progress/2, bart_machine_watch/1, bart_machine_watch/2, bart_machine_stop/1, bart_machine_stop/2, bart_machine_wait/1, bart_machine_wait/2]).
-export([bart_machine/2, bart_machine/3, replicates/4, bart_machine_arr/3, bart_machine_arr/4, predict/2, predict/3, predict/5,
         predict_bart_machine_arr/2, predict_bart_machine_arr/3, predict_class/2, predict_class/3, bart_predict_for_test_data/3,
         bart_predict_for_test_data/4, bart_machine_get_posterior/2, bart_machine_get_posterior/3, calc_credible_intervals/2,
         calc_credible_intervals/3, calc_prediction_intervals/2, calc_prediction_intervals/3, pd_plot/4, pd_plot/5]).
-export([info/1, summary/1, summary/2, print/1, summary_values/1, summary_values/2, num_rows/1, feature_names/1, training_columns/1, classes/1,
         set_classes/3, set_num_threads/2, get_sigsqs/1, get_var_counts_over_chain/1, get_var_counts_over_chain/2, get_var_props_over_chain/1,
         get_var_props_over_chain/2, split_probabilities/1, split_concentrations/1, interaction_counts/1, convergence/1, tree_shapes/1, sigsq_record/1,
         acceptance_record/1]).
-export([to_binary/1, to_binary/2, from_binary/1, bart_machine_save/2, bart_machine_save/3, bart_machine_load/1, kind/1, kind_of/1]).
-export([default_wrapper_options/0, bart_machine_causal/4, bart_machine_survival/4, bart_machine_competing_risks/4, bart_machine_recurrent/4,
         bart_machine_hurdle/3, bart_machine_count/3, wrapper_info/1, fit_results/1, bart_machine_hazard_ratio/4]).
-export([default_multiclass_options/0, bart_machine_multiclass/3, multiclass_info/1, multiclass_fit_results/1, multiclass_errors/3,
         multiclass_covariances/1]).
-export([bart_machine_extended/3, bart_machine_ordinal/4, extended_info/1, bart_machine_get_sd_posterior/2, bart_machine_get_sd_posterior/3,
         get_linear_part/1, get_cutpoints/1, get_error_density/1, get_error_density/2, bart_machine_aft_survival/4, extended_trees/1, extended_fit_results/1]).
-export([default_bcf_options/0, bart_machine_bcf/4, bcf_info/1, bcf_fit_results/1, bcf_effects/3]).
-export([check_assumption_homoskedasticity/2, check_assumption_homoskedasticity/3, check_assumption_independence/2, check_assumption_error_normality/1,
         check_assumption_error_normality/2, glance/1, tidy/1, tidy/2, augment/2, bart_machine_build_info/0]).
-export([check_calibration/2, check_calibration/3, log_predictive_density/2, log_predictive_density/3, check_posterior_predictive/2,
         check_posterior_predictive/3, check_survival_predictions/2, check_survival_predictions/3, check_causal_assumptions/2, check_causal_assumptions/3,
         check_systematic_error_regions/2, check_systematic_error_regions/3, check_extrapolation/3, check_extrapolation/4, check_text/2]).
-export([plot_check_calibration/1, plot_check_posterior_predictive/1, plot_check_survival_predictions/1, plot_check_causal_assumptions/1,
         plot_check_systematic_error_regions/1, plot_check_extrapolation/1]).
-export([set_bart_machine_gpu/0, set_bart_machine_gpu/1, bart_machine_gpu_status/0, bart_machine_gpu_devices/0]).
-export([k_fold_cv/3, bart_machine_cv/3, cov_importance_test/3, var_selection_by_permute/3, var_selection_by_permute_cv/3,
         investigate_var_importance/1, investigate_var_importance/2, investigate_var_importance/3, interaction_investigator/3, rmse_by_num_trees/3]).
-export([linearity_test/3, permutation_stop_after/2, ols_residuals/2, dummify_data/1, dummify_data/2, bart_machine_convergence_diagnostics/2,
         bart_machine_convergence_diagnostics/3, print_convergence_diagnostics/1, leaves/2, node_prediction_training_data_indices/3,
         get_projection_weights/3, get_projection_weights/4, extract_raw_node_data/3]).
-export([plot_check_assumption_error_normality/1, plot_check_assumption_homoskedasticity/3, plot_y_vs_yhat/3, plot_convergence_diagnostics/1, plot_convergence_diagnostics/2,
         plot_sigsqs_histogram/2, plot_investigate_var_importance/2, plot_interaction_investigator/2, plot_rmse_by_num_trees/1, plot_cov_importance_test/2,
         plot_var_selection_by_permute/2, figure_png/2, figure_rgba/2, figure_json/1, shapiro_wilk/1]).

-export_type([build/0, check/0, extended/0, bcf/0, multiclass/0, wrapper/0, results/0, model/0, table/0, response/0, options/0, reason/0, stop/0, figure/0, number_or_missing/0]).

-opaque model() :: {bartmachine_model, reference(), undefined | {term(), term()}, pos_integer()}.
-opaque multiclass() :: {bartmachine_multiclass, reference(), pos_integer()}.
-opaque extended() :: {bartmachine_extended, reference(), pos_integer()}.
-opaque bcf() :: {bartmachine_bcf, reference(), pos_integer()}.
-opaque build() :: {bartmachine_build, reference(), fun(({atom(), reference()}, reference()) -> {ok, term()})}.  % what makes the result of the engine's model and the build
-opaque wrapper() :: {bartmachine_wrapper, reference(), pos_integer()}.
-type results() :: #{atom() => [number_or_missing()] | [[number_or_missing()]]}.
-opaque stop() :: {bartmachine_stop, reference()}.
-opaque figure() :: {bartmachine_figure, reference()}.
-opaque check() :: {bartmachine_check, atom(), reference()}.
-type name() :: binary() | atom().
-type missing() :: nan | nil | undefined | null.
-type number_or_missing() :: number() | nan | infinity | neg_infinity.
-type column() :: [number() | missing()] | [binary() | atom()].
-type table() :: [{name(), column()}] | #{name() => column()}.
-type response() :: [number()] | [binary() | atom()].
-type options() :: #{atom() => term()}.
-type reason() :: {invalid, binary()} | {failed, binary()} | interrupted.
-type result(T) :: {ok, T} | {error, reason()}.

-define(MISSING(V), (V =:= nan orelse V =:= nil orelse V =:= undefined orelse V =:= null)).
-define(LOSSES, [brier, log, misclassification, rps, rmse, log_density]).  % in the order of BART_LOSS_...; the engine checks which of them the response allows
-define(CV_OPTIONS, [num_trees_cvs, k_cvs, nu_q_cvs, alpha_cvs, num_cuts_cvs, sample_k_cvs, sparse_cvs, heteroskedastic_cvs, k_folds, folds_vec, loss_function, prob_rule_class, search,
                     search_budget, cv_chain_share, share_models, heteroskedastic, num_variance_trees, variance_prior_sd]).
-define(CALL, [progress, stop, verbose]).
-define(HELD_OUT, [new_data, new_y, stop]).

%% ---------------------------------------------------------------------------------------------------------------------------------------

-doc """
The options of a model with their defaults, which are the engine's. Every function that builds models takes them in its map of options.

`num_trees`, `num_burn_in`, `num_samples` (0 (the default): 1500 for binary classification with a sampled k, else 1000), `alpha`, `beta`, `k` (`undefined`: 5 with a `quantile`, else 2), `q`, `nu`, `mh_prob_steps` (a tuple of three probabilities), `num_chains` (0: one per
thread), `thin`, `num_cuts`, `dispersed_starts`, `change_any_node`, `sample_k` (`undefined`: the engine's default, which samples `k` for classification only), `sparse` (`undefined`: the default of the model, on, but off
for `bart_machine_causal/4`, whose small average effects the sparse prior shrinks), `num_warm_start`, `factor_orders`, `use_missing_data`,
`missing_indicators`, `keep_leaf_y_avg` (the kept trees also hold the average response of the training rows in every leaf; it changes no draw, and
the model file never holds them), `response_transform` (`none`, or `log`: a regression of the logarithm of a response above 0, whose predictions and
intervals are on the scale of the response, for `bart_machine/3`, `bart_machine_extended/3`, `bart_machine_cv/3` and `k_fold_cv/3`; the other functions refuse
it: give them the logarithm as the response), `quantile` (`undefined`, or a probability strictly between 0 and 1: a regression of that quantile of the response instead of
its mean, such as 0.5 for the median, for `bart_machine/3`, `bart_machine_extended/3` and `k_fold_cv/3`, whose errors are then the check loss; the other functions refuse
it; not to be confused with `q`), `nonparametric_errors` (`true`: the errors of a regression are a Dirichlet-process mixture of normals, estimated with the
trees, instead of normal; for `bart_machine/3` and `bart_machine_extended/3`, with `linear_covariates` or without; the other functions refuse it), `error_prior`
(`undefined`, or with `nonparametric_errors` a map of any of the parts of its prior: `nu` (10; above 2), `q` (0.95), `mean_scale` (10), `max_clusters` (a tenth of the
number of rows, rounded down, at least 2), `power` (0.5), `concentration` (sampled unless it is given)), `s_sq_y` (`ols`: the mean squared residual of a linear regression or, if that leaves fewer than a fifth of the rows as degrees of freedom, the variance of the response; `ols_df`: the squared residuals of a linear regression divided by its degrees of freedom; `variance`: the variance of the response), `sig_sq_est` (`undefined`: computed), `seed` (`undefined`: a different model every time),
`cov_prior_vec` (`undefined`, or a weight per column), `interaction_constraints` (groups of names of columns, or numbers from 1, that may interact; `[]`: all may) and
`num_threads` (the threads of the engine; by default the logical processors). The names are those of the R package bartMachine, whose help says
what each does.

With a `seed` and `num_chains` a model is the same on every machine and for every number of threads.
""".
-spec default_options() -> options().
default_options() ->
    (bartmachine_nif:default_options())#{cov_prior_vec => undefined, interaction_constraints => [], num_threads => default_threads()}.

default_threads() ->
    case erlang:system_info(logical_processors_available) of
        N when is_integer(N), N > 0 -> N;
        _ -> erlang:system_info(schedulers)
    end.

-doc """
Sums or means of the columns or the rows of a matrix (a list of rows), as R's bartMachine computes them (the engine's reduction): plain sums in
index order, a mean divided once by its count, so that they equal R's bit for bit (`lists:sum/1` can differ in the last bits). Options: `over`
(`columns`, the default, or `rows`), `mean` (`true`, the default) and `skip_nan` (`false`): with it, `nan` values are left out of the sum and the
count, and a column or row without any number gives `nan`.
""".
-spec reduce([[number_or_missing()]], options()) -> result([number_or_missing()]).
reduce(Rows, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [over, mean, skip_nan]),
        is_list(Rows) andalso lists:all(fun is_list/1, Rows) orelse invalid("a matrix is a list of rows"),
        M = case Rows of [] -> 0; [First | _] -> length(First) end,
        lists:all(fun(R) -> length(R) =:= M end, Rows) orelse invalid("the rows of a matrix must have the same length"),
        OfRows = case maps:get(over, Opts, columns) of columns -> false; rows -> true; _ -> invalid("over must be columns or rows") end,
        Flag = fun(K, D) -> case maps:get(K, Opts, D) of B when is_boolean(B) -> B; _ -> invalid(io_lib:format("~p must be true or false", [K])) end end,
        case bartmachine_nif:reduce(by_columns(matrix, Rows), length(Rows), M, OfRows, Flag(mean, true), Flag(skip_nan, false)) of
            {ok, Bin} -> {ok, floats(Bin)};
            Error -> Error
        end
    end).

-doc "The mean of numbers, as R's bartMachine computes it: `reduce/2` of a vector. `nan` for no numbers.".
-spec mean([number_or_missing()]) -> number_or_missing().
mean([]) -> nan;
mean(Values) ->
    {ok, [M]} = reduce([[V] || V <- Values], #{}),
    M.

-doc """
The errors of predictions of `Y`, as R's bartMachine computes them (its summary, `k_fold_cv` and `bart_predict_for_test_data`), bit for bit:
`#{l1, l2, rmse, pseudo_rsq}`, the sums of the absolute and of the squared errors, the RMSE and 1 - L2 / the sum of squared deviations from the mean.
""".
-spec regression_errors([number()], [number()]) -> result(#{l1 := float(), l2 := float(), rmse := float(), pseudo_rsq := number_or_missing()}).
regression_errors(Y, Prediction) ->
    guarded(fun() ->
        is_list(Y) andalso is_list(Prediction) andalso length(Y) =:= length(Prediction) orelse invalid("the response and the predictions must be lists of the same length"),
        case bartmachine_nif:errors(doubles(y, Y), doubles(prediction, Prediction), undefined) of
            {ok, {L1, L2, Rmse, PseudoRsq}} -> {ok, #{l1 => L1, l2 => L2, rmse => Rmse, pseudo_rsq => PseudoRsq}};
            Error -> Error
        end
    end).

-doc """
The errors of `Prob`, the probabilities of the first class, for `Y`, 1 for a row of the first class and 0 for the second, as R's bartMachine computes
them, bit for bit: `#{counts, misclassified, brier, log_loss}`, `counts` the rows `[[A, B], [C, D]]` of the confusion matrix (actual by predicted,
the first class first); a row is predicted to be of the first class when its probability is above `ProbRule`.
""".
-spec classification_errors([number()], [number()], number()) -> result(map()).
classification_errors(Y, Prob, ProbRule) ->
    guarded(fun() ->
        is_list(Y) andalso is_list(Prob) andalso length(Y) =:= length(Prob) orelse invalid("the response and the probabilities must be lists of the same length"),
        case bartmachine_nif:errors(doubles(y, Y), doubles(prob, Prob), number(prob_rule_class, ProbRule)) of
            {ok, {[A, B, C, D], Misclassified, Brier, LogLoss}} ->
                {ok, #{counts => [[A, B], [C, D]], misclassified => Misclassified, brier => Brier, log_loss => LogLoss}};
            Error -> Error
        end
    end).

-doc "The version of the engine, which is that of the R package bartMachine, not of this application.".
-spec engine_version() -> binary().
engine_version() -> bartmachine_nif:version().

-doc """
A flag that ends long calls: give it as the option `stop` and call `stop/1` from any process. The flag is also raised when the process that made
it dies.
""".
-spec new_stop() -> stop().
new_stop() ->
    {ok, Ref} = bartmachine_nif:stop_new(),
    {bartmachine_stop, Ref}.

-doc "Raises a flag: the calls that have it end with `{error, interrupted}` within about 0.1 seconds, and so do later ones until `reset/1`.".
-spec stop(stop()) -> ok.
stop({bartmachine_stop, Ref}) -> bartmachine_nif:stop_set(Ref, true).

-doc "Lowers a flag.".
-spec reset(stop()) -> ok.
reset({bartmachine_stop, Ref}) -> bartmachine_nif:stop_set(Ref, false).

%% ---- models ---------------------------------------------------------------------------------------------------------------------------

-doc #{equiv => bart_machine(X, Y, #{})}.
-spec bart_machine(table(), response()) -> result(model()).
bart_machine(X, Y) -> bart_machine(X, Y, #{}).

-doc """
Builds a model of `Y` at the rows of `X`: for regression if `Y` is numbers, for classification if it is binaries or atoms, of which there must be
two different ones. The model then predicts the probability of the option `target`, by default the second class when their texts are sorted
(`<<"yes">>`, `true`). More than two classes (and no `target`) give a multiclass model, as R's `bartMachine()` does: see `bart_machine_multiclass/3`.

Options: those of `default_options/0`, and `target`, `progress`, `stop` and `verbose` (`true` prints what R's `bartMachine(verbose = TRUE)` prints before
the sampler starts); and `print_tree_illustrations`: `true` also draws the trees to PNG files in the working directory (`file:get_cwd/0`), a file per
posterior sample with its trees side by side: `BART_sample_00001.png`, `BART_sample_00002.png`, ... At a split is its rule, which sends a row to the left, at a
leaf its value. This is slow, and there are as many files as samples: use it with few trees and samples. Not for more than two classes, as in R.
With `response_transform => log`, a `quantile` or `nonparametric_errors => true` the model is that of `bart_machine_extended/3`.

`wait => false` gives a build at once, while the model is built in the background: `bart_machine_progress/1` tells how far it is, `bart_machine_stop/1` ends it early and
`bart_machine_wait/1` gives the model. Without `progress` and `stop`.
""".
-spec bart_machine(table(), response(), options()) -> result(model() | multiclass() | extended() | build()).
bart_machine(X, Y, Opts) ->
    case is_multiclass(Y, Opts) of
        true ->
            guarded(fun() ->
                refuse_illustrations(Opts),
                bart_machine_multiclass(X, Y, maps:remove(print_tree_illustrations, Opts))
            end);
        false ->
            case is_log(Opts) orelse is_quantile(Opts) orelse is_nonparametric(Opts) of
                true -> bart_machine_extended(X, Y, Opts);
                false -> fit_two(X, Y, Opts)
            end
    end.

%% a model of the logarithm of the response, which is an extended one
is_log(#{response_transform := log}) -> true;
is_log(_) -> false.

is_quantile(Opts) -> is_map(Opts) andalso maps:get(quantile, Opts, undefined) =/= undefined.

is_nonparametric(#{nonparametric_errors := true}) -> true;
is_nonparametric(_) -> false.

%% more than two classes: a multiclass model, as R's bartMachine() makes one
is_multiclass(Y, Opts) when is_list(Y), is_map(Opts), not is_map_key(target, Opts) ->
    length(lists:usort(Y)) > 2 andalso lists:all(fun(V) -> is_binary(V) orelse (is_atom(V) andalso not ?MISSING(V)) end, Y);
is_multiclass(_, _) -> false.

fit_two(X, Y, Opts) ->
    guarded(fun() ->
        {Table, Response, Options} = Problem = problem(X, Y, Opts, [target, print_tree_illustrations, wait]),
        Draw = flag(print_tree_illustrations, Opts, false),
        {Columns, N, _} = Table,
        {YBin, _, Classes} = Response,
        verbose(Opts) andalso message(fit_messages(Problem, Y, Opts)),
        made(bartmachine_nif:fit(Columns, N, YBin, Options, progress_or_background(Opts), caller_flag(), user_flag(Opts)), Opts, fun(Ref) ->
            give_classes(Ref, Classes),
            Draw andalso illustrate(Ref, Opts),
            {bartmachine_model, Ref, Classes, maps:get(num_threads, Options)}
        end)
    end).

%% ---- models that are built in the background: R's wait = FALSE. The engine has the thread, which sends nothing and has a copy of the data

%% the option wait, checked
waits(Opts) ->
    flag(wait, Opts, true) orelse begin
        (is_map_key(progress, Opts) orelse is_map_key(stop, Opts)) andalso
            invalid("progress and stop are for wait => true: use bart_machine_progress/1 and bart_machine_stop/1 of the build instead"),
        false
    end.

progress_or_background(Opts) ->
    case waits(Opts) of
        true -> progress(Opts);
        false -> background
    end.

%% What a function that builds a model gives, of what the NIF gave it: Model(Ref) or, with wait => false, a build that calls Model when it is done
made({ok, Ref}, Opts, Model) ->
    case waits(Opts) of
        true -> {ok, Model(Ref)};
        false -> {ok, {bartmachine_build, Ref, fun({_, Built}, _) -> {ok, Model(Built)} end}}
    end;
made(Error, _, _) -> Error.

-doc #{equiv => bart_machine_progress(Build, #{})}.
-spec bart_machine_progress(build()) -> result(map()).
bart_machine_progress(Build) -> bart_machine_progress(Build, #{}).

-doc """
How far a model is that is built in the background (`wait => false` of `bart_machine/3` and its relatives), as R's `bart_machine_progress()`: a map with `iterations` (what each chain
has done, burn-in included), `num_iterations` (what each will do), `num_samples_completed` (the draws after the burn-in so far, of all chains), `num_samples` (those asked for),
`progress` (the share of the iterations that is done), `done` (whether nothing runs any more), `stopped` (whether `bart_machine_stop/1` ended it), `failed` (whether an error did, which
`bart_machine_wait/1` gives), `time_elapsed_in_min` and `time_remaining_estimate` (minutes; `undefined` before the first iteration, after a stop and when done). The option
`verbose => true` also prints it, as R does. `print/1` of a build shows it too. The others are `undefined` where they do not apply:

- `models`: the names of the models, if several belong together (propensity scores and outcome, the types of event, the parts of a hurdle model, the binary models of the sequential
  multiclass method). `iterations` then has a list per chain with a number per model, `num_iterations` a number per model, `num_samples_completed` counts the draws that all of them have
  (for causal effects those of the outcome), and `progress` is about the share of all the work;
- `cross_validated`: of `bart_machine_cv/3`, about the share of the cross-validation that is done. `iterations` and `num_samples_completed` are those of the model after it;
- `convergence`: of the draws after the burn-in so far, the same number from every chain: a map with `diagnostics` (a map of the columns `quantity`, `rhat`, `ess_bulk` and `ess_tail`: of
  `<<"f(x)">>`, the largest R-hat and the smallest effective sizes of `num_rows` training rows, and, if the model has a single one, of `<<"sigma^2">>`), `num_rows`, `num_chains`,
  `num_draws_per_chain`, `every` (if more than 1, only 1 of every so many draws was used) and `reason` (why there are no numbers, or `undefined`);
- `sampling_error`: that of the mean prediction, as a share of the variance of the response. It falls as chains or draws are added and is no sign of convergence.

The last two are for the models of `bart_machine/3` for up to two classes, `bart_machine_extended/3` and `bart_machine_ordinal/4` (which has no sampling error). They can take a second or
two when there are many draws, on a dirty scheduler; the option `convergence => false` leaves them out. They only inform: a small R-hat does not prove convergence, and stopping when it
looks good makes it too optimistic.
""".
-spec bart_machine_progress(build(), options()) -> result(map()).
bart_machine_progress({bartmachine_build, Ref, _}, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [verbose, convergence]),
        Verbose = verbose(Opts),
        {ok, {Items, Text}} = bartmachine_nif:build_progress(Ref, flag(convergence, Opts, true), false, caller_flag()),
        Verbose andalso message({ok, Text}),
        {ok, progress_map(Items)}
    end);
bart_machine_progress(_, _) -> not_a_build().

progress_map(Items) ->
    Of = progress_items(Items),
    One = fun(Name) -> [V] = maps:get(Name, Of), V end,
    Is = fun(Name) -> One(Name) /= 0 end,
    Maybe = fun(Name) -> case Of of #{Name := [V]} when V =/= nan -> V; _ -> undefined end end,
    {Iterations, NumIterations, Models} = case Of of
        #{<<"models">> := Names} ->
            [Chains] = [Rows || {<<"iterations">>, [Rows, _], _} <- Items],
            {transpose(chunks(whole(maps:get(<<"iterations">>, Of)), Chains)), whole(maps:get(<<"num_iterations">>, Of)), Names};
        _ -> {whole(maps:get(<<"iterations">>, Of)), round(One(<<"num_iterations">>)), undefined}
    end,
    #{iterations => Iterations, num_iterations => NumIterations, models => Models, cross_validated => Maybe(<<"cross_validated">>),
      convergence => convergence_of(Of), sampling_error => Maybe(<<"sampling_error">>),
      num_samples_completed => round(One(<<"num_samples_completed">>)), num_samples => round(One(<<"num_samples">>)), progress => One(<<"progress">>),
      done => Is(<<"done">>), stopped => Is(<<"stopped">>), failed => Is(<<"failed">>), time_elapsed_in_min => One(<<"time_elapsed_in_min">>),
      time_remaining_estimate => case One(<<"time_remaining_estimate">>) of nan -> undefined; T -> T end}.

%% by name: lists of numbers and of texts
progress_items(Items) ->
    maps:from_list([case Item of {Name, _, Bin} -> {Name, floats(Bin)}; {Name, Texts} -> {Name, Texts} end || Item <- Items]).

convergence_of(#{<<"convergence_quantity">> := Quantity, <<"convergence_reason">> := [Reason]} = Of) ->
    Columns = maps:from_list([{Name, maps:get(<<"convergence_", (atom_to_binary(Name))/binary>>, Of)} || Name <- [rhat, ess_bulk, ess_tail]]),
    Counts = maps:from_list([begin [V] = maps:get(<<"convergence_", (atom_to_binary(Name))/binary>>, Of), {Name, round(V)} end
                             || Name <- [num_rows, num_chains, num_draws_per_chain, every]]),
    Counts#{diagnostics => Columns#{quantity => Quantity}, reason => case Reason of <<>> -> undefined; _ -> Reason end};
convergence_of(_) -> undefined.

-doc #{equiv => bart_machine_watch(Build, #{})}.
-spec bart_machine_watch(build()) -> result(map()).
bart_machine_watch(Build) -> bart_machine_watch(Build, #{}).

-doc """
Plots the draws so far until the build has ended (R's `bart_machine_watch()`): sigma^2, or the number of leaves of a model without a single one, of every chain by iteration, with a gray line
at the end of the burn-in and the convergence so far as subtitle. Options:

- `on_plot`: a function that gets every plot: the map of `bart_machine_progress/1` with two more entries, `figure`, the plot, for `figure_png/2`, and `draws`, a map of the columns `chain`,
  `iteration` (0 is the start), `sigsq` (if the model has a single sigma^2) and `num_leaves` (of all trees). It may write the figure to a file again and again or send it to another process, is
  called in this process, and not before the first iteration. When it gives `false`, the watching ends, and not the build;
- `time_delay_in_seconds`: the time between two plots, at least 0.1 (5); `undefined` plots once;
- `timeout`: milliseconds after which the watching ends with `{error, interrupted}`, and the build goes on (`infinity`);
- `verbose`: `true` also prints the progress every time, as R does.

```erlang
{ok, Last} = bartmachine:bart_machine_watch(Build, #{time_delay_in_seconds => 1, on_plot => fun(#{figure := Figure}) ->
    {ok, Png} = bartmachine:figure_png(Figure, #{}),
    file:write_file("build.png", Png)
end}).
```

Gives the last of these maps; its `figure` is `undefined` if no chain had begun. Watching does not change the model. An error for the kinds of model that do not show their draws while they are built,
those whose progress has no `convergence`.
""".
-spec bart_machine_watch(build(), options()) -> result(map()).
bart_machine_watch({bartmachine_build, Ref, _}, Opts) ->
    Checked = guarded(fun() ->
        check_keys(Opts, [time_delay_in_seconds, on_plot, timeout, verbose]),
        Delay = maps:get(time_delay_in_seconds, Opts, 5),
        Delay =:= undefined orelse (is_number(Delay) andalso Delay >= 0.1)
            orelse invalid("time_delay_in_seconds must be a number of at least 0.1, or undefined to plot once"),
        OnPlot = maps:get(on_plot, Opts, fun(_) -> ok end),
        is_function(OnPlot, 1) orelse invalid("on_plot must be a function of one argument"),
        End = case maps:get(timeout, Opts, infinity) of
            infinity -> infinity;
            Timeout when is_integer(Timeout), Timeout >= 0 -> erlang:monotonic_time(millisecond) + Timeout;
            _ -> invalid("the timeout must be milliseconds or infinity")
        end,
        {ok, {Delay, OnPlot, End, verbose(Opts)}}
    end),
    case Checked of
        {ok, How} -> watch(Ref, How);
        Error -> Error
    end;
bart_machine_watch(_, _) -> not_a_build().

%% on_plot is called outside of guarded(), so that its errors are its own
watch(Ref, {Delay, OnPlot, End, Verbose} = How) ->
    case guarded(fun() -> look(Ref, Verbose) end) of
        {ok, #{done := Done, figure := Figure} = Now} ->
            GoOn = Figure =:= undefined orelse OnPlot(Now) =/= false,
            case Done orelse Delay =:= undefined orelse not GoOn of
                true -> {ok, Now};
                false ->
                    Next = erlang:monotonic_time(millisecond) + round(1000 * Delay),
                    case wait_until(Ref, min(Next, End)) of
                        {error, interrupted} when Next >= End -> {error, interrupted};
                        _ -> watch(Ref, How)
                    end
            end;
        Error -> Error
    end.

look(Ref, Verbose) ->
    {ok, {Items, Text, Figure}} = bartmachine_nif:build_look(Ref, caller_flag()),
    Verbose andalso message({ok, Text}),
    Of = progress_items(Items),
    Draws = #{chain => whole(maps:get(<<"draws_chain">>, Of)), iteration => whole(maps:get(<<"draws_iteration">>, Of)), num_leaves => whole(maps:get(<<"draws_num_leaves">>, Of))},
    {ok, (progress_map(Items))#{draws => case Of of #{<<"draws_sigsq">> := Sigsq} -> Draws#{sigsq => Sigsq}; _ -> Draws end,
                                figure => case Figure of undefined -> undefined; _ -> {bartmachine_figure, Figure} end}}.

-doc #{equiv => bart_machine_stop(Build, #{})}.
-spec bart_machine_stop(build()) -> ok | {error, reason()}.
bart_machine_stop(Build) -> bart_machine_stop(Build, #{}).

-doc """
Ends a build early, and returns at once (R's `bart_machine_stop()`). `bart_machine_wait/1` then gives the model with the draws that were made after the burn-in, the same number from
every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its seed, chains
and samples gives. A build that has ended stays as it is. The option `verbose => true` prints what R prints. (`stop/1`, in contrast, gives a fit up.)

The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model of a
cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
""".
-spec bart_machine_stop(build(), options()) -> ok | {error, reason()}.
bart_machine_stop({bartmachine_build, Ref, _}, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [verbose]),
        Verbose = verbose(Opts),
        case bartmachine_nif:build_call(Ref, stop) of
            {ok, Text} -> Verbose andalso io:put_chars(Text), ok;
            Error -> Error
        end
    end);
bart_machine_stop(_, _) -> not_a_build().

-doc #{equiv => bart_machine_wait(Build, infinity)}.
-spec bart_machine_wait(build()) -> result(model() | extended() | multiclass() | wrapper() | bcf() | map()).
bart_machine_wait(Build) -> bart_machine_wait(Build, infinity).

-doc """
Waits until a model is built and gives it (R's `bart_machine_wait()`), the same one every time: what the function that started it gives with `wait => true`, for `bart_machine_cv/3` its map.
With a `seed` it is the model that `wait => true` gives. Only this process waits, and no
scheduler. After `Timeout` milliseconds the waiting ends with `{error, interrupted}`, and the build goes on. `{error, {failed, _}}` if the build failed, or was stopped before there was a
model: before the burn-in was over, while propensity scores were estimated or during a cross-validation. Any process can use a build; it is given up when none refers to it any more.
""".
-spec bart_machine_wait(build(), timeout()) -> result(model() | extended() | multiclass() | wrapper() | bcf() | map()).
bart_machine_wait({bartmachine_build, Ref, Complete}, Timeout) when Timeout =:= infinity; is_integer(Timeout), Timeout >= 0 ->
    guarded(fun() ->
        End = case Timeout of infinity -> infinity; _ -> erlang:monotonic_time(millisecond) + Timeout end,
        case wait_until(Ref, End) of
            ok ->
                case bartmachine_nif:build_call(Ref, model) of
                    {ok, Model} -> Complete(Model, Ref);
                    Error -> Error
                end;
            Error -> Error
        end
    end);
bart_machine_wait({bartmachine_build, _, _}, _) -> {error, {invalid, <<"the timeout must be milliseconds or infinity">>}};
bart_machine_wait(_, _) -> not_a_build().

%% infinity is more than every integer
wait_until(Ref, End) ->
    {ok, Items} = bartmachine_nif:build_call(Ref, progress),
    #{<<"done">> := [Done]} = progress_items(Items),
    case Done /= 0 of
        true -> ok;
        false ->
            case erlang:monotonic_time(millisecond) >= End of
                true -> {error, interrupted};
                false -> timer:sleep(10), wait_until(Ref, End)
            end
    end.

not_a_build() -> {error, {invalid, <<"this is not what bart_machine/3 gives with wait => false">>}}.

%% The engine writes the names of the classes into the file, that of the class coded 1 first. An error if the model has others, or these in the other order.
give_classes(_, undefined) -> ok;
give_classes(Ref, {Other, Target}) ->
    case bartmachine_nif:set_labels(Ref, [text(Target), text(Other)]) of
        ok -> ok;
        Error -> throw_error(Error)
    end.

%% print_tree_illustrations => true: the trees of a model that was just built, to files in Erlang's working directory
illustrate(Ref, Opts) ->
    verbose(Opts) andalso message(bartmachine_nif:tree_illustrations(Ref, message, caller_flag(), undefined)),
    {ok, Folder} = file:get_cwd(),
    case bartmachine_nif:tree_illustrations(Ref, unicode:characters_to_binary(Folder), caller_flag(), user_flag(Opts)) of
        ok -> true;
        Error -> throw_error(Error)
    end.

%% the same for a model of bart_machine_extended/3: the trees of f(x)
illustrate_extended(Ref, Threads, Opts) ->
    {ok, Trees} = bartmachine_nif:extended_call(Ref, trees, Threads, caller_flag(), undefined),
    illustrate(Trees, Opts).

refuse_illustrations(Opts) ->
    flag(print_tree_illustrations, Opts, false) andalso invalid("print_tree_illustrations is not available for models of more than two classes").

%% What R prints before it builds a model. The target level is the class whose probability is predicted.
fit_messages({_, {_, _, Classes}, _} = Problem, Y, Opts) ->
    Target = case Classes of undefined -> <<"1">>; {_, Chosen} -> text(Chosen) end,
    study({fit_messages, Target, Classes =:= undefined andalso not is_log(Opts) andalso lists:all(fun is_integer/1, Y)}, Problem, quiet(Opts)).

-doc """
`NumModels` more models of `Y` at the rows of `X` with the options of `bart_machine/3`, with other trees: with the model of `bart_machine/3` first, they are R's
`bartMachineArr(Model, R = NumModels + 1)`, bit for bit, as their seeds follow from the option `seed`. `predict_bart_machine_arr/2` averages their
predictions. For regression and two classes; the options are those of `bart_machine/3`.
""".
-spec replicates(table(), response(), pos_integer(), options()) -> result([model()]).
replicates(X, Y, NumModels, Opts) ->
    guarded(fun() ->
        is_integer(NumModels) andalso NumModels >= 1 orelse invalid("there must be at least one replicate"),
        {Table, Response, Options} = problem(X, Y, Opts, [target]),
        {Columns, N, _} = Table,
        {YBin, _, Classes} = Response,
        case bartmachine_nif:replicates(Columns, N, YBin, Options, NumModels, progress(Opts), caller_flag(), user_flag(Opts)) of
            {ok, Refs} ->
                [give_classes(Ref, Classes) || Ref <- Refs],
                {ok, [{bartmachine_model, Ref, Classes, maps:get(num_threads, Options)} || Ref <- Refs]};
            Error -> Error
        end
    end).

-doc #{equiv => bart_machine_arr(X, Y, 10, #{})}.
-spec bart_machine_arr(table(), response(), options()) -> result([model()]).
bart_machine_arr(X, Y, Opts) -> bart_machine_arr(X, Y, 10, Opts).

-doc """
R's `bartMachineArr(Model, R = NumModels)`: the model of `bart_machine/3` and `NumModels - 1` replicates (`replicates/4`), whose predictions
`predict_bart_machine_arr/2` averages as R's `predict()` does. R's default is 10 models.
""".
-spec bart_machine_arr(table(), response(), pos_integer(), options()) -> result([model()]).
bart_machine_arr(X, Y, NumModels, Opts) ->
    guarded(fun() ->
        is_integer(NumModels) andalso NumModels >= 1 orelse invalid("there must be at least one model"),
        is_map(Opts) andalso is_map_key(print_tree_illustrations, Opts) andalso invalid("print_tree_illustrations is not available for arrays of models"),
        First = case bart_machine(X, Y, Opts) of
                    {ok, {bartmachine_model, _, _, _} = M} -> M;
                    {ok, _} -> invalid("an array is of models for regression or two classes");
                    Error -> throw_error(Error)
                end,
        case NumModels of
            1 -> {ok, [First]};
            _ ->
                case replicates(X, Y, NumModels - 1, Opts) of
                    {ok, More} -> {ok, [First | More]};
                    Error2 -> Error2
                end
        end
    end).

-doc #{equiv => predict(Model, X, #{})}.
-spec predict(model() | wrapper() | multiclass() | extended(), table()) -> result([float()] | [[float()]] | results()).
predict(Model, X) -> predict(Model, X, #{}).

-doc """
What a model of any kind predicts at every row of `X`, which needs the columns of the training data, by name and in any order; others are ignored. Options:
`stop`, and `verbose` (`true` warns of columns and levels of factors that the training data did not have, as R's `predict()` does), which every function that
predicts at new data takes, and those of the kind.

- **A model of `bart_machine/3`** of numbers or two classes: a list of the posterior means of the response or, for classification, of the probability of the
  target class. Of a regression, the option `summarize_posterior_via` gives the `median` or the `mode` (the peak of a kernel density) of the posterior draws of a row in place of
  their `mean`, as in R.
- **A multiclass model**: a list per row of the posterior mean of the probability of every class, in the order of its `classes`.
- **A model of `bart_machine_extended/3` or `bart_machine_ordinal/4`**: a map with `mean` (the response, the probability of the target
  class, or the latent mean of an ordinal model) and `lower`, `upper`, its central credible interval; for a regression `y_hat`, the prediction, which is the mean or what the option
  `summarize_posterior_via` says: for a model of the logarithm of the response whose noise depends on the predictors take the `median`, as a few extreme draws can make the mean far too large.
  `unreliable_means`, of a model of the logarithm with the `mean`, has the number of rows where they do, and `verbose` warns of them as R does. For a regression also `prediction_lower`, `prediction_upper`,
  the interval of a new response, and `sd_mean`, the posterior mean of the standard deviation of the noise; for an ordinal model `class_probs` (a list per row of a
  probability per level) and `class`, the number of the most probable level, from 1. With the option `keep_draws => true` also `draws` (a list per row), `sd_draws`
  (regression) and `class_draws` (ordinal: a list per row of a list per draw of a probability per level).
  A group that the training data did not have has the intercept 0, and the variance of the intercepts as further noise. Options: `conf_level` (0.95),
  `keep_draws`, `summarize_posterior_via`, `stop`, `verbose`.
- **A causal model**: the effects at the rows of `X`: `cate_draws` (a row per row, of the draws), `cate_mean`, `cate_sd`, `cate_lower`, `cate_upper`, `mu_0`,
  `mu_1`, `sd_0`, `sd_1`. Options: `conf_level` (0.95), `new_propensity` (the rows', if the model was given scores), `stop`.
- **Survival and competing risks**: the curves at the rows of `X` on the grid of times (`survival_mean` has a row per time and a column per row of `X`),
  the restricted mean survival time up to `rmst_horizon` (`undefined`: the last time of the grid), median survival times (`infinity` where the curve
  never reaches 1/2) and their summaries as R's `predict()`. Options: `rmst_horizon`, `conf_level` (0.95), `stop`.
- **A hurdle model**: `mean`, `sd`, `lower`, `upper` of E(y | x), the predictive interval `pi_lower`, `pi_upper`, `prob_zero`, `positive_mean` and, with the
  option `keep_draws`, `mean_draws` and `predictive_draws`. Options: `conf_level` (0.95), `seed` of the predictive draws (`undefined`: the model's, or
  a fresh one if it has none), `keep_draws` (false), `stop`.
- **A model of counts**: `mean`, `sd`, `lower`, `upper` of the expected count, the prediction interval `pi_lower`, `pi_upper` of a new count (whole numbers, from its
  exact predictive distribution, so it covers at least `conf_level`), `prob_zero`, the probability that it is 0, and, with the option `keep_draws`, `mean_draws`.
  Options: `exposure` (a positive number per row or one for all; `undefined`: 1, so that the expected count is the rate), `conf_level` (that of the fit), `keep_draws` (false), `stop`.

For recurrent events see `predict/5`, for causal forests `bcf_effects/3`.
""".
-spec predict(model() | wrapper() | multiclass() | extended(), table(), options()) -> result([float()] | [[float()]] | results()).
predict({bartmachine_multiclass, _, _} = Model, X, Opts) -> multiclass_probabilities(Model, X, Opts, fun(Mean, _) -> Mean end);
predict({bartmachine_extended, _, _} = Model, X, Opts) -> extended_predict(Model, X, Opts);
predict({bartmachine_wrapper, _, _} = Model, X, Opts) ->
    case kind(Model) of
        causal -> causal_predict(Model, X, Opts);
        hurdle -> hurdle_predict(Model, X, Opts);
        count -> count_predict(Model, X, Opts);
        recurrent -> {error, {invalid, <<"a model of recurrent events needs the histories of the rows: use predict/5">>}};
        _ -> survival_predict(Model, X, Opts)
    end;
predict({bartmachine_bcf, _, _}, _, _) -> {error, {invalid, <<"the effects of a Bayesian causal forest are given by bcf_effects/3">>}};
predict(Model, X, Opts) ->
    guarded(fun() -> {ok, {Bin, _}} = at_rows(Model, {mean, summary_of(Opts)}, X, Opts, [summarize_posterior_via]), {ok, floats(Bin)} end).

%% How the posterior draws of a row become its prediction: BART_SUMMARIZE_VIA_...
summary_of(Opts) -> choice(summarize_posterior_via, maps:get(summarize_posterior_via, Opts, mean), [mean, median, mode]).

%% With verbose, R's warning about means of a model of the logarithm of the response that a few extreme draws rule, if the results have any
warn_unreliable_means(#{unreliable_means := Counts}, N, Opts) ->
    verbose(Opts) andalso warning(bartmachine_nif:unreliable_means_warning(round(lists:max(Counts)), N));
warn_unreliable_means(_, _, _) -> true.

-doc """
R's `predict()` of a model of recurrent events, at new subjects with their histories (as for `bart_machine_recurrent/4`): the person-time records (`record_subject`, the row of `X` from
1, `record_time`, the position in the grid from 1, ...), the intensity
and its cumulative sum per record, and the expected number of events per subject. Options: `conf_level` (0.95), `stop`.
""".
-spec predict(wrapper(), table(), [[number()]], [number()], options()) -> result(results()).
predict(W, X, EventTimes, EndTime, Opts) ->
    subjects_from_one(wrapper_call(W, fun(Training) ->
        {Columns, N, _} = table_for_columns(Training, X),
        {Offsets, Times, Ends} = histories(EventTimes, EndTime, N),
        {recurrent, Columns, N, Offsets, Times, Ends, number(conf_level, maps:get(conf_level, Opts, 0.95))}
    end, Opts, [conf_level])).

hurdle_predict(W, X, Opts) ->
    wrapper_call(W, fun(Training) ->
        {Columns, N, _} = table_for_columns(Training, X),
        Seed = case maps:get(seed, Opts, undefined) of undefined -> undefined; S -> int(seed, S) end,
        Keep = case maps:get(keep_draws, Opts, false) of B when is_boolean(B) -> B; _ -> invalid("keep_draws must be true or false") end,
        {hurdle, Columns, N, number(conf_level, maps:get(conf_level, Opts, 0.95)), Seed, Keep}
    end, Opts, [conf_level, seed, keep_draws]).

count_predict(W, X, Opts) ->
    wrapper_call(W, fun(Training) ->
        {Columns, N, _} = table_for_columns(Training, X),
        Exposure = case maps:get(exposure, Opts, undefined) of
                       undefined -> undefined;
                       One when is_number(One) -> doubles(exposure, lists:duplicate(N, One));
                       Each -> rows_of(exposure, Each, N)
                   end,
        Keep = case maps:get(keep_draws, Opts, false) of B when is_boolean(B) -> B; _ -> invalid("keep_draws must be true or false") end,
        ConfLevel = case Opts of
                        #{conf_level := Given} -> number(conf_level, Given);
                        _ -> {ok, #{conf_level := [Fitted]}} = summary_values(W), Fitted
                    end,
        {count, Columns, N, Exposure, ConfLevel, Keep}
    end, Opts, [conf_level, exposure, keep_draws]).

wrapper_call({bartmachine_wrapper, Ref, Threads} = W, What, Opts, More) ->
    guarded(fun() ->
        check_keys(Opts, [stop, verbose | More]),
        Call = case is_function(What) of
                   true -> {ok, #{columns := Training}} = wrapper_info(W), What(Training);
                   false -> What
               end,
        verbose(Opts) andalso
            case Call of
                {hazard_ratio, Columns1, N1, Columns0, N0, _, _} -> warn_new_data(Ref, Columns1, N1), warn_new_data(Ref, Columns0, N0);
                _ -> warn_new_data(Ref, element(2, Call), element(3, Call))
            end,
        case bartmachine_nif:wrapper_call(Ref, Call, Threads, caller_flag(), user_flag(Opts)) of
            {ok, Items} -> {ok, maps:from_list([{binary_to_atom(Name, utf8), result_value(Dims, Bin)} || {Name, Dims, Bin} <- Items])};
            Error -> Error
        end
    end);
wrapper_call(_, _, _, _) -> {error, {invalid, <<"this is not a model built on the fits">>}}.

%% a vector as a list, a matrix (column-major) as a list of rows
result_value([Rows, _], Bin) -> rows(Bin, Rows);
result_value(_, Bin) -> floats(Bin).

table_for_columns(Training, X) -> as_in_training(Training, table(X)).

%% ---- multiclass classification (bartMachine 2.3.0) -----------------------------------------------------------------------------------------

-doc #{equiv => predict_bart_machine_arr(Models, X, #{})}.
-spec predict_bart_machine_arr([model()], table()) -> result([float()]).
predict_bart_machine_arr(Models, X) -> predict_bart_machine_arr(Models, X, #{}).

-doc """
The average of the predictions of several models at every row of `X`, as R's `predict()` of a `bartMachineArr` (bit for bit): models of the same
data with different seeds, which must have the same columns and be all for regression or all for classification. It uses the threads of the first
model. Options: `stop`, `verbose`.
""".
-spec predict_bart_machine_arr([model()], table(), options()) -> result([float()]).
predict_bart_machine_arr(Models, X, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [stop, verbose]),
        is_list(Models) andalso Models =/= [] orelse invalid("there are no models to average"),
        lists:all(fun(M) -> is_tuple(M) andalso tuple_size(M) =:= 4 andalso element(1, M) =:= bartmachine_model end, Models)
            orelse invalid("this is not a list of models"),
        [{bartmachine_model, _, _, Threads} = First | _] = Models,
        {Columns, N, _} = table_for(First, X),
        verbose(Opts) andalso warn_new_data(element(2, First), Columns, N),
        case bartmachine_nif:average_prediction([element(2, M) || M <- Models], Columns, N, Threads, caller_flag(), user_flag(Opts)) of
            {ok, Bin} -> {ok, floats(Bin)};
            Error -> Error
        end
    end).

-doc #{equiv => predict_class(Model, X, #{})}.
-spec predict_class(model() | multiclass() | extended(), table()) -> result([term()]).
predict_class(Model, X) -> predict_class(Model, X, #{}).

-doc """
The class at every row of `X`: of a classification into two classes, also one of `bart_machine_extended/3`, the target class where its probability is more
than the option `prob_rule_class` (0.5); of a multiclass or an ordinal model the most probable one. Options: `prob_rule_class`, `stop`, `verbose`.
""".
-spec predict_class(model() | multiclass() | extended(), table(), options()) -> result([term()]).
predict_class({bartmachine_multiclass, _, _} = Model, X, Opts) ->
    guarded(fun() ->
        {ok, #{classes := Classes}} = multiclass_info(Model),
        {ok, Mean} = predict(Model, X, Opts),
        {ok, most_probable(Mean, Classes)}
    end);
predict_class({bartmachine_extended, _, _} = Model, X, Opts) -> extended_class(Model, X, Opts);
predict_class({bartmachine_model, _, Classes, _} = Model, X, Opts) ->
    guarded(fun() ->
        {ok, {Bin, _}} = at_rows(Model, mean, X, Opts, [prob_rule_class]),
        ProbRule = number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5)),
        case Classes of
            undefined -> invalid("the file of the model has no names of its classes: give them to set_classes/3");
            {Other, Target} -> {ok, [case P > ProbRule of true -> Target; false -> Other end || P <- floats(Bin)]}
        end
    end);
predict_class(_, _, _) -> {error, {invalid, <<"this is not a model with classes">>}}.

most_probable(Probabilities, Classes) -> [element(2, lists:max(lists:zip(Row, Classes))) || Row <- Probabilities].

-doc #{equiv => bart_predict_for_test_data(Model, NewData, NewY, #{})}.
-spec bart_predict_for_test_data(model() | multiclass() | extended(), table(), response()) -> result(map()).
bart_predict_for_test_data(Model, NewData, NewY) -> bart_predict_for_test_data(Model, NewData, NewY, #{}).

-doc """
R's `bart_predict_for_test_data()`: the predictions at the rows of `NewData`, whose responses are `NewY`, and their errors.

- Regression: `#{y_hat, e, l1, l2, rmse, pseudo_rsq}`, the predictions, `NewY` less them, and the errors of `regression_errors/2`.
- Classification: `#{y_hat, p_hat, counts, misclassified, brier, log_loss}`, the predicted classes, the probabilities of the target class, and the errors of
  `classification_errors/3`; the target class is predicted where its probability is above the option `prob_rule_class` (0.5).
- Of a multiclass model likewise, with `p_hat` a list per row and the errors of `multiclass_errors/3`.
- Of a model of a `quantile` of `bart_machine_extended/3`: `#{y_hat, e, check_loss, pseudo_r1, share_below}`, the predicted quantiles, `NewY` less them, the mean check loss, 1 minus
  its ratio to that of the sample quantile of `NewY`, and the share of the responses at most their predictions. The errors of its other models are those of
  `summary_values/2` with `new_data` and `new_y`.

Options: `prob_rule_class` (two classes), `summarize_posterior_via` (regression, as for `predict/3`; the errors are those of these predictions), `stop`, `verbose`.
""".
-spec bart_predict_for_test_data(model() | multiclass() | extended(), table(), response(), options()) -> result(map()).
bart_predict_for_test_data({bartmachine_multiclass, _, _} = Model, NewData, NewY, Opts) ->
    guarded(fun() ->
        {ok, #{classes := Classes}} = multiclass_info(Model),
        known_classes(NewY, Classes),
        {ok, Mean} = predict(Model, NewData, Opts),
        length(Mean) =:= length(NewY) orelse invalid("new_y must have an element per row of the data"),
        {ok, Errors} = multiclass_errors(Model, NewY, Mean),
        {ok, Errors#{y_hat => most_probable(Mean, Classes), p_hat => Mean}}
    end);
bart_predict_for_test_data({bartmachine_model, _, Classes, _} = Model, NewData, NewY, Opts) ->
    guarded(fun() ->
        ProbRule = number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5)),
        {ok, #{classification := Classification}} = info(Model),
        Classification andalso Classes =:= undefined
            andalso invalid("the file of the model has no names of its classes: give them to set_classes/3"),
        Classification andalso known_classes(NewY, [text(C) || C <- tuple_to_list(Classes)]),
        {ok, Mean} = predict(Model, NewData, case Classification of true -> maps:remove(prob_rule_class, Opts); false -> Opts end),
        is_list(NewY) andalso length(Mean) =:= length(NewY) orelse invalid("new_y must have an element per row of the data"),
        case Classification of
            false ->
                {ok, Errors} = regression_errors(NewY, Mean),
                {ok, Errors#{y_hat => Mean, e => [Y - P || {Y, P} <- lists:zip(NewY, Mean)]}};
            true ->
                {Other, Target} = Classes,
                Name = text(Target),
                {ok, Errors} = classification_errors([case text(Y) of Name -> 1; _ -> 0 end || Y <- NewY], Mean, ProbRule),
                {ok, Errors#{y_hat => [case P > ProbRule of true -> Target; false -> Other end || P <- Mean], p_hat => Mean}}
        end
    end);
bart_predict_for_test_data({bartmachine_extended, _, _} = Model, NewData, NewY, Opts) ->
    guarded(fun() ->
        {ok, #{quantile := Quantile}} = extended_info(Model),
        Quantile =:= undefined
            andalso invalid("bart_predict_for_test_data is for quantile models here: summary_values/2 with new_data and new_y has the errors of the others"),
        case predict(Model, NewData, maps:remove(keep_draws, Opts)) of
            {ok, #{y_hat := Mean}} ->
                is_list(NewY) andalso length(Mean) =:= length(NewY) orelse invalid("new_y must have an element per row of the data"),
                case bartmachine_nif:errors(doubles(new_y, NewY), doubles(prediction, Mean), {quantile, Quantile}) of
                    {ok, [CheckLoss, PseudoR1, ShareBelow]} ->
                        {ok, #{y_hat => Mean, e => [Y - P || {Y, P} <- lists:zip(NewY, Mean)], check_loss => CheckLoss, pseudo_r1 => PseudoR1, share_below => ShareBelow}};
                    Error -> Error
                end;
            Error -> Error
        end
    end);
bart_predict_for_test_data(_, _, _, _) -> {error, {invalid, <<"this is not a model of bart_machine/3">>}}.

known_classes(NewY, Classes) ->
    is_list(NewY) andalso lists:all(fun(V) -> (is_binary(V) orelse is_atom(V)) andalso not ?MISSING(V) end, NewY)
        orelse invalid("new_y must be classes, binaries or atoms without missing values"),
    case lists:usort([text(V) || V <- NewY]) -- Classes of
        [] -> ok;
        Others -> invalid(["new_y has levels the model was not trained on: ", lists:join(", ", Others), ". Drop those rows."])
    end.

-doc #{equiv => bart_machine_get_posterior(Model, X, #{})}.
-spec bart_machine_get_posterior(model() | multiclass(), table()) -> result([[float()]] | [[[float()]]]).
bart_machine_get_posterior(Model, X) -> bart_machine_get_posterior(Model, X, #{}).

-doc """
All posterior draws of the mean response or the probability: for every row of `X` the list of its draws. Of a multiclass model every draw is a list of a
probability per class, in the order of its `classes`. Options: `stop`, `verbose`.
""".
-spec bart_machine_get_posterior(model() | multiclass(), table(), options()) -> result([[float()]] | [[[float()]]]).
bart_machine_get_posterior({bartmachine_multiclass, _, _} = Model, X, Opts) -> multiclass_probabilities(Model, X, Opts, fun(_, Draws) -> Draws end);
bart_machine_get_posterior(Model, X, Opts) ->
    guarded(fun() -> {ok, {Bin, N}} = at_rows(Model, posterior, X, Opts, []), {ok, rows(Bin, N)} end).

-doc #{equiv => calc_credible_intervals(Model, X, #{})}.
-spec calc_credible_intervals(model() | multiclass(), table()) -> result([{float(), float()}] | [[{float(), float()}]]).
calc_credible_intervals(Model, X) -> calc_credible_intervals(Model, X, #{}).

-doc """
For every row of `X`, an interval `{Lower, Upper}` that holds the mean response, or the probability, with the posterior probability `conf_level` (0.95). Of a
multiclass model a list per row of such an interval per class. Options: `conf_level`, `stop`, `verbose`.
""".
-spec calc_credible_intervals(model() | multiclass(), table(), options()) -> result([{float(), float()}] | [[{float(), float()}]]).
calc_credible_intervals({bartmachine_multiclass, _, _} = Model, X, Opts) -> multiclass_intervals(Model, X, Opts);
calc_credible_intervals(Model, X, Opts) ->
    guarded(fun() ->
        {ok, {Bin, N}} = at_rows(Model, {credible, number(conf_level, maps:get(conf_level, Opts, 0.95))}, X, Opts, [conf_level]),
        {ok, intervals(Bin, N)}
    end).

-doc #{equiv => calc_prediction_intervals(Model, X, #{})}.
-spec calc_prediction_intervals(model(), table()) -> result([{float(), float()}]).
calc_prediction_intervals(Model, X) -> calc_prediction_intervals(Model, X, #{}).

-doc """
For every row of `X`, an interval that holds a new response with probability `conf_level` (0.95), for regression: the exact quantiles of the posterior
predictive distribution or, with the option `num_draws_per_row`, those of so many simulated responses per row.
""".
-spec calc_prediction_intervals(model(), table(), options()) -> result([{float(), float()}]).
calc_prediction_intervals(Model, X, Opts) ->
    guarded(fun() ->
        What = {prediction, number(conf_level, maps:get(conf_level, Opts, 0.95)), int(num_draws_per_row, maps:get(num_draws_per_row, Opts, 0))},
        {ok, {Bin, N}} = at_rows(Model, What, X, Opts, [conf_level, num_draws_per_row]),
        {ok, intervals(Bin, N)}
    end).

-doc #{equiv => pd_plot(Model, X, J, Values, #{})}.
-spec pd_plot(model() | multiclass(), table(), name() | pos_integer(), [number()]) -> result(map()).
pd_plot(Model, X, J, Values) -> pd_plot(Model, X, J, Values, #{}).

-doc """
R's `pd_plot()`, partial dependence: the average over the rows of `X`, such as the training data, of the prediction when the feature `J`, one of
`feature_names/1` or its number, from 1, has each of `Values` (R's `levs` are quantiles of the feature).

Returns `#{values, averages, figure}`: `averages` has for every value the list of the posterior draws; for classification they are on the probit scale. Of a
multiclass model they are the class probabilities: a list of `{Class, Averages}` in the order of `classes`, with such a list of lists for each. `figure` is R's
plot of them with a credible band, with a panel per class of a multiclass model, for `figure_png/2`.

Of a model of `bart_machine_ordinal/4`, `J` is one of the features of its `extended_trees/1` or a linear covariate, `averages` are the probabilities of the levels, a list of
`{Level, Averages}` from the lowest, and `latent` has the averages of the latent mean, whose larger values mean higher levels.

Options: `conf_level` (0.95), the probability of the band; `plot` (`true`; `false` leaves the figure out); `stop`, `verbose`.
""".
-spec pd_plot(model() | multiclass() | extended(), table(), name() | pos_integer(), [number()], options()) -> result(map()).
pd_plot({bartmachine_extended, _, _} = Model, X, J, Values, Opts) -> ordinal_pd_plot(Model, X, J, Values, Opts);
pd_plot(Model, X, J, Values, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [conf_level, plot, stop, verbose]),
        Plot = flag(plot, Opts, true),
        Level = #{conf_level => number(conf_level, maps:get(conf_level, Opts, 0.95))},
        {ok, #{features := Features} = Info} = case Model of {bartmachine_multiclass, _, _} -> multiclass_info(Model); _ -> info(Model) end,
        Index = feature_index(J, Features),
        {ok, Averages} = averages_of(Model, X, Index, Values, maps:without([conf_level, plot], Opts)),
        Made = #{values => Values, averages => Averages},
        case Plot of
            false -> {ok, Made};
            true ->
                More = case Info of #{classification := Is} -> Level#{classification => Is}; _ -> Level end,
                {ok, Figure} = partial_dependence_figure(Values, Averages, lists:nth(Index + 1, Features), More),
                {ok, Made#{figure => Figure}}
        end
    end).

averages_of({bartmachine_multiclass, _, _} = Model, X, Index, Values, Opts) ->
    guarded(fun() ->
        {ok, #{classes := Classes}} = multiclass_info(Model),
        is_list(Values) andalso Values =/= [] orelse invalid("there are no values"),
        multiclass_call(Model, X, Opts, [], fun(Columns, N) -> {partial_dependence, Columns, N, Index, doubles(values, Values)} end,
                        fun(Bin, _, S, _) ->
                            V = length(Values),
                            [{Class, transpose(chunks(Draws, V))} || {Class, Draws} <- lists:zip(Classes, chunks(floats(Bin), V * S))]
                        end)
    end);
averages_of(Model, X, Index, Values, Opts) ->
    guarded(fun() ->
        is_list(Values) andalso Values =/= [] orelse invalid("there are no values"),
        {ok, {Bin, _}} = at_rows(Model, {partial_dependence, Index, doubles(values, Values)}, X, Opts, []),
        {ok, rows(Bin, length(Values))}
    end).

%% the place of a feature, given by its name or its number from 1, as the engine counts them, from 0
feature_index(J, Features) when is_integer(J) ->
    J >= 1 andalso J =< length(Features) orelse invalid(io_lib:format("the model has no feature ~b", [J])),
    J - 1;
feature_index(J, Features) ->
    Name = text(J),
    case index_of(Name, Features) of
        undefined -> invalid(["the model has no feature \"", Name, "\""]);
        I -> I
    end.

-doc """
What a model is: a map with `classification`, `num_trees`, `num_samples` (the posterior draws), `features` (the names of what the trees split
on), `columns` (those of the training data, each with the levels of a factor, which are `[]` for numbers), and `num_iterations`, `num_chains` and
`num_burn_in` of the sampler's record. A model has that record only in the node that built it: for one from a file `num_iterations` is 0.
""".
-spec info(model()) -> result(map()).
info({bartmachine_model, Ref, _, _}) -> guarded(fun() -> {ok, bartmachine_nif:info(Ref)} end);
info(_) -> {error, {invalid, <<"this is not a model">>}}.

-doc #{equiv => summary(Model, #{})}.
-spec summary(model() | wrapper() | multiclass() | extended() | bcf()) -> result(binary()).
summary(Model) -> summary(Model, #{}).

-doc """
R's `summary()` (and `print()`) of the model: the text of R's `summary.bartMachine`, line for line. A classification model names its classes in the
confusion matrix. Options: `classes`, `{Other, Target}` as `classes/1` gives them (the target is R's level coded 1; by default the model's, else
`"1"` and `"0"`), and `prob_rule_class`, the cut-off of the confusion matrix (0.5). A loaded model, as in R, has no in-sample
statistics.

A model built on the fits gives the text of R's `print()` of it (`summary_values/1` gives the numbers), and a multiclass model that of R's
`summary()`: the method, the order of the classes or the reference class and the mean covariance of the utilities, the size of the training data, the
build and the in-sample confusion matrix. These take no options but those of the test data.

With `new_data`, rows that the model was not fitted to (this is not checked), and `new_y`, their responses as for `bart_predict_for_test_data/3`, the text has the held-out
errors, as R's `summary(new_data = , new_y = )`: the RMSE and the coverage of the 95% prediction intervals, on the scale of the response also for a model of its logarithm;
for classes and levels the share misclassified and the Brier score. Not for a censored response, causal forests and the models built on the fits. `stop` ends the predictions.
With `verbose` R's warning says if a few extreme draws rule some of the means of a model of the logarithm of the response, and so the RMSE.
""".
-spec summary(model() | wrapper() | multiclass() | extended() | bcf(), options()) -> result(binary()).
summary({bartmachine_model, Ref, Classes, _} = Model, Opts) when is_map(Opts) ->
    guarded(fun() ->
        check_keys(Opts, [classes, prob_rule_class | ?HELD_OUT]),
        Text = fun(V) when is_binary(V) -> V;
                  (V) when is_atom(V) -> atom_to_binary(V);
                  (V) when is_integer(V) -> integer_to_binary(V);
                  (V) when is_list(V) -> unicode:characters_to_binary(V);
                  (_) -> invalid("a class is a binary, an atom, an integer or a string")
               end,
        {Label1, Label0} = case maps:get(classes, Opts, Classes) of
                               undefined -> {undefined, undefined};
                               {Other, Target} -> {Text(Target), Text(Other)};
                               _ -> invalid("classes must be {Other, Target} or undefined")
                           end,
        ProbRule = number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5)),
        with_held_out(Model, Opts, bartmachine_nif:summary(Ref, Label1, Label0, float(ProbRule)))
    end);
summary({bartmachine_wrapper, Ref, Threads}, Opts) when is_map(Opts) ->
    guarded(fun() -> check_keys(Opts, []), bartmachine_nif:wrapper_call(Ref, summary_text, Threads, caller_flag(), undefined) end);
summary({bartmachine_multiclass, Ref, Threads} = Model, Opts) when is_map(Opts) ->
    guarded(fun() ->
        check_keys(Opts, ?HELD_OUT),
        with_held_out(Model, Opts, bartmachine_nif:multiclass_call(Ref, summary, Threads, caller_flag(), undefined))
    end);
summary({bartmachine_extended, Ref, Threads} = Model, Opts) when is_map(Opts) ->
    guarded(fun() ->
        check_keys(Opts, [verbose | ?HELD_OUT]),
        with_held_out(Model, Opts, bartmachine_nif:extended_call(Ref, summary, Threads, caller_flag(), undefined))
    end);
summary({bartmachine_bcf, Ref, Threads}, Opts) when is_map(Opts) ->
    guarded(fun() -> check_keys(Opts, []), bartmachine_nif:bcf_call(Ref, summary_text, Threads, caller_flag(), undefined) end);
summary(_, _) -> {error, {invalid, <<"this is not a model">>}}.

with_held_out(Model, Opts, {ok, Text}) ->
    case held_out(Model, Opts, Text) of
        undefined -> {ok, Text};
        {_, With} -> {ok, With}
    end;
with_held_out(_, _, Error) -> Error.

%% the held-out errors as the engine's items, and the text of the summary with them; undefined without test data
held_out(Model, Opts, Text) ->
    case {maps:get(new_data, Opts, undefined), maps:get(new_y, Opts, undefined)} of
        {undefined, undefined} -> undefined;
        {NewData, NewY} when NewData =:= undefined; NewY =:= undefined -> invalid("The held-out error needs both new_data and new_y.");
        {NewData, NewY} ->
            is_list(NewY) orelse invalid("new_y must have an element per row of the data"),
            {Ref, Threads, Classes} = held_out_model(Model),
            Y = case Classes of
                    undefined -> NewY;
                    _ -> known_classes(NewY, Classes), [index_of(text(V), Classes) || V <- NewY]
                end,
            {Columns, N, _} = case Model of
                                  {bartmachine_model, _, _, _} -> table_for(Model, NewData);
                                  {bartmachine_multiclass, _, _} ->
                                      {ok, #{columns := Training}} = multiclass_info(Model),
                                      table_for_columns(Training, NewData);
                                  _ -> extended_table(Model, NewData)
                              end,
            ProbRule = number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5)),
            case bartmachine_nif:held_out(Ref, Columns, N, doubles(new_y, Y), ProbRule, Threads, caller_flag(), user_flag(Opts), Text) of
                {ok, {Items, _} = Errors} ->
                    warn_unreliable_means(results_of(Items), N, Opts),
                    Errors;
                Error -> throw_error(Error)
            end
    end.

%% with the classes in the order of their codes; undefined: a regression
held_out_model({bartmachine_model, Ref, Classes, Threads} = Model) ->
    {ok, #{classification := Classification}} = info(Model),
    Classification andalso Classes =:= undefined
        andalso invalid("the model has no names of classes; give those of a classification model from a file to set_classes/3"),
    {Ref, Threads, case Classification of true -> [text(C) || C <- tuple_to_list(Classes)]; false -> undefined end};
held_out_model({bartmachine_multiclass, Ref, Threads} = Model) ->
    {ok, #{classes := Classes}} = multiclass_info(Model),
    {Ref, Threads, Classes};
held_out_model({bartmachine_extended, Ref, Threads} = Model) ->
    {ok, #{labels := Labels, classification := Classification}} = extended_info(Model),
    {Ref, Threads, case {Classification, Labels} of {true, _} -> lists:reverse(Labels); {_, []} -> undefined; _ -> Labels end}.

-doc "Prints R's `summary()` of the model (`summary/1`), or the results of a check of a model, such as `check_calibration/3`, as R's `print()` does; of a build in the background, how far it is.".
-spec print(model() | wrapper() | multiclass() | extended() | bcf() | build() | #{check := check(), text := binary(), _ => _}) -> ok | {error, term()}.
print({bartmachine_build, Ref, _}) ->
    case bartmachine_nif:build_progress(Ref, true, true, caller_flag()) of
        {ok, {_, Text}} -> io:format("~ts", [Text]);
        Error -> Error
    end;
print(#{check := {bartmachine_check, _, _}, text := Text}) -> io:put_chars(Text);
print(Model) ->
    case summary(Model, #{}) of
        {ok, Text} -> io:format("~ts", [Text]);
        Error -> Error
    end.

-doc "The number of rows of the training data; 0 for a loaded model, whose file does not keep it.".
-spec num_rows(model()) -> result(non_neg_integer()).
num_rows(Model) -> maybe_info(Model, num_rows).

-doc "The names of the features, which the trees split on: the columns of numbers, an indicator per level of each factor, and those of missing values.".
-spec feature_names(model()) -> result([binary()]).
feature_names(Model) -> maybe_info(Model, features).

-doc "The columns that new data must have: `{Name, Levels}`, with `[]` for a column of numbers.".
-spec training_columns(model()) -> result([{binary(), [binary()]}]).
training_columns(Model) -> maybe_info(Model, columns).

maybe_info(Model, Key) ->
    case info(Model) of
        {ok, Info} -> {ok, maps:get(Key, Info)};
        Error -> Error
    end.

-doc """
The two classes of a classification model, `{Other, Target}`; the model predicts the probability of `Target`. Those of a
model from a file are the binaries that it holds. `undefined` for regression, and for a model from a file without names until `set_classes/3`.
""".
-spec classes(model()) -> undefined | {term(), term()}.
classes({bartmachine_model, _, Classes, _}) -> Classes.

-doc """
Names the two classes of a classification model that came from a file without their names (of bartMachine 2.2, or of version 1 or 2). The model predicts the
probability of `Target`. The names of a model that has some must be the same in the same order, else it is an error; the result then has them as they are
given, such as atoms.
""".
-spec set_classes(model(), term(), term()) -> result(model()).
set_classes({bartmachine_model, Ref, _, Threads} = Model, Other, Target) ->
    guarded(fun() ->
        case info(Model) of
            {ok, #{classification := false}} -> invalid("a regression model has no classes");
            {ok, #{labels := []}} ->  % other processes may use this model, so the names are for a copy
                {ok, Bin} = bartmachine_nif:serialize(Ref),
                {ok, Copy} = bartmachine_nif:deserialize(Bin),
                give_classes(Copy, {Other, Target}),
                {ok, {bartmachine_model, Copy, {Other, Target}, Threads}};
            {ok, _} ->
                give_classes(Ref, {Other, Target}),
                {ok, {bartmachine_model, Ref, {Other, Target}, Threads}};
            Error -> Error
        end
    end).

-doc "Sets how many threads predictions use: at first those of the options, or all for a model from a file. The results do not depend on it.".
-spec set_num_threads(model(), pos_integer()) -> model().
set_num_threads({bartmachine_model, Ref, Classes, _}, Threads) when is_integer(Threads), Threads > 0 ->
    {bartmachine_model, Ref, Classes, Threads}.

-doc "The posterior draws of sigma^2, the variance of the errors (regression).".
-spec get_sigsqs(model()) -> result([float()]).
get_sigsqs(Model) -> in_model(Model, sigsqs, fun(Bin, _) -> floats(Bin) end).

-doc #{equiv => get_var_counts_over_chain(Model, #{})}.
-spec get_var_counts_over_chain(model()) -> result([[integer()]]).
get_var_counts_over_chain(Model) -> get_var_counts_over_chain(Model, #{}).

-doc """
How often the trees split on each feature: for every draw the list of the counts of the features. With the option `type => trees`, how many
trees split on it (R's `get_var_counts_over_chain(type = "trees")`); `splits` is the default.
""".
-spec get_var_counts_over_chain(model(), options()) -> result([[integer()]]).
get_var_counts_over_chain(Model, Opts) ->
    counted(Model, split_counts, Opts, fun(Bin, #{num_samples := Draws}) -> transpose(chunks(ints(Bin), Draws)) end).

-doc #{equiv => get_var_props_over_chain(Model, #{})}.
-spec get_var_props_over_chain(model()) -> result([{binary(), number_or_missing()}]).
get_var_props_over_chain(Model) -> get_var_props_over_chain(Model, #{}).

-doc """
The share of every feature among the splits of all draws, as `{Name, Share}`. With the option `type => trees`, among the uses by trees (R's
`get_var_props_over_chain()`). The shares are `nan`, as in R, if no tree has a split.
""".
-spec get_var_props_over_chain(model(), options()) -> result([{binary(), number_or_missing()}]).
get_var_props_over_chain(Model, Opts) ->
    counted(Model, inclusion_shares, Opts, fun(Bin, #{features := Features}) -> lists:zip(Features, floats(Bin)) end).

counted(Model, What, Opts, Decode) ->
    guarded(fun() -> check_keys(Opts, [type]), in_model(Model, {What, by_trees(Opts)}, Decode) end).

%% R's argument type: whether to count the trees that use a feature and not the splits on it
by_trees(Opts) ->
    case maps:get(type, Opts, splits) of
        splits -> false;
        trees -> true;
        _ -> invalid("type must be splits or trees")
    end.

-doc """
The posterior means of the probabilities with which the sparse prior (the option `sparse`) proposes each feature for a split (R's
`fit$split_probs`), as `{Name, Probability}`. An error for a model without that prior and for one from a file, which does not hold them.
""".
-spec split_probabilities(model()) -> result([{binary(), float()}]).
split_probabilities(Model) ->
    in_model(Model, split_probabilities, fun(Bin, #{features := Features}) -> lists:zip(Features, floats(Bin)) end).

-doc """
The draws of the concentration of the Dirichlet distribution of `split_probabilities/1` (R's `fit$split_concentrations`) after every iteration, the
burn-in included: a list per chain, whose first element is the start. It fails for the same models.
""".
-spec split_concentrations(model()) -> result([[float()]]).
split_concentrations(Model) ->
    in_model(Model, split_concentrations, fun(Bin, #{num_iterations := T}) -> chunks(floats(Bin), T + 1) end).

-doc "How many trees split on one feature below a split on another: a list of rows. Only elements (i, j) with i <= j are counted; the others are 0.".
-spec interaction_counts(model()) -> result([[integer()]]).
interaction_counts(Model) ->
    in_model(Model, interaction_counts, fun(Bin, #{features := Features}) -> transpose(chunks(ints(Bin), length(Features))) end).

-doc """
Whether the chains have converged, judged by the draws of sigma^2 or, for classification, of the number of leaves: `#{rhat, ess_bulk, ess_tail}`. The
split R-hat is near 1 when the chains agree. That of sigma^2 is often large, and no reason by itself for a longer burn-in, which can predict better or worse; `summary/1` has that of f(x).
""".
-spec convergence(model()) -> result(#{rhat := number_or_missing(), ess_bulk := number_or_missing(), ess_tail := number_or_missing()}).
convergence(Model) ->
    in_model(Model, convergence, fun(Bin, _) -> [RHat, Bulk, Tail] = floats(Bin), #{rhat => RHat, ess_bulk => Bulk, ess_tail => Tail} end).

-doc "`#{depths, num_nodes}`: the depth of the deepest leaf and the number of nodes of every tree, for every draw a list with a number per tree.".
-spec tree_shapes(model()) -> result(#{depths := [[integer()]], num_nodes := [[integer()]]}).
tree_shapes(Model) ->
    in_model(Model, tree_shapes, fun({Depths, Nodes}, #{num_samples := Draws}) ->
        #{depths => transpose(chunks(ints(Depths), Draws)), num_nodes => transpose(chunks(ints(Nodes), Draws))}
    end).

-doc "sigma^2 after every iteration, the burn-in included (regression): a list per chain, whose first element is the start. Not for a model from a file.".
-spec sigsq_record(model()) -> result([[float()]]).
sigsq_record(Model) -> in_model(Model, sigsq_record, fun(Bin, #{num_iterations := T}) -> chunks(floats(Bin), T + 1) end).

-doc "The share of the trees whose proposal was accepted in every iteration: a list per chain. Not for a model from a file.".
-spec acceptance_record(model()) -> result([[float()]]).
acceptance_record(Model) -> in_model(Model, acceptance_record, fun(Bin, #{num_iterations := T}) -> chunks(floats(Bin), T + 1) end).

in_model({bartmachine_model, Ref, _, _} = Model, What, Decode) ->
    guarded(fun() ->
        {ok, Info} = info(Model),
        case bartmachine_nif:data(Ref, What) of
            {ok, Data} -> {ok, Decode(Data, Info)};
            Error -> Error
        end
    end);
in_model(_, _, _) -> {error, {invalid, <<"this is not a model">>}}.

%% ---- files ----------------------------------------------------------------------------------------------------------------------------

-doc """
The model as the bytes of a file that bartMachine's packages for all languages read. It has the names of the two classes of a
classification model, as texts (`true` comes back as `<<"true">>`), but not the training data.
""".
-spec to_binary(model() | wrapper() | multiclass() | extended() | bcf()) -> result(binary()).
to_binary({bartmachine_model, Ref, _, _}) -> guarded(fun() -> bartmachine_nif:serialize(Ref) end);
to_binary({bartmachine_wrapper, Ref, _}) -> guarded(fun() -> bartmachine_nif:wrapper_serialize(Ref) end);
to_binary({bartmachine_multiclass, Ref, _}) -> guarded(fun() -> bartmachine_nif:multiclass_serialize(Ref) end);
to_binary({bartmachine_extended, Ref, _}) -> guarded(fun() -> bartmachine_nif:extended_serialize(Ref) end);
to_binary({bartmachine_bcf, Ref, _}) -> guarded(fun() -> bartmachine_nif:bcf_serialize(Ref) end);
to_binary(_) -> {error, {invalid, <<"this is not a model">>}}.

-doc """
The bytes of version `Version` of the model file: 1 (the layout of bartMachine 2.2, for programs that read only that) or 2 (the compact trees), which hold no
names of classes (give them to `set_classes/3` after reading), 3 (a classification with them), or 0, what `to_binary/1` gives: the version that holds all of the
model. `from_binary/1` reads all of them. For regression and classification models.
""".
-spec to_binary(model(), 0 | 1 | 2 | 3) -> result(binary()).
to_binary({bartmachine_model, Ref, _, _}, Version) -> guarded(fun() -> bartmachine_nif:serialize_version(Ref, int(version, Version)) end);
to_binary(_, _) -> {error, {invalid, <<"this is not a regression or classification model">>}}.

-doc "Writes version `Version` of the model file; see `to_binary/2`.".
-spec bart_machine_save(model(), file:name_all(), 0 | 1 | 2 | 3) -> ok | {error, reason() | file:posix()}.
bart_machine_save(Model, Path, Version) ->
    case to_binary(Model, Version) of
        {ok, Bin} -> file:write_file(Path, Bin);
        Error -> Error
    end.

-doc "R's `bart_machine_save()`: writes a model of any kind to a file; see `to_binary/1`.".
-spec bart_machine_save(model() | wrapper() | multiclass() | extended() | bcf(), file:name_all()) -> ok | {error, reason() | file:posix()}.
bart_machine_save(Model, Path) ->
    case to_binary(Model) of
        {ok, Bin} -> file:write_file(Path, Bin);
        Error -> Error
    end.

%% ---- many models ----------------------------------------------------------------------------------------------------------------------

-doc """
Cross-validation as R's `k_fold_cv()`, at every point of a grid. The option `grid` is a map with values to try for some of `k`, `q`, `nu`, `alpha` and `num_trees`,
such as `#{k => [2, 3, 5], num_trees => [50, 200]}`; every combination is a model. A list of maps is a list of the points themselves, such as
`[#{nu => 3, q => 0.9}, #{nu => 10, q => 0.75}]`, for settings that go together. `k_folds` (5) is the number of folds of random rows, the same for the
same seed; or give `folds_vec`, the fold of every row: 1, 2, .... As in R, a fold's model of a regression has one chain unless `num_chains` is given.

Returns a map with `predictions` (for every point of the grid the list of the out-of-fold predictions at the rows; for classification, probabilities of
the target), `points` (as maps), `folds` (the fold of every row) and the errors, a list with one per point:

- regression: `l1`, `l2`, `rmse` and `pseudo_rsq`; with the option `quantile` instead `check_loss`, `pseudo_r1` and `share_below`, as `bart_predict_for_test_data/4`;
- classification: `confusion_matrix` (three rows: the actual classes in rows, the predicted ones in columns, in the order of `classes`, the target
  first, and the shares of errors in the margins), `misclassification_error` (rounded to 3 decimals as in R), `brier_score` and `log_loss`; a row is
  predicted to be of the target class when its probability is above the option `prob_rule_class` (0.5);
- regression with the `loss_function` `log_density`: also `log_density`, the mean log predictive density of the responses on the scale of `Y` (larger is better), and
  `pointwise_log_density`, that of every response, for every point a list with one per row;
- `oos_error`, the one to compare: the check loss or what the option `loss_function` names, for classification `brier` (the default), `log` or
  `misclassification`, for regression `rmse` (the default) or `log_density`, minus that density, which judges the whole predictive distribution, not only its mean (the
  models of the folds then have other seeds, as in R); and `best`, the number of the point with the smallest, from 1 (`undefined` if no error is defined).

With `heteroskedastic => true` the models of a regression have a noise whose standard deviation depends on the predictors, by a forest of `num_variance_trees` (50) trees with the prior
`variance_prior_sd` (1.5), as those of `bart_machine_extended/3`; `nu` and `q` have no effect on them.

For a regression the option `summarize_posterior_via` says what the prediction of a row is of its posterior draws, as for `predict/3`: `mean` (the default), `median` or `mode`. The errors are those of these
predictions. With `verbose => true`, R's warning if a few extreme draws rule some of the means of models of the logarithm of the response.

`bart_machine_cv/3` also builds the model with the best setting.

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, this is R's `k_fold_cv()` of an ordered factor. `predictions` are then, by point, a list per row of the probabilities of the levels, and
`class` the number of the most probable one, from 1; the errors are `confusion_matrix`, `misclassification_error`, `ranked_probability_score`, `brier_score` and `log_loss`. The default
`loss_function` is `rps`, the ranked probability score, and a grid cannot have `nu` and `q`. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.
""".
-spec k_fold_cv(table(), response(), options()) -> result(map()).
k_fold_cv(X, Y, #{levels := Levels} = Opts) ->
    case maps:get(summarize_posterior_via, Opts, mean) of
        mean -> ordinal_k_fold_cv(X, Y, Levels, maps:remove(summarize_posterior_via, Opts));
        _ -> {error, {invalid, <<"summarize_posterior_via is for regression: the predictions of this model are the posterior means of class probabilities">>}}
    end;
k_fold_cv(X, Y, Opts) ->
    guarded(fun() ->
        {{_, N, _}, {_, _, Classes}, _} = Problem = problem(X, Y, Opts, [target, grid, k_folds, folds_vec, loss_function, prob_rule_class, heteroskedastic, num_variance_trees, variance_prior_sd,
                                                                               summarize_posterior_via]),
        Heteroskedastic = flag(heteroskedastic, Opts, false),
        OfNoise = Heteroskedastic orelse is_map_key(variance_prior_sd, Opts),  % the engine refuses the prior without heteroskedastic models
        OfNoise andalso Classes =/= undefined andalso invalid("heteroskedastic is for regression: the response must be numbers"),
        Grid = maps:get(grid, Opts, #{}),
        Settings = [k, q, nu, alpha, num_trees],
        Points = points_of(Grid, Settings),
        Of = fun(Key) -> case hd(Points) of #{Key := _} -> [maps:get(Key, P) || P <- Points]; _ -> [] end end,
        Folds = folds_given(Opts, N),
        What = {cross_validate, length(Points), doubles(k, Of(k)), doubles(q, Of(q)), doubles(nu, Of(nu)), doubles(alpha, Of(alpha)),
                int32s(num_trees, Of(num_trees)), Folds, choice(loss_function, maps:get(loss_function, Opts, brier), ?LOSSES), number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5)),
                summary_of(Opts)},
        case study(case OfNoise of true -> erlang:append_element(What, noise_options(Heteroskedastic, Opts)); false -> What end, Problem, Opts) of
            {ok, Items} ->
                R = results_of(Items),
                warn_unreliable_means(R, N, Opts),
                Densities = case R of
                                #{log_density := Density, pointwise_log_density := Pointwise} ->
                                    #{log_density => Density, pointwise_log_density => transpose(Pointwise)};
                                _ -> #{}
                            end,
                Errors = case Classes of
                             undefined when is_map_key(check_loss, R) ->
                                 #{check_loss => maps:get(check_loss, R), pseudo_r1 => maps:get('PseudoR1', R), share_below => maps:get(share_below, R)};
                             undefined ->
                                 #{l1 => maps:get('L1_err', R), l2 => maps:get('L2_err', R), rmse => maps:get(rmse, R), pseudo_rsq => maps:get('PseudoRsq', R)};
                             {Other, Target} ->
                                 %% the matrices of the points are side by side
                                 Matrices = [transpose(M) || M <- chunks(transpose(maps:get(confusion_matrix, R)), 3)],
                                 (maps:with([misclassification_error, brier_score, log_loss], R))#{confusion_matrix => Matrices, classes => [Target, Other]}
                         end,
                Best = case maps:get(best, R) of [B] when is_number(B) -> round(B) + 1; _ -> undefined end,  % the engine numbers the points from 0
                {ok, (maps:merge(Errors, Densities))#{predictions => transpose(maps:get(y_hat, R)), points => Points, folds => whole(maps:get(folds, R)),
                             oos_error => maps:get(oos_error, R), best => Best}};
            Error -> Error
        end
    end).

%% The forest of the variance as the NIF takes it: undefined for the engine's defaults
noise_options(Heteroskedastic, Opts) ->
    {Heteroskedastic, case Opts of #{num_variance_trees := Trees} -> int(num_variance_trees, Trees); _ -> undefined end,
     case Opts of #{variance_prior_sd := Sd} -> number(variance_prior_sd, Sd); _ -> undefined end}.

%% The points of a grid of these settings
points_of(Grid, Settings) ->
    case Grid of
        [First | _] when is_map(First) ->
            %% the points themselves, for settings that go together, such as R's pairs of nu and q
            lists:all(fun(P) -> is_map(P) andalso lists:sort(maps:keys(P)) =:= lists:sort(maps:keys(First)) end, Grid)
                orelse invalid("every point of a grid must be a map of the same settings"),
            maps:keys(First) -- Settings =:= [] orelse unknown_setting(Settings),
            Grid;
        #{} ->
            maps:keys(Grid) -- Settings =:= [] orelse unknown_setting(Settings),
            lists:foldl(fun(Key, Acc) ->
                            case Grid of
                                #{Key := Values} when is_list(Values), Values =/= [] -> [P#{Key => V} || P <- Acc, V <- Values];
                                #{Key := _} -> invalid("the values of a grid must be lists that are not empty");
                                _ -> Acc
                            end
                        end, [#{}], Settings);
        _ -> invalid("a grid is a map of the values to try, or a list of points")
    end.

unknown_setting(Settings) -> invalid(["a grid can have ", lists:join(", ", [atom_to_list(S) || S <- Settings])]).

whole(Values) -> [round(V) || V <- Values].

choice(Name, Given, Names) ->
    case index_of(Given, Names) of
        undefined -> invalid(io_lib:format("~s must be one of ~s", [Name, lists:join(", ", [atom_to_list(N) || N <- Names])]));
        I -> I
    end.

%% The fold of every row, if it is given, and the number of folds, as the NIF takes them
folds_given(#{folds_vec := Folds}, N) -> folds_of(Folds, N);
folds_given(Opts, _) -> {<<>>, setting(k_folds, Opts, 5)}.

folds_of(Folds, N) when is_list(Folds), length(Folds) =:= N -> {int32s(folds_vec, Folds), lists:max(Folds)};
folds_of(_, _) -> invalid("there must be one fold per row").

-doc """
R's `bartMachineCV()`: tries settings by cross-validation and builds the model of all rows with the best one. The options, besides those of `bart_machine/3`;
what is not given has R's default:

- `num_trees_cvs`: the numbers of trees to try (`[50, 200]`);
- `k_cvs`: the values of `k` (`[2, 3, 5]` for regression, `[0.5, 1, 2]` for classification, `[1, 2, 3.5]` for `logit`, or only 2 if `k` is sampled);
- `nu_q_cvs`: pairs `{Nu, Q}`, for regression (`[{3, 0.9}, {3, 0.99}, {10, 0.75}]`);
- `alpha_cvs`, `num_cuts_cvs`: the values of `alpha` and `num_cuts` (0: splits at the values of the data), by default those of the options;
- `sample_k_cvs`: `[false, true]` compares a `k` that is drawn with the trees with the fixed values of `k`, one more setting for each combination of the others;
- `sparse_cvs`: `[true, false]` compares models with and without the sparse prior, twice the grid. By default both are those of the options, and neither is for
  multiclass models;
- `heteroskedastic_cvs`: for regression, `[false, true]` compares models with a constant variance of the noise with those of `heteroskedastic`, by `log_density` unless
  `loss_function` says otherwise. `nu` and `q` have no effect on the latter, so only the first pair of `nu_q_cvs` is tried with them;
- `heteroskedastic`: `true` for a regression whose models all have a noise whose standard deviation depends on the predictors, as those of `bart_machine_extended/3`, by a
  forest of `num_variance_trees` (50) trees with the prior `variance_prior_sd` (1.5), which are also those of the heteroskedastic models that `heteroskedastic_cvs` compares;
- `k_folds` (5), or `folds_vec`, the fold of every row: 1, 2, ...;
- `loss_function`: for classification `brier` (the default), `log` or `misclassification` (with the cut-off `prob_rule_class`, 0.5); for regression `rmse` (the
  default) or `log_density`, minus the mean log predictive density of the held-out responses on the scale of `Y`, which judges the whole predictive distribution, not only its mean;
- `search`: `grid` (the default) tries every combination; `random`, `halving` and `bayesopt` search between the smallest and the largest of the
  values, with the work of `search_budget` settings (by default the size of the grid);
- `cv_chain_share`: the share of the burn-in and the samples that the models of the folds have (1);
- `share_models`: whether settings that differ in `nu` and `q` only share their models where that is accurate (`true`);
- `verbose`: print R's lines about the settings tried, the one chosen and the model built with it;
- `print_tree_illustrations`: draw the trees of the model that is built, as in `bart_machine/3`;
- `wait`: `false` gives a build at once, as for `bart_machine/3`, of which `bart_machine_wait/1` gives the map below. A stop during the cross-validation leaves nothing; after it, only the
  last model has fewer draws. `verbose` then prints only that it began.

Returns `#{model, cv_stats, folds, cv_trials}`: the model, like any other; the settings tried as a map of columns (lists), in the order of their errors,
the chosen one first: `k`, `nu`, `q`, `num_trees`, `oos_error`, `percent_diff` (from the lowest; for `log_density`, whose errors can have any sign, that of their exponentials), `alpha`, `num_cuts` (`nan`: the values of the data) and
`share` (of the length of the chains that the error is from), and with two values of `sample_k_cvs`, `sparse_cvs` or `heteroskedastic_cvs` also `sample_k`, `sparse` or
`heteroskedastic` (1 or 0); the fold of every row; and the trials of a search in their order, a map of columns too
(`undefined` for a grid).

A response of more than two classes gives a multiclass model, from a grid of `num_trees_cvs`, `k_cvs` and `alpha_cvs` only; the options of
`default_multiclass_options/0` may be given too, and `cv_stats` has `k`, `num_trees`, `alpha`, `brier_score`, `log_loss`, `misclassification_error`,
`oos_error` and `percent_diff`.

With `response_transform => log` the model is that of `bart_machine_extended/3`, and as in R the errors are on the logarithmic scale, but `log_density` is of the density of
`Y`. If the chosen setting is heteroskedastic, the model is one of `bart_machine_extended/3` too: `kind/1` tells which it is.

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, the models are those of `bart_machine_ordinal/4`, compared by the ranked probability score (`rps`) unless `loss_function` names another. There are
no `nu_q_cvs`, and with the link `cloglog`, whose prior has no `k`, `k_cvs` has at most one value. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.
""".
-spec bart_machine_cv(table(), response(), options()) ->
          result(#{model := model() | multiclass() | extended(), cv_stats := results(), folds := [pos_integer()], cv_trials := undefined | results()} | build()).
bart_machine_cv(X, Y, #{levels := Levels} = Opts) -> ordinal_cv(X, Y, Levels, Opts);
bart_machine_cv(X, Y, Opts) ->
    guarded(fun() ->
        is_map(Opts) orelse invalid("the options must be a map"),
        case is_multiclass(Y, Opts) of
            true ->
                refuse_illustrations(Opts),
                multiclass_problem(X, Y, maps:remove(print_tree_illustrations, Opts), [wait | ?CV_OPTIONS], fun(Call, N, Threads) ->
                    Cv = cv_options(Opts, N),
                    cv_fit(Call, Cv, {fit_cv, Cv}, fun({multiclass, Ref}) -> {bartmachine_multiclass, Ref, Threads} end, Opts, fun(_) -> Call(fit_messages) end)
                end);
            false ->
                {{_, N, _}, {_, _, Classes}, Options} = Problem = problem(X, Y, Opts, [target, print_tree_illustrations, wait | ?CV_OPTIONS]),
                Cv = cv_options(Opts, N),
                Messages = fun(#{num_trees := [Trees | _], num_cuts := [Cuts | _]}) ->
                               Best = Options#{num_trees => round(Trees), num_cuts => case Cuts of nan -> 0; _ -> round(Cuts) end},
                               fit_messages(setelement(3, Problem, Best), Y, Opts)
                           end,
                Threads = maps:get(num_threads, Options),
                Model = fun({model, Ref}) -> give_classes(Ref, Classes), {bartmachine_model, Ref, Classes, Threads}; ({extended, Ref}) -> {bartmachine_extended, Ref, Threads} end,
                Prior = is_map_key(variance_prior_sd, Opts),  % which the engine refuses without heteroskedastic models
                Prior andalso Classes =/= undefined andalso invalid("variance_prior_sd is for regression: the response must be numbers"),
                OfNoise = Classes =:= undefined andalso
                              (Prior orelse flag(heteroskedastic, Opts, false) orelse lists:member(true, maps:get(heteroskedastic_cvs, Opts, []))),
                Fit = case OfNoise of true -> {fit_cv, Cv, noise_options(false, Opts)}; false -> {fit_cv, Cv} end,
                cv_fit(fun(What) -> study(What, Problem, Opts) end, Cv, Fit, Model, Opts, Messages)
        end
    end).

%% Call(What): the NIF for this problem; Fit: the What that cross-validates; Model: makes the model of what the NIF made; FitMessages(Stats): what R prints of the model that
%% is built with the chosen setting, after the line about it
cv_fit(Call, Cv, Fit, Model, Opts, FitMessages) ->
    Draw = flag(print_tree_illustrations, Opts, false),
    Complete = fun(Made, Record) ->
                   Built = Model(Made),
                   Draw andalso case Built of
                                    {bartmachine_extended, Ref, Threads} -> illustrate_extended(Ref, Threads, Opts);
                                    {bartmachine_model, Ref, _, _} -> illustrate(Ref, Opts)
                                end,
                   {ok, Record#{model => Built}}
               end,
    case waits(Opts) of
        true ->
            verbose(Opts) andalso message(Call({cv_messages, Cv})),
            case Call(Fit) of
                {ok, {Made, Items, Text}} ->
                    #{cv_stats := Stats} = Record = cv_record(Items),
                    verbose(Opts) andalso message({ok, Text}) andalso message(FitMessages(Stats)),
                    Complete(Made, Record);
                Error -> Error
            end;
        false ->
            case Call(Fit) of
                {ok, Build} ->
                    verbose(Opts) andalso message({ok, <<"bartMachine cross-validates in the background...\n">>}),
                    {ok, {bartmachine_build, Build, fun(Made, Ref) ->
                                                        {ok, Items} = bartmachine_nif:build_call(Ref, stats),
                                                        Complete(Made, cv_record(Items))
                                                    end}};
                Error -> Error
            end
    end.

%% What bart_machine_cv/3 gives besides the model
cv_record(Items) ->
    #{folds := Folds} = All = results_of(Items),
    %% the trials of a search have names that start with trial_
    Trials = #{binary_to_atom(Name) => Values || Key := Values <- All, <<"trial_", Name/binary>> <- [atom_to_binary(Key)]},
    Stats = #{Key => Values || Key := Values <- maps:remove(folds, All), string:prefix(atom_to_binary(Key), <<"trial_">>) =:= nomatch},
    #{cv_stats => Stats, folds => whole(Folds), cv_trials => case map_size(Trials) of 0 -> undefined; _ -> Trials end}.

%% The options of the cross-validation as the NIF takes them; those that are not given are left out
cv_options(Opts, N) ->
    Pairs = maps:get(nu_q_cvs, Opts, []),
    is_list(Pairs) andalso lists:all(fun(P) -> is_tuple(P) andalso tuple_size(P) =:= 2 end, Pairs) orelse invalid("nu_q_cvs must be pairs {Nu, Q}"),
    %% Key: what the NIF calls it
    As = fun(Key, Name, Convert) ->
             case Opts of
                 #{Name := []} -> invalid(io_lib:format("~s has no values", [Name]));
                 #{Name := V} -> [{Key, Convert(Name, V)}];
                 _ -> []
             end
         end,
    Values = fun(Name, Convert) -> As(Name, Name, Convert) end,
    Folds = case Opts of
                #{folds_vec := F} -> {Bin, Count} = folds_of(F, N), [{folds, Bin}, {num_folds, Count}];
                #{k_folds := K} -> [{num_folds, int(k_folds, K)}];
                _ -> []
            end,
    Noise = case flag(heteroskedastic, Opts, false) of
                true when is_map_key(heteroskedastic_cvs, Opts) -> invalid("give heteroskedastic_cvs or heteroskedastic, not both");
                true -> [{heteroskedastic_cvs, flags(heteroskedastic, [true])}];
                false -> Values(heteroskedastic_cvs, fun flags/2)
            end,
    maps:from_list(lists:append([
        [{nu_cvs, doubles(nu_q_cvs, [Nu || {Nu, _} <- Pairs])} || Pairs =/= []], [{q_cvs, doubles(nu_q_cvs, [Q || {_, Q} <- Pairs])} || Pairs =/= []],
        Values(num_trees_cvs, fun int32s/2), Values(k_cvs, fun doubles/2), Values(alpha_cvs, fun doubles/2), Values(num_cuts_cvs, fun int32s/2),
        Values(sample_k_cvs, fun flags/2), Values(sparse_cvs, fun flags/2), Noise,
        Folds, Values(search_budget, fun int/2), As(prob_rule, prob_rule_class, fun number/2), Values(cv_chain_share, fun number/2),
        Values(share_models, fun(Name, _) -> flag(Name, Opts, true) end),
        Values(search, fun(Name, V) -> choice(Name, V, [grid, random, halving, bayesopt]) end),
        As(loss, loss_function, fun(Name, V) -> choice(Name, V, ?LOSSES) end)])).

-doc """
R's `cov_importance_test()`: tests whether the `covariates`, names of columns of `X`, help to explain the response: their rows are permuted together, and the model fitted again, `num_permutations`
(100) times. With no columns, the test is of all of them, by permuting the response.

With the option `stop_alpha` (R's of `cov_importance_test()`), the test stops as soon as its p-value must be above `stop_alpha` whatever the other
permutations give (the sequential p-value of Besag and Clifford 1991; `permutation_stop_after/2` tells after how many permuted models that fit at
least as well), with the numbers that R gives.

Returns `#{fit, permuted_fits, p_value}`: the fit of the model to its training data (the pseudo R^2, or the share of rows misclassified at the
probability 1/2), that of the permuted models (those done), and (b + 1) / (permutations done + 1), where b of them fit at least as well.

For a response of more than two classes (and no `target`) the models are multiclass models, as those of `bart_machine/3`, and the fits are in-sample multiclass
Brier scores, so the smaller the better. The options of `default_multiclass_options/0` may be given too; `stop_alpha` is not used, as in R, and the
sequential method reports its progress only at the end.

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, the fits are in-sample ranked probability scores, so the smaller the better, and `covariates` can also name linear covariates
and the column of the random intercepts. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.

This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value does not say how much
it matters: for that, compare the error out of sample (`k_fold_cv`) with and without the column.
""".
-spec cov_importance_test(table(), response(), options()) -> result(#{fit := float(), permuted_fits := [float()], p_value := float()}).
cov_importance_test(X, Y, #{levels := Levels} = Opts) -> ordinal_permutation_test(X, Y, Levels, Opts);
cov_importance_test(X, Y, Opts) ->
    guarded(fun() ->
        case is_multiclass(Y, Opts) of
            true -> multiclass_permutation_test(X, Y, Opts);
            false -> plain_permutation_test(X, Y, Opts)
        end
    end).

multiclass_permutation_test(X, Y, Opts) ->
        multiclass_problem(X, Y, Opts, [covariates, num_permutations, stop_alpha], fun(Call, _, _) ->
            {_, _, Names} = table(X),
            Columns = int32s(covariates, [position(Name, Names) || Name <- maps:get(covariates, Opts, [])]),
            permutations_result(Call({permutation_test, Columns, int(num_permutations, maps:get(num_permutations, Opts, 100))}))
        end).

plain_permutation_test(X, Y, Opts) ->
        {{_, _, Names}, _, _} = Problem = problem(X, Y, Opts, [target, covariates, num_permutations, stop_alpha]),
        Columns = int32s(covariates, [position(Name, Names) || Name <- maps:get(covariates, Opts, [])]),
        permutations(fun(NumPermutations, StopAfter) -> {permutation_test, Columns, NumPermutations, StopAfter} end, Problem, Opts).

permutations(What, Problem, Opts) ->
        NumPermutations = int(num_permutations, maps:get(num_permutations, Opts, 100)),
        {ok, StopAfter} = permutation_stop_after(maps:get(stop_alpha, Opts, undefined), NumPermutations),
        permutations_result(study(What(NumPermutations, StopAfter), Problem, Opts)).

permutations_result({ok, {Fit, Fits, P}}) -> {ok, #{fit => hd(floats(Fit)), permuted_fits => floats(Fits), p_value => hd(floats(P))}};
permutations_result(Error) -> Error.

-doc """
R's `linearity_test(X = X, y = Y)`: whether BART finds anything in what a linear model leaves. A model of the residuals of the least-squares
regression of `Y` on `X` (`ols_residuals/2`) is compared with `num_permutations` models of null draws of them; its fit is better than theirs if
`Y` is not linear in the data. Options: those of `cov_importance_test/3` but `covariates` and `target`. Returns what `cov_importance_test/3` returns.

The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage), and
gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a random sign
does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting did not (the wild
bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson & Flachaire 2008;
re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the smaller the leverages;
strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were rejected at 5% in 5%
(n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
""".
-spec linearity_test(table(), [number()], options()) -> result(#{fit := float(), permuted_fits := [float()], p_value := float()}).
linearity_test(X, Y, Opts) ->
    guarded(fun() ->
        is_list(Y) andalso lists:all(fun is_number/1, Y) orelse invalid("y must be a list of numbers"),
        is_map(Opts) andalso (maps:is_key(covariates, Opts) orelse maps:is_key(target, Opts)) andalso invalid("linearity_test/3 tests all columns"),
        Problem = problem(X, Y, Opts, [num_permutations, stop_alpha]),
        permutations(fun(NumPermutations, StopAfter) -> {linearity_test, NumPermutations, StopAfter} end, Problem, Opts)
    end).

-doc """
The number of permuted models at least as good as the model after which a permutation test with R's `stop_alpha` stops, as its p-value is above
`StopAlpha` whatever the others do: max(1, floor(StopAlpha (NumPermutations + 1))); 0 (never) for `undefined`. `StopAlpha` must be between 0 and 1.
""".
-spec permutation_stop_after(number() | undefined, pos_integer()) -> result(non_neg_integer()).
permutation_stop_after(StopAlpha, NumPermutations) ->
    guarded(fun() ->
        StopAlpha =:= undefined orelse number(stop_alpha, StopAlpha),
        bartmachine_nif:permutation_stop_after(case StopAlpha of undefined -> undefined; _ -> float(StopAlpha) end, int(num_permutations, NumPermutations))
    end).

-doc """
The residuals of the least-squares regression of `Y` on `dummify_data/2` of `X`, which R's `linearity_test(X = X, y = Y)` models; `nan` for the rows
with missing values, which the regression leaves out.
""".
-spec ols_residuals(table(), [number()]) -> result([number_or_missing()]).
ols_residuals(X, Y) ->
    guarded(fun() ->
        is_list(Y) andalso lists:all(fun is_number/1, Y) orelse invalid("y must be a list of numbers"),
        Problem = problem(X, Y, #{}, []),
        {ok, Bin} = study(ols_residuals, Problem, #{}),
        {ok, floats(Bin)}
    end).

-doc #{equiv => dummify_data(X, #{})}.
-spec dummify_data(table()) -> result(#{names := [binary()], matrix := [[number_or_missing()]]}).
dummify_data(X) -> dummify_data(X, #{}).

-doc """
The model matrix that the trees of a model of `X` would split on, as R's `dummify_data()` without options: `#{names, matrix}`, the names of its columns
and a list of rows, with the numeric columns, an indicator per level of each factor and, with the options `use_missing_data` and
`missing_indicators`, those of missing values. `nan` where a value is missing.
""".
-spec dummify_data(table(), options()) -> result(#{names := [binary()], matrix := [[number_or_missing()]]}).
dummify_data(X, Opts) ->
    guarded(fun() ->
        {_, N, _} = table(X),
        Problem = problem(X, lists:duplicate(N, 0.0), Opts, []),
        Names = features_of(Problem, Opts),
        {ok, Bin} = study({model_matrix, map_size(Opts) =:= 0}, Problem, Opts),
        {ok, #{names => Names, matrix => rows(Bin, N)}}
    end).

%% ---- convergence diagnostics and the nodes of the trees (bartMachine 2.3.0) ---------------------------------------------------------------

-doc #{equiv => bart_machine_convergence_diagnostics(Model, Training, #{})}.
-spec bart_machine_convergence_diagnostics(model() | multiclass() | extended(), table() | undefined) -> result(#{results := results(), text := binary()}).
bart_machine_convergence_diagnostics(Model, Training) -> bart_machine_convergence_diagnostics(Model, Training, #{}).

-doc """
R's `bart_machine_convergence_diagnostics()`: the rank-normalised split R-hat, the bulk and tail effective sample sizes and the Geweke z-score of each
chain (Vehtari et al. 2021; Geweke 1992) of sigma^2 (regression), k (if sampled), the number of leaves of the sum of trees and f(x) at rows of the
training data (for classification on the probit scale), numbers equal to R's. A model from a file, as in R, has the kept draws only.

`Training`: the training data, as a model does not keep them; needed only to check f(x) (`undefined` with `num_rows => 0`). Options, with R's
defaults: `num_rows` (50) evenly spaced rows at which f(x) is checked, or `rows` (from 1); `rhat_threshold` (1.01) and `geweke_z_threshold` (1.96),
above which a quantity is flagged; `geweke_frac1` (0.1) and `geweke_frac2` (0.5), the parts of each chain whose means the z-score compares;
`max_rows_shown` (10), the most flagged rows that the text lists; `stop`.

Returns `#{results, text}`: `text` is R's `print()` of the diagnostics, line for line (`print_convergence_diagnostics/1` prints it), and `results` has
one entry per quantity (sigma^2, k, the number of leaves, then the rows): `quantity` (0 sigma^2, 1 k, 2 number of leaves, 3 f(x), 5 tau^2 of random intercepts), `row` (from 1;
`nan` but for f(x)), `rhat`,
`ess_bulk`, `ess_tail`, `flag`, `geweke_z_max`, `geweke_flag`, `geweke_z` (a row per quantity, a column per chain); and `max_rhat`, `converged`,
`num_chains`, `draws_per_chain`, `thin`, `draws_per_chain_f`, `chains_f` (the chains used for f(x), from 1), `rows` (from 1), `rhat_threshold`, `geweke_frac`, `geweke_z_threshold`,
`dispersed_starts`, `classification`. `nan` is R's `NA`.

Of a multiclass model the quantities are the number of leaves of every forest (`quantity` 2) and the probability of every class at the rows
(`quantity` 4, all rows of the first class first), and the results have also `class`, the class of each quantity by its number in the `classes` of
`multiclass_info/1`, from 1 (for the leaves, the class of the forest). It needs `Training`, and a model from a file, which has no record of its chains,
is an error.

Of a model of `bart_machine_extended/3` or `bart_machine_ordinal/4`, f(x) is that of the whole model, with the linear part and the random intercepts (whose columns
`Training` needs), unlike that of `extended_trees/1`: the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y), for which
`log_response` is 1.

R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to 1.8 in regressions
on real data and 1.15 in binary classification. No value separates good fits from bad ones. Worry if the predictions, or their
error out of sample, change from seed to seed; then use more chains or draws. The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
the printed line says; look at that of f(x).
""".
-spec bart_machine_convergence_diagnostics(model() | multiclass() | extended(), table() | undefined, options()) -> result(#{results := results(), text := binary()}).
bart_machine_convergence_diagnostics(Model, Training, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [num_rows, rows, rhat_threshold, geweke_frac1, geweke_frac2, geweke_z_threshold, max_rows_shown, stop]),
        Rows = case maps:get(rows, Opts, undefined) of
                   undefined -> undefined;
                   R -> int32s(rows, R)
               end,
        Settings = {int(num_rows, maps:get(num_rows, Opts, 50)), Rows,
                float(number(rhat_threshold, maps:get(rhat_threshold, Opts, 1.01))), float(number(geweke_frac1, maps:get(geweke_frac1, Opts, 0.1))),
                float(number(geweke_frac2, maps:get(geweke_frac2, Opts, 0.5))),
                float(number(geweke_z_threshold, maps:get(geweke_z_threshold, Opts, 1.96))), int(max_rows_shown, maps:get(max_rows_shown, Opts, 10))},
        case Model of
            {bartmachine_multiclass, Ref, Threads} ->
                {ok, #{columns := TrainingColumns}} = multiclass_info(Model),
                {Columns, N, _} = table_for_columns(TrainingColumns, Training),
                What = list_to_tuple([convergence_diagnostics, Columns, N | tuple_to_list(Settings)]),
                case bartmachine_nif:multiclass_call(Ref, What, Threads, caller_flag(), user_flag(Opts)) of
                    {ok, {Items, Text}} -> {ok, #{results => from_one(results_of(Items), [class]), text => Text}};
                    Error -> Error
                end;
            {bartmachine_extended, Ref, Threads} ->
                {Columns, N} = case Training of
                                   undefined -> {undefined, 0};
                                   _ -> {C, Count, _} = extended_table(Model, Training), {C, Count}
                               end,
                What = list_to_tuple([convergence_diagnostics, Columns, N | tuple_to_list(Settings)]),
                case bartmachine_nif:extended_call(Ref, What, Threads, caller_flag(), user_flag(Opts)) of
                    {ok, {Items, Text}} -> {ok, #{results => results_of(Items), text => Text}};
                    Error -> Error
                end;
            _ ->
                What = list_to_tuple([convergence_diagnostics, optional_table(Model, Training) | tuple_to_list(Settings)]),
                case model_call(Model, What, Opts) of
                    {ok, {Items, Text}} -> {ok, #{results => results_of(Items), text => Text}};
                    Error -> Error
                end
        end
    end).

-doc "Prints the text of `bart_machine_convergence_diagnostics/2,3`, as R's `print()` of the diagnostics does.".
-spec print_convergence_diagnostics(#{text := binary(), _ => _}) -> ok.
print_convergence_diagnostics(#{text := Text}) -> io:put_chars(Text).

-doc """
The leaf that each row of `X` reaches in every tree of every posterior sample, by its position in the tree (the `node` of `extract_raw_node_data/3`, 1 for the
root): a flat list, element (i, g, t) (row, sample, tree, each from 1) at `lists:nth(i + rows * ((g - 1) + num_samples * (t - 1)), Leaves)`. Two
rows share a leaf where their numbers are equal, as R's `node_prediction_training_data_indices()` tells.
""".
-spec leaves(model(), table()) -> result([pos_integer()]).
leaves(Model, X) ->
    guarded(fun() ->
        {Columns, N, _} = table_for(Model, X),
        case model_call(Model, {leaves, {Columns, N}}, #{}) of
            {ok, Bin} -> {ok, [L + 1 || L <- ints(Bin)]};  % the engine numbers the nodes from 0
            Error -> Error
        end
    end).

-doc """
R's `node_prediction_training_data_indices()`: whether row s of `NewData` (`undefined`: the training data) and training row i reach the same leaf of
tree t of sample g, as a binary of a byte, 1 or 0, per element (s, g, t, i) (each from 1) at `binary:at(Same, (s - 1) + new rows * ((g - 1) +
num_samples * ((t - 1) + num_trees * (i - 1))))` (`binary:at/2` counts bytes from 0). `leaves/2` tells the same in far less memory.
`Training`: the data the model was fitted to, which it does not keep.
""".
-spec node_prediction_training_data_indices(model(), table(), table() | undefined) -> result(binary()).
node_prediction_training_data_indices(Model, Training, NewData) ->
    guarded(fun() -> model_call(Model, {same_leaf, optional_table(Model, Training), optional_table(Model, NewData)}, #{}) end).

-doc #{equiv => get_projection_weights(Model, Training, NewData, #{})}.
-spec get_projection_weights(model(), table(), table() | undefined) -> result([[number_or_missing()]]).
get_projection_weights(Model, Training, NewData) -> get_projection_weights(Model, Training, NewData, #{}).

-doc """
R's `get_projection_weights()`: a row per row of `NewData` (`undefined`: the training data) and a number per training row in it, the average over the
samples of the sum over the trees of 1 / (num_trees * the training rows in the leaf) for the training rows in the leaf of the row. `Training`: the data
the model was fitted to, which it does not keep.

With the option `regression_kludge => true` (regression only), which needs `y`, the response of the training data, the weights are multiplied by the
slope of the least-squares line of the predictions at `NewData` on the averages of `y` with these weights.
""".
-spec get_projection_weights(model(), table(), table() | undefined, options()) -> result([[number_or_missing()]]).
get_projection_weights(Model, Training, NewData, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [regression_kludge, y]),
        {_, N} = Data = optional_table(Model, Training),
        New = optional_table(Model, NewData),
        NStar = case New of undefined -> N; {_, M} -> M end,
        What = case flag(regression_kludge, Opts, false) of
                   false -> {projection_weights, Data, New};
                   true ->
                       is_map_key(y, Opts) orelse invalid("regression_kludge needs y, the response of the training data"),
                       {projection_weights, Data, New, rows_of(y, maps:get(y, Opts), N)}
               end,
        case model_call(Model, What, #{}) of
            {ok, Bin} -> {ok, rows(Bin, NStar)};
            Error -> Error
        end
    end).

-doc """
R's `extract_raw_node_data(Model, g = G)` as a table: a row per node of every tree of posterior sample `G` (from 1, as R's `g`), the trees in
their order, each root first and the two daughters of a node next to each other. A map of columns of a number per row (`nan`: none): `tree` (from 1),
`node` (the position in the tree, 1 for the root), `depth` (a count: 0 for the root), `is_leaf`, `left` (the position of the left daughter; the right
one is next; `nan` for a leaf), `split_feature` (from 1, the position in `feature_names/1`; `nan` for a leaf), `split_value`, `missing_right`,
`leaf_value` (on the scale of the trees), `num_records` (the training rows in the node), `y_avg` (with the option `keep_leaf_y_avg`),
`posterior_mean` and `posterior_variance` of a leaf value. Every index is from 1, as `lists:nth/2` counts (R's `string_id` is
`"tree<tree>_node<node - 1>"`).

`Training`: the data the model was fitted to, for the numbers of records and the posterior moments; with `undefined` they are `nan`.
""".
-spec extract_raw_node_data(model(), table() | undefined, pos_integer()) -> result(results()).
extract_raw_node_data(Model, Training, G) ->
    guarded(fun() ->
        case model_call(Model, {node_table, optional_table(Model, Training), int(g, G) - 1}, #{}) of
            {ok, Items} -> {ok, from_one(results_of(Items), [tree, node, left, split_feature])};
            Error -> Error
        end
    end).

%% The engine numbers trees, nodes, features and subjects from 0, this package from 1; nan (none) stays nan
from_one(Results, Keys) ->
    maps:map(fun(Key, Values) ->
                 case lists:member(Key, Keys) of
                     true -> [case V of _ when is_number(V) -> V + 1; _ -> V end || V <- Values];
                     false -> Values
                 end
             end, Results).

subjects_from_one({ok, Results}) -> {ok, from_one(Results, [record_subject])};
subjects_from_one(Error) -> Error.

optional_table(_, undefined) -> undefined;
optional_table(Model, X) ->
    {Columns, N, _} = table_for(Model, X),
    {Columns, N}.

model_call({bartmachine_model, Ref, _, Threads}, What, Opts) ->
    bartmachine_nif:model_call(Ref, What, Threads, caller_flag(), user_flag(Opts));
model_call(_, _, _) -> invalid("this is not a model").

results_of(Items) -> maps:from_list([{binary_to_atom(Name, utf8), result_value(Dims, Bin)} || {Name, Dims, Bin} <- Items]).

-doc """
Finds the features that the trees use more often than in models of permuted responses (Bleich et al. 2014). The shares of the splits are averaged over
`num_replicates` (10) models of the data and compared with those of `num_permutations` (100) models of permuted responses, all with
`num_trees` (20) trees: few trees make the features compete. Nothing can be chosen if 1 / (num_permutations + 1) > `alpha` (0.05); with `verbose` a warning says
so, as in R. The other options of the models are options too; those that share their name with one here, as the `alpha` of the prior of the trees, go into the
map `options`.

As in R, the models have one chain for a regression and one per thread for a classification, whatever `num_chains` says, at most 250
iterations of burn-in and at least 100 samples; so the result for a classification depends on `num_threads`, also with a seed.
The models always have uniform split probabilities, so a `sparse` among the options is ignored: the sparse prior piles the splits of every model, null
ones included, onto a few features, which raises the cutoffs until hardly anything is selected.

How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
(calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function with 250
and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest useful feature fell
below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in classification 40-65%, where
the local rule found 60-90%. The error rates kept to `alpha` in every setting. This is a property of the procedures, not of their
implementation (run with the models of the R package dbarts they found the same): the global rules guard against any false selection, which costs
power for weak effects, so the local rule is the one to use when weak effects matter.

Returns a map with `features`, their `inclusion`, the names chosen by the rules `local` (the least strict), `global_max` (the strictest) and
`global_se`, and what a share must exceed to be chosen: `local_cutoffs`, `global_max_cutoff`, `global_se_cutoffs`.

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, the models are ordinal, with a chain per thread as in R; the selection is among the features of the trees. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.

Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of the splits, push
the others below their own proportions under permuted responses, however much they matter; and every level of a factor is judged
by itself. To ask whether a column matters, use `cov_importance_test`.
""".
-spec var_selection_by_permute(table(), response(), options()) -> result(map()).
var_selection_by_permute(X, Y, #{levels := Levels} = Opts) -> ordinal_selection(X, Y, Levels, Opts);
var_selection_by_permute(X, Y, Opts) ->
    guarded(fun() ->
        Problem = problem(X, Y, options_of_models(Opts, [num_trees, alpha]), [target, num_replicates, num_permutations]),
        Features = features_of(Problem, Opts),
        {Permutations, Trees, Alpha} = selection_of(Opts),
        What = {select_variables, int(num_replicates, maps:get(num_replicates, Opts, 10)), Permutations, Trees, Alpha},
        case study(What, Problem, Opts) of
            {ok, {Inclusion, Chosen, Local, Max, SE}} ->
                [ByLocal, ByMax, BySE] = chunks(ints(Chosen), length(Features)),
                Names = fun(Rule) -> [F || {F, 1} <- lists:zip(Features, Rule)] end,
                {ok, #{features => Features, inclusion => floats(Inclusion), local => Names(ByLocal), global_max => Names(ByMax),
                       global_se => Names(BySE), chosen => [ByLocal, ByMax, BySE], local_cutoffs => floats(Local),
                       global_max_cutoff => hd(floats(Max)), global_se_cutoffs => floats(SE)}};
            Error -> Error
        end
    end).

%% The options of the models that a function builds which has options of its own by the names Own: those are for the models in the map options
options_of_models(Opts, Own) when is_map(Opts) ->
    More = maps:get(options, Opts, #{}),
    is_map(More) orelse invalid("options must be a map of options of the models"),
    maps:merge(maps:without([options | Own], Opts), More);
options_of_models(_, _) -> invalid("the options must be a map").

%% The options that both functions for selection have; warns with verbose when so few permutations cannot select anything
selection_of(Opts) ->
    Permutations = int(num_permutations, maps:get(num_permutations, Opts, 100)),
    Alpha = number(alpha, maps:get(alpha, Opts, 0.05)),
    verbose(Opts) andalso warning(bartmachine_nif:permutations_warning(Permutations, Alpha)),
    {Permutations, setting(num_trees, Opts, 20), Alpha}.

-doc """
R's `var_selection_by_permute_cv()`: which of the three rules of `var_selection_by_permute/3` chooses the features that predict best out of fold, and what that
rule chooses from all rows. In every fold the features that each rule selects make a model of `num_trees_final` (50) trees, whose predictions of the
rows left out are compared. As in R, for classification the models that select have a chain per thread, so the result depends on `num_threads`, also with
`seed` and `num_chains`. The other options: `k_folds` (5) or `folds_vec` (the fold of every row), `num_replicates` (5), `num_permutations` (100),
`num_trees` (20) and `alpha` (0.05) of the selection, `prob_rule_class` (0.5) and those of `bart_machine/3`, of which `alpha`, the prior of the trees, goes into
the map `options`, as for `var_selection_by_permute/3`.

Returns a map with `best_method` (`local`, `global_max` or `global_se`), `important_vars_cv` (the names of the features that it selects, possibly none),
`error_by_method` (a list per fold with the squared error, or the number of rows misclassified, of the rules in that order), `folds` (of every row), and
from all rows `features`, their `inclusion` (average shares) and `chosen` (a list per rule of 1 or 0 per feature).

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, the models are ordinal and `error_by_method` has ranked probability scores, summed over the rows of a fold; `prob_rule_class` is not used. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.
""".
-spec var_selection_by_permute_cv(table(), response(), options()) -> result(map()).
var_selection_by_permute_cv(X, Y, #{levels := Levels} = Opts) -> ordinal_selection_cv(X, Y, Levels, Opts);
var_selection_by_permute_cv(X, Y, Opts) ->
    guarded(fun() ->
        {{_, N, _}, _, _} = Problem = problem(X, Y, options_of_models(Opts, [num_trees, alpha]),
                                                   [target, k_folds, folds_vec, num_replicates, num_permutations, num_trees_final, prob_rule_class]),
        Features = features_of(Problem, Opts),
        Folds = folds_given(Opts, N),
        {Permutations, Trees, Alpha} = selection_of(Opts),
        What = {select_variables_cv, Folds, int(num_replicates, maps:get(num_replicates, Opts, 5)), Permutations, Trees, Alpha,
                int(num_trees_final, maps:get(num_trees_final, Opts, 50)), number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5))},
        case study(What, Problem, Opts) of
            {ok, Items} ->
                {ok, selected_by_cv(Items, Features)};
            Error -> Error
        end
    end).

selected_by_cv(Items, Features) ->
    #{best_method := [Best], important_vars_cv := Selected, error_by_method := Errors, folds := FoldOf, inclusion := Inclusion,
      chosen := Chosen} = results_of(Items),
    %% the engine numbers the rules and the features from 0
    #{best_method => lists:nth(round(Best) + 1, [local, global_max, global_se]),
           important_vars_cv => [lists:nth(J + 1, Features) || J <- whole(Selected)], error_by_method => Errors, folds => whole(FoldOf),
           features => Features, inclusion => Inclusion, chosen => [whole(Rule) || Rule <- transpose(Chosen)]}.

twenty_trees(Opts) when is_map(Opts) -> maps:merge(#{num_trees => 20}, Opts);
twenty_trees(_) -> invalid("the options must be a map").

-doc """
The share of every feature among the splits (`type => trees`: among the trees that use it) in `num_replicates` (5) models of the data with `num_trees`
trees (here 20 by default, as in R), as R's `investigate_var_importance()`. Returns `#{features, shares, mean, sd}`; `shares` has a list per model.

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, the models are ordinal; linear covariates and random intercepts are no features. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.

The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion per level (add them
up for the column), and strong features take splits from the others. To ask whether a column matters, use `cov_importance_test`.
""".
-spec investigate_var_importance(table(), response(), options()) -> result(map()).
investigate_var_importance(X, Y, #{levels := Levels} = Given) -> ordinal_importance(X, Y, Levels, Given);
investigate_var_importance(X, Y, Given) ->
    guarded(fun() ->
        Opts = twenty_trees(Given),
        Problem = problem(X, Y, Opts, [target, num_replicates, type]),
        Features = features_of(Problem, Opts),
        Models = int(num_replicates, maps:get(num_replicates, Opts, 5)),
        case study({replicate_inclusion, Models, by_trees(Opts)}, Problem, Opts) of
            {ok, Bin} -> {ok, shares_of(chunks(floats(Bin), Models), Features, Models)};
            Error -> Error
        end
    end).

shares_of(ByFeature, Features, Models) ->
    {ok, Mean} = reduce(transpose(ByFeature), #{}),   % as R's investigate_var_importance(): the engine's column means
    SD = [case Models of
              1 -> nan;
              _ -> math:sqrt(lists:sum([(V - M) * (V - M) || V <- Column]) / (Models - 1))
          end || {Column, M} <- lists:zip(ByFeature, Mean)],
    #{features => Features, shares => transpose(ByFeature), mean => Mean, sd => SD}.

-doc """
How often pairs of features interact, over `num_replicates` (5) models of the data with `num_trees` trees (here 20 by default, as in R), as R's
`interaction_investigator()`. Returns
`#{features, num_replicates, mean, sd}`: lists of rows, of which only elements (i, j) with i <= j are counted; the others are `nan`.

With the option `levels`, the values of an ordinal `Y` from the lowest to the highest, the models are ordinal. The options `ordinal_link`, `linear_covariates` and
`random_intercepts` are those of `bart_machine_ordinal/4`.
""".
-spec interaction_investigator(table(), response(), options()) -> result(map()).
interaction_investigator(X, Y, #{levels := Levels} = Given) -> ordinal_interactions(X, Y, Levels, Given);
interaction_investigator(X, Y, Given) ->
    guarded(fun() ->
        Opts = twenty_trees(Given),
        Problem = problem(X, Y, Opts, [target, num_replicates]),
        Features = features_of(Problem, Opts),
        Models = int(num_replicates, maps:get(num_replicates, Opts, 5)),
        case study({replicate_interactions, Models}, Problem, Opts) of
            {ok, {Mean, SD}} ->
                P = length(Features),
                {ok, #{features => Features, num_replicates => Models, mean => transpose(chunks(floats(Mean), P)), sd => transpose(chunks(floats(SD), P))}};
            Error -> Error
        end
    end).

-doc """
The RMSE of models with each of `num_trees` (`[5, 10, 20, 30, 40, 50, 100, 150, 200]`) trees, for regression, as R's `rmse_by_num_trees()` and with its
defaults: on a share `holdout_share` (0.3) of the rows, held out at random, or with `in_sample => true` on the training data; `num_replicates` (4) models each.
Returns `#{tree_counts, in_sample, rmse}`; `rmse` has a list per number of trees.
""".
-spec rmse_by_num_trees(table(), [number()], options()) -> result(map()).
rmse_by_num_trees(X, Y, Opts) ->
    guarded(fun() ->
        Problem = problem(X, Y, options_of_models(Opts, [num_trees]), [num_replicates, holdout_share, in_sample]),
        Counts = maps:get(num_trees, Opts, [5, 10, 20, 30, 40, 50, 100, 150, 200]),
        Replicates = setting(num_replicates, Opts, 4),
        InSample = flag(in_sample, Opts, false),
        What = {rmse_by_num_trees, int32s(num_trees, Counts), Replicates, InSample, number(holdout_share, maps:get(holdout_share, Opts, 0.3))},
        case study(What, Problem, Opts) of
            {ok, Bin} -> {ok, #{tree_counts => Counts, in_sample => InSample, rmse => chunks(floats(Bin), Replicates)}};
            Error -> Error
        end
    end).

%% ---- plots ----------------------------------------------------------------------------------------------------------------------------

-doc "The QQ plot of the residuals, with the p-value of the Shapiro-Wilk test of their normality.".
-spec plot_check_assumption_error_normality([number()]) -> result(figure()).
plot_check_assumption_error_normality(Residuals) -> figure(fun() -> {residuals_qq, doubles(residuals, Residuals)} end).

-doc "The residuals against `X`: the fitted values (`fitted`) or the response (`response`).".
-spec plot_check_assumption_homoskedasticity([number()], [number()], fitted | response) -> result(figure()).
plot_check_assumption_homoskedasticity(X, Residuals, Against) when Against =:= fitted; Against =:= response ->
    figure(fun() -> {residuals_vs, doubles(x, X), doubles(residuals, Residuals), Against =:= fitted} end).

-doc """
Fitted against actual values. Options: `intervals` (what `calc_credible_intervals/3` or `calc_prediction_intervals/3` returned), `kind` (`credible` or
`prediction`), `conf_level` (0.95) and `in_sample` (`true`: the rows are those of the training data, which the title says).
""".
-spec plot_y_vs_yhat([number()], [number()], options()) -> result(figure()).
plot_y_vs_yhat(Y, YHat, Opts) ->
    figure(fun() ->
        check_keys(Opts, [intervals, kind, conf_level, in_sample]),
        Intervals = maps:get(intervals, Opts, []),
        Kind = case {Intervals, maps:get(kind, Opts, credible)} of
                   {[], _} -> 0;
                   {_, credible} -> 1;
                   {_, prediction} -> 2;
                   _ -> invalid("kind must be credible or prediction")
               end,
        {y_vs_yhat, doubles(y, Y), doubles(y_hat, YHat), doubles(intervals, [L || {L, _} <- Intervals]), doubles(intervals, [U || {_, U} <- Intervals]),
         Kind, number(conf_level, maps:get(conf_level, Opts, 0.95)), maps:get(in_sample, Opts, true) =:= true}
    end).

-doc #{equiv => plot_convergence_diagnostics(Model, #{})}.
-spec plot_convergence_diagnostics(model()) -> result(#{atom() => figure()}).
plot_convergence_diagnostics(Model) -> plot_convergence_diagnostics(Model, #{}).

-doc """
R's `plot_convergence_diagnostics()`: a map of figures, `sigsqs`, sigma^2 by iteration of every chain with the burn-in (regression only); `mh_acceptance`, the share
of the trees whose proposal was accepted by iteration and chain; `num_nodes` and `tree_depths`, the numbers of nodes and the depths of the trees by draw. The option
`plots` is a list of those to draw (all). A model from a file has no record of the sampler, which `sigsqs` and `mh_acceptance` need: ask for the others only.
""".
-spec plot_convergence_diagnostics(model(), options()) -> result(#{atom() => figure()}).
plot_convergence_diagnostics(Model, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [plots]),
        Known = [{sigsqs, sigsqs}, {mh_acceptance, acceptance}, {num_nodes, tree_num_nodes}, {tree_depths, tree_depths}],
        Names = [Name || {Name, _} <- Known],
        Plots = maps:get(plots, Opts, Names),
        is_list(Plots) orelse invalid("plots must be a list of names"),
        [choice(plots, Name, Names) || Name <- Plots],
        Ref = ref(Model),
        {ok, #{classification := Classification}} = info(Model),
        {ok, maps:from_list([begin {ok, Figure} = figure(fun() -> {What, Ref} end), {Name, Figure} end
                             || {Name, What} <- Known, lists:member(Name, Plots), not (Classification andalso Name =:= sigsqs)])}
    end).

-doc "The histogram of the draws of sigma^2, or with `sigma => true` of sigma, with a credible interval of `conf_level` (0.95), for regression.".
-spec plot_sigsqs_histogram(model(), options()) -> result(figure()).
plot_sigsqs_histogram(Model, Opts) ->
    figure(fun() ->
        check_keys(Opts, [conf_level, sigma]),
        {sigsq_histogram, ref(Model), number(conf_level, maps:get(conf_level, Opts, 0.95)), maps:get(sigma, Opts, false) =:= true}
    end).

-doc "The mean shares of the splits of the `num_var_plot` most used features, with error bars if there are several models: of `investigate_var_importance/3`. Or the average shares over the forests of a multiclass model: of `investigate_var_importance/2`.".
-spec plot_investigate_var_importance(map(), options()) -> result(figure()).
plot_investigate_var_importance(#{features := Features, by_forest := _, mean := Mean}, Opts) ->
    figure(fun() ->
        check_keys(Opts, [num_var_plot]),
        {multiclass_var_importance, Features, doubles(mean, Mean), int(num_var_plot, maps:get(num_var_plot, Opts, length(Features)))}
    end);
plot_investigate_var_importance(#{features := Features, shares := Shares, mean := Mean, sd := SD}, Opts) ->
    figure(fun() ->
        check_keys(Opts, [num_var_plot]),
        {var_importance, Features, doubles(mean, Mean), doubles(sd, SD), length(Shares), int(num_var_plot, maps:get(num_var_plot, Opts, length(Features)))}
    end).

-doc "The `num_var_plot` (20) pairs of features that interact most: of `interaction_investigator/3`.".
-spec plot_interaction_investigator(map(), options()) -> result(figure()).
plot_interaction_investigator(#{features := Features, num_replicates := Models, mean := Mean, sd := SD}, Opts) ->
    figure(fun() ->
        check_keys(Opts, [num_var_plot]),
        {interactions, Features, by_columns(mean, Mean), by_columns(sd, SD), Models, int(num_var_plot, maps:get(num_var_plot, Opts, 20))}
    end).

partial_dependence_figure(Values, [{_, _} | _] = Averages, Feature, Opts) ->
    figure(fun() ->
        check_keys(Opts, [conf_level]),
        lists:all(fun({_, A}) -> length(A) =:= length(Values) end, Averages) orelse invalid("there must be a list of averages per value"),
        {multiclass_partial_dependence, doubles(values, Values), << <<(by_columns(averages, A))/binary>> || {_, A} <- Averages >>,
         number(conf_level, maps:get(conf_level, Opts, 0.95)), text(Feature), [text(Class) || {Class, _} <- Averages]}
    end);
partial_dependence_figure(Values, Averages, Feature, Opts) ->
    figure(fun() ->
        check_keys(Opts, [conf_level, classification]),
        length(Values) =:= length(Averages) orelse invalid("there must be a list of averages per value"),
        {partial_dependence, doubles(values, Values), by_columns(averages, Averages), number(conf_level, maps:get(conf_level, Opts, 0.95)), text(Feature),
         maps:get(classification, Opts, false) =:= true}
    end).

-doc "The errors of models by their number of trees: of `rmse_by_num_trees/3`.".
-spec plot_rmse_by_num_trees(map()) -> result(figure()).
plot_rmse_by_num_trees(#{tree_counts := Counts, in_sample := InSample, rmse := RMSE}) ->
    figure(fun() -> {rmse_by_num_trees, int32s(tree_counts, Counts), doubles(rmse, lists:append(RMSE)), InSample} end).

-doc """
The fits of the permuted models and that of the model itself: of `cov_importance_test/3`. Options: `num_rows` (of the data; required), `classification`
and `title`. For a test of more than two classes `multiclass => true` and for one of an ordinal response `ordinal => true`, which need no `num_rows`.
""".
-spec plot_cov_importance_test(map(), options()) -> result(figure()).
plot_cov_importance_test(#{fit := Fit, permuted_fits := Fits, p_value := P}, #{multiclass := true} = Opts) ->
    figure(fun() ->
        check_keys(Opts, [multiclass, num_rows, title]),
        {multiclass_permutation_test, Fit, doubles(permuted_fits, Fits), P,
         text(maps:get(title, Opts, <<"bartMachine omnibus test for covariate importance (multiclass)">>))}
    end);
plot_cov_importance_test(#{fit := Fit, permuted_fits := Fits, p_value := P}, #{ordinal := true} = Opts) ->
    figure(fun() ->
        check_keys(Opts, [ordinal, num_rows, title]),
        {ordinal_permutation_test, Fit, doubles(permuted_fits, Fits), P, text(maps:get(title, Opts, <<"bartMachine omnibus test for covariate importance">>))}
    end);
plot_cov_importance_test(#{fit := Fit, permuted_fits := Fits, p_value := P}, Opts) ->
    figure(fun() ->
        check_keys(Opts, [num_rows, classification, title, multiclass, ordinal]),
        {permutation_test, Fit, doubles(permuted_fits, Fits), P, maps:get(classification, Opts, false) =:= true,
         int(num_rows, maps:get(num_rows, Opts, undefined)), text(maps:get(title, Opts, <<"bartMachine omnibus test for covariate importance">>))}
    end).

-doc "The local and the global procedures of a variable selection, in two panels, for the `num_var_plot` most used features: of `var_selection_by_permute/3`.".
-spec plot_var_selection_by_permute(map(), options()) -> result(figure()).
plot_var_selection_by_permute(#{features := Features, inclusion := Inclusion, chosen := Chosen, local_cutoffs := Local, global_max_cutoff := Max,
                          global_se_cutoffs := SE}, Opts) ->
    figure(fun() ->
        check_keys(Opts, [num_var_plot]),
        {variable_selection, Features, doubles(inclusion, Inclusion), int32s(chosen, lists:append(Chosen)), doubles(local_cutoffs, Local),
         case Max of infinity -> 1.0e308; _ -> number(global_max_cutoff, Max) end, doubles(global_se_cutoffs, SE),
         int(num_var_plot, maps:get(num_var_plot, Opts, length(Features)))}
    end).

figure(Arguments) ->
    guarded(fun() ->
        case bartmachine_nif:plot(Arguments()) of
            {ok, Ref} -> {ok, {bartmachine_figure, Ref}};
            Error -> Error
        end
    end).

-doc """
A PNG file of a figure. Options: `width` (800), `height` (600), `scale` (1; 2 for screens of high density) and `compress` (`true`: with zlib, which
gives a file a tenth of the size; `false`: as the engine writes it).
""".
-spec figure_png(figure(), options()) -> result(binary()).
figure_png({bartmachine_figure, Ref} = Figure, Opts) ->
    guarded(fun() ->
        {W, H, Scale} = size_of(Opts, [compress]),
        case maps:get(compress, Opts, true) of
            false -> bartmachine_nif:figure(Ref, png, W, H, Scale);
            _ ->
                case figure_rgba(Figure, maps:without([compress], Opts)) of
                    {ok, Pixels} -> {ok, png(Pixels, W, H)};
                    Error -> Error
                end
        end
    end).

-doc "The pixels of a figure: `width * height` times red, green, blue and alpha, row by row from the top. Options: `width`, `height`, `scale`.".
-spec figure_rgba(figure(), options()) -> result(binary()).
figure_rgba({bartmachine_figure, Ref}, Opts) ->
    guarded(fun() -> {W, H, Scale} = size_of(Opts, []), bartmachine_nif:figure(Ref, rgba, W, H, Scale) end).

-doc "The description of a figure in JSON, for a program that draws it itself; its format is in `bindings/plot/README.md` of the repository.".
-spec figure_json(figure()) -> result(binary()).
figure_json({bartmachine_figure, Ref}) -> guarded(fun() -> bartmachine_nif:figure(Ref, json, 1, 1, 1.0) end).

-doc "The Shapiro-Wilk test of normality of 3 to 5000 numbers, as R's `shapiro.test()`: `{W, PValue}`.".
-spec shapiro_wilk([number()]) -> result({float(), float()}).
shapiro_wilk(X) -> guarded(fun() -> bartmachine_nif:shapiro_wilk(doubles(x, X)) end).

size_of(Opts, More) ->
    check_keys(Opts, [width, height, scale | More]),
    {int(width, maps:get(width, Opts, 800)), int(height, maps:get(height, Opts, 600)), float(number(scale, maps:get(scale, Opts, 1)))}.

%% A PNG file of RGBA pixels, compressed
png(Pixels, W, H) ->
    Row = 4 * W,
    Rows = << <<0, Line/binary>> || <<Line:Row/binary>> <= Pixels >>,
    Chunk = fun(Type, Data) -> <<(byte_size(Data)):32, Type/binary, Data/binary, (erlang:crc32([Type, Data])):32>> end,
    <<137, "PNG\r\n", 26, "\n", (Chunk(<<"IHDR">>, <<W:32, H:32, 8, 6, 0, 0, 0>>))/binary, (Chunk(<<"IDAT">>, zlib:compress(Rows)))/binary,
      (Chunk(<<"IEND">>, <<>>))/binary>>.

%% ---- arguments ------------------------------------------------------------------------------------------------------------------------

%% Wrong arguments are thrown as {invalid, Message} below and become {error, {invalid, Message}} here. A NIF answers badarg only to what this module
%% should not have passed on.
guarded(Call) ->
    try Call()
    catch
        throw:{invalid, Message} -> {error, {invalid, iolist_to_binary(Message)}};
        error:badarg -> {error, {invalid, <<"an argument has the wrong type or size">>}};
        error:{badkey, Key} -> {error, {invalid, iolist_to_binary(io_lib:format("the argument lacks ~tp", [Key]))}};
        error:function_clause -> {error, {invalid, <<"an argument has the wrong type">>}};
        error:{badmatch, {error, _} = Error} -> Error
    end.

-spec invalid(iodata()) -> no_return().
invalid(Message) -> throw({invalid, Message}).

check_keys(Opts, Allowed) when is_map(Opts) ->
    case maps:keys(Opts) -- Allowed of
        [] -> ok;
        [Key | _] -> invalid(io_lib:format("there is no option ~tp", [Key]))
    end;
check_keys(_, _) -> invalid("the options must be a map").

flag(Name, Opts, Default) ->
    case maps:get(Name, Opts, Default) of
        B when is_boolean(B) -> B;
        _ -> invalid(io_lib:format("~s must be true or false", [Name]))
    end.

%% ---- R's messages (to the standard output) and warnings (by logger), with verbose => true

verbose(Opts) -> flag(verbose, Opts, false).

message({ok, Text}) -> io:put_chars(Text), true;
message(Error) -> throw_error(Error).

warning({ok, <<>>}) -> true;
warning({ok, Text}) -> logger:warning("~ts", [string:trim(Text, trailing, "\n")]), true;
warning(Error) -> throw_error(Error).

warn_new_data(Ref, Columns, N) -> warning(bartmachine_nif:new_data_warning(Ref, Columns, N)).

%% always, whatever verbose is: a covariate has the name of a column that the model adds, and so another one in the trees
fit_warning(Ref) -> warning(bartmachine_nif:fit_warning(Ref)).

%% the options of a call that only gives a text
quiet(Opts) -> maps:without([progress], Opts).

ref({bartmachine_model, Ref, _, _}) -> Ref;
ref(_) -> invalid("this is not a model").

text(Name) when is_binary(Name) ->
    binary:match(Name, <<0>>) =:= nomatch orelse invalid("a name has a zero byte"),
    Name;
text(Name) when is_atom(Name) -> text(atom_to_binary(Name, utf8));
text(_) -> invalid("names must be binaries or atoms").

int(_, V) when is_integer(V), V >= -2147483648, V =< 2147483647 -> V;
int(Name, _) -> invalid(io_lib:format("~s must be an integer that fits into 32 bits", [Name])).

number(_, V) when is_number(V) -> V;
number(Name, _) -> invalid(io_lib:format("~s must be a number", [Name])).

nan() -> <<16#7FF8000000000000:64/native>>.

double(_, V) when is_float(V) -> <<V:64/float-native>>;
double(Name, V) when is_integer(V) ->
    try <<(float(V)):64/float-native>> catch error:_ -> invalid(io_lib:format("a number of ~s is too large", [Name])) end;
double(_, V) when ?MISSING(V) -> nan();
double(_, infinity) -> <<16#7FF0000000000000:64/native>>;
double(_, neg_infinity) -> <<16#FFF0000000000000:64/native>>;
double(Name, _) -> invalid(io_lib:format("~s must be numbers", [Name])).

doubles(Name, Values) when is_list(Values) -> << <<(double(Name, V))/binary>> || V <- Values >>;
doubles(Name, _) -> invalid(io_lib:format("~s must be a list", [Name])).

int32s(Name, Values) when is_list(Values) -> << <<(int(Name, V)):32/signed-native>> || V <- Values >>;
int32s(Name, _) -> invalid(io_lib:format("~s must be a list", [Name])).

flags(Name, Values) ->
    is_list(Values) andalso lists:all(fun is_boolean/1, Values) orelse invalid(io_lib:format("~s must be a list of true and false", [Name])),
    int32s(Name, [case V of true -> 1; false -> 0 end || V <- Values]).

%% a list of rows as the bytes of a matrix that is stored column by column
by_columns(Name, Rows) -> doubles(Name, lists:append(transpose(Rows))).

%% The table of the NIF: {Columns, NumRows, Names}
table(X) when is_map(X) -> table(lists:keysort(1, [{text(Name), Values} || {Name, Values} <- maps:to_list(X)]));
table(X) when is_list(X), X =/= [] ->
    Columns = [case Column of
                   {Name, Values} when is_list(Values) -> column(text(Name), Values);
                   _ -> invalid("a table is a list of {Name, Values}, or a map")
               end || Column <- X],
    Names = [element(1, C) || C <- Columns],
    length(lists:usort(Names)) =:= length(Names) orelse invalid("two columns of the data have the same name"),
    case lists:usort([length(Values) || {_, Values} <- X]) of
        [N] when N > 0 -> {Columns, N, Names};
        [0] -> invalid("a table must have rows");
        _ -> invalid("the columns of the data have different lengths")
    end;
table(_) -> invalid("a table is a list of {Name, Values} that is not empty, or a map").

column(Name, Values) ->
    Given = [V || V <- Values, not ?MISSING(V)],
    case lists:all(fun(V) -> is_number(V) orelse V =:= infinity orelse V =:= neg_infinity end, Given) of
        true -> {Name, numbers, doubles(Name, Values)};  % also if everything is missing
        false ->
            kind(Given, none),  % stops if numbers and texts are mixed
            Texts = [case ?MISSING(V) of true -> missing; false -> text(V) end || V <- Values],
            Levels = lists:usort([T || T <- Texts, T =/= missing]),  % binaries are in the order of their bytes
            Codes = maps:from_list(lists:zip(Levels, lists:seq(0, length(Levels) - 1))),
            {Name, factor, << <<(maps:get(T, Codes, -1)):32/signed-native>> || T <- Texts >>, Levels}
    end.

kind([], Kind) -> Kind;
kind([V | Rest], Kind) when ?MISSING(V) -> kind(Rest, Kind);
kind([V | Rest], Kind) when is_number(V), Kind =/= factor -> kind(Rest, numbers);
kind([V | Rest], Kind) when is_binary(V) orelse is_atom(V), Kind =/= numbers -> kind(Rest, factor);
kind(_, _) -> invalid("a column must have numbers only, or binaries and atoms only").

%% New data in the form of the training data: a column in which everything is missing, numbers for table/1, is a factor if it was one
table_for(Model, X) ->
    {ok, #{columns := Training}} = info(Model),
    as_in_training(Training, table(X)).

as_in_training(Training, {Columns, N, Names}) ->
    Missing = binary:copy(nan(), N),
    {[case Column of
          {Name, numbers, Missing} ->
              case lists:keyfind(Name, 1, Training) of
                  {Name, [_ | _]} -> {Name, factor, binary:copy(<<-1:32/signed-native>>, N), []};
                  _ -> Column
              end;
          _ -> Column
      end || Column <- Columns], N, Names}.

%% The same for a model of bart_machine_extended/3 or bart_machine_ordinal/4. Its trees have the columns but for those of the linear part (numbers) and of the random intercepts
%% (a factor); they are asked for only where a column has nothing but missing values
extended_table(Model, X) ->
    {Columns, N, _} = Table = table(X),
    Missing = binary:copy(nan(), N),
    case [Name || {Name, numbers, Values} <- Columns, Values =:= Missing] of
        [] -> Table;
        _ ->
            {ok, Trees} = extended_trees(Model),
            {ok, #{columns := Training}} = info(Trees),
            {ok, #{random_intercepts := Groups}} = extended_info(Model),
            as_in_training([{Groups, [Groups]} || is_binary(Groups)] ++ Training, Table)
    end.

%% The response: {Binary, Classification, Classes}
response(Y, Target) when is_list(Y), Y =/= [] ->
    case kind(Y, none) of
        numbers when Target =:= undefined ->
            lists:all(fun is_number/1, Y) orelse invalid("the response has missing values"),
            {doubles(response, Y), false, undefined};
        numbers -> invalid("a response of numbers has no target class; for classification give binaries or atoms");
        _ ->
            lists:any(fun(V) -> is_number(V) end, Y) andalso invalid("the response must be numbers only, or binaries and atoms only"),
            {Other, Chosen} = case lists:usort(fun(A, B) -> text(A) =< text(B) end, Y) of
                                  [A, B] when Target =:= undefined; Target =:= B -> {A, B};
                                  [A, B] when Target =:= A -> {B, A};
                                  [_, _] -> invalid(io_lib:format("no row has the class ~tp", [Target]));
                                  Labels -> invalid(io_lib:format("classification needs two classes, and the response has ~b", [length(Labels)]))
                              end,
            {<< <<(case V =:= Chosen of true -> 1.0; false -> 0.0 end):64/float-native>> || V <- Y >>, true, {Other, Chosen}}
    end;
response(_, _) -> invalid("the response must be a list that is not empty").

position(Name, Names) ->
    case index_of(text(Name), Names) of
        undefined -> invalid(["the data have no column \"", text(Name), "\""]);
        I -> I
    end.

index_of(Name, Names) -> index_of(Name, Names, 0).
index_of(_, [], _) -> undefined;
index_of(Name, [Name | _], I) -> I;
index_of(Name, [_ | Rest], I) -> index_of(Name, Rest, I + 1).

%% The data, the response and the options of the functions that build models
problem(X, Y, Opts, More) ->
    is_map(Opts) orelse invalid("the options must be a map"),
    Defaults = default_options(),
    check_keys(Opts, maps:keys(Defaults) ++ ?CALL ++ More),
    {_, N, Names} = Table = table(X),
    {YBin, Classification, _} = Response = response(Y, maps:get(target, Opts, undefined)),
    byte_size(YBin) =:= 8 * N orelse invalid(io_lib:format("the response has ~b rows and the data have ~b", [byte_size(YBin) div 8, N])),
    {Table, Response, engine_options(Opts, Names, Classification, [])}.

%% The options of the NIF. Added: the columns that a model built on the fits adds after those of the table, which interaction groups may name.
engine_options(Opts, Names, Classification, Added) ->
    Defaults = default_options(),
    Options = maps:merge(Defaults, maps:with(maps:keys(Defaults), Opts)),
    Weights = case maps:get(cov_prior_vec, Options) of
                  undefined -> undefined;
                  W when is_list(W), length(W) =:= length(Names) -> doubles(cov_prior_vec, W);
                  _ -> invalid(io_lib:format("cov_prior_vec must have a weight for each of the ~b columns", [length(Names)]))
              end,
    Groups = maps:get(interaction_constraints, Options),
    is_list(Groups) andalso lists:all(fun is_list/1, Groups) orelse invalid("interaction_constraints must be groups of names, such as [[x1], [x2, x3]]"),
    All = Names ++ Added,  % a name that is in both is the covariate; the added column then has its number
    Member = fun(I) when is_integer(I) -> I >= 1 andalso I =< length(All) orelse invalid(io_lib:format("interaction_constraints: there is no column ~b", [I])), I - 1;
                (Name) -> position(Name, All)
             end,
    Members = [[Member(Column) || Column <- Group] || Group <- Groups],
    Starts = lists:foldl(fun(Group, [Last | _] = Acc) -> [Last + length(Group) | Acc] end, [0], Members),
    Steps = case maps:get(mh_prob_steps, Options) of
                [A, B, C] -> {A, B, C};
                {_, _, _} = T -> T;
                _ -> invalid("mh_prob_steps must have three probabilities")
            end,
    Options#{classification => Classification, error_prior => error_prior(maps:get(error_prior, Options)), cov_prior_vec => Weights, mh_prob_steps => Steps,
             interaction_constraints => {int32s(groups, lists:reverse(Starts)), int32s(groups, lists:append(Members))}}.

%% the parts in the order of C, NaN for one that is not given
error_prior(undefined) -> undefined;
error_prior(Given) when is_map(Given) ->
    Parts = [nu, q, mean_scale, max_clusters, power, concentration],
    [invalid(io_lib:format("error_prior has some of the parts ~s; it has ~p", [lists:join(", ", [atom_to_list(P) || P <- Parts]), Key])) || Key <- maps:keys(Given) -- Parts],
    << <<(case Given of #{Part := V} -> double(error_prior, number(Part, V)); _ -> nan() end)/binary>> || Part <- Parts >>;
error_prior(_) -> invalid("error_prior must be a map of the parts of the prior, such as #{nu => 3, q => 0.9}").

progress(#{progress := Pid}) when is_pid(Pid) -> {Pid, self()};
progress(#{progress := _}) -> invalid("progress must be a process");
progress(_) -> undefined.

%% the flag that is raised when this process dies while the engine works for it
caller_flag() ->
    {ok, Flag} = bartmachine_nif:stop_new(),
    Flag.

user_flag(#{stop := {bartmachine_stop, Ref}}) -> Ref;
user_flag(#{stop := _}) -> invalid("stop must be made by new_stop/0");
user_flag(_) -> undefined.

study(What, {{Columns, N, _}, {YBin, _, _}, Options}, Opts) ->
    bartmachine_nif:study(What, Columns, N, YBin, Options, progress_or_background(Opts), caller_flag(), user_flag(Opts)).

features_of(Problem, Opts) ->
    {ok, Names} = study(feature_names, Problem, maps:without([progress], Opts)),
    binary:split(Names, <<0>>, [global, trim_all]).

at_rows({bartmachine_model, Ref, _, Threads} = Model, What, X, Opts, More) ->
    check_keys(Opts, [stop, verbose | More]),
    {Columns, N, _} = table_for(Model, X),
    verbose(Opts) andalso warn_new_data(Ref, Columns, N),
    case bartmachine_nif:predict(Ref, What, Columns, N, Threads, caller_flag(), user_flag(Opts)) of
        {ok, Bin} -> {ok, {Bin, N}};
        Error -> throw_error(Error)
    end;
at_rows(_, _, _, _, _) -> invalid("this is not a model").

%% leaves guarded/1 with an error of the engine
throw_error({error, _} = Error) -> error({badmatch, Error}).

%% ---- results --------------------------------------------------------------------------------------------------------------------------

floats(<<>>) -> [];
floats(<<V:64/float-native, Rest/binary>>) -> [V | floats(Rest)];
floats(<<Bits:64/native, Rest/binary>>) ->
    %% not finite, which the bit syntax does not read as a float
    V = if Bits band 16#000FFFFFFFFFFFFF =/= 0 -> nan;
           Bits band 16#8000000000000000 =/= 0 -> neg_infinity;
           true -> infinity
        end,
    [V | floats(Rest)].

ints(Bin) -> [V || <<V:32/signed-native>> <= Bin].

chunks([], _) -> [];
chunks(List, Size) ->
    {Chunk, Rest} = lists:split(Size, List),
    [Chunk | chunks(Rest, Size)].

transpose([]) -> [];
transpose([[] | _]) -> [];
transpose(Lists) -> [[hd(L) || L <- Lists] | transpose([tl(L) || L <- Lists])].

%% a matrix with NumRows rows, stored column by column, as a list of rows
rows(Bin, NumRows) -> transpose(chunks(floats(Bin), NumRows)).

intervals(Bin, N) ->
    {Lower, Upper} = lists:split(N, floats(Bin)),
    lists:zip(Lower, Upper).

%% ---- models built on the fits (bartMachine 2.3.0) ----------------------------------------------------------------------------------------

-doc """
The options of the models built on the fits, besides those of `default_options/0`, with the engine's defaults. The functions that build these
models take both in their map of options.

`conf_level` (the level of the intervals computed at fitting time, as R's), `added_weights` (`undefined`, or a prior weight per column the model
adds, which needs `cov_prior_vec`: causal `treatment` and, with a propensity score, `propensity_score`; survival and competing risks `time`;
recurrent `time`, `num_previous`, `time_since`; hurdle none; `interaction_constraints` may name these columns too, or number them after those of the table), `binary` (causal: a 0/1
response), `propensity` (causal: `true`, a propensity score is estimated and added to the covariates; `false`, none is; or a list of given scores, one per row), `overlap_rule` (`sd` or `chisq`) and
`overlap_cut` (`undefined`: 1 for `sd`, 0.05 for `chisq`), `exclude_flagged`, `event_level` (`undefined` or a binary), `num_time_points` (survival,
competing risks, recurrent events: the times of the grid; 0: every distinct time), `log_transform` (hurdle: the positive part on the log scale),
`family` (counts: `poisson` or, for counts that vary more, `negative_binomial`: the variance is mean + mean^2 / kappa), `exposure` (counts: `undefined`, 1 each, or a positive
number per row, the time or the population that the counts are of), `prior_sd` (counts: the prior standard deviation of the logarithm of the rate; `undefined`: from the
counts and `k`), `dispersion_prior` (negative binomial counts: `[A, B]`, kappa / (1 + kappa) ~ Beta(A, B)), `sparse_covariates_only` (causal: `true` is the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each. For observational studies with a numeric response and many covariates of which few are expected to matter; it
cannot be combined with `sparse => false` or `added_weights`).
""".
-spec default_wrapper_options() -> options().
default_wrapper_options() -> (maps:remove(propensity_scores, bartmachine_nif:default_wrapper_options()))#{propensity => true}.

-doc """
Individual and average treatment effects (R's `bart_machine_causal()`): `Treatment` is 0 or 1 per row, `Y` the response (0 or 1 with
`binary => true`). Options: those of `default_options/0` (`sparse` is off here unless it is given) and `default_wrapper_options/0`, and `progress`, `stop` and `wait` as for `bart_machine/3`. Like every
fit it runs on a dirty CPU scheduler and ends when the caller dies; with `wait => false` it gives a build at once.

A covariate of numbers with the name of a column that the model adds (`treatment`, `propensity_score`; `time`, `num_previous`, `time_since` of the models below) is called `x_<name>` in the
trees, with a warning by `logger`, whatever `verbose` is. New data keep the name; `interaction_constraints` name the covariate by it, and the added column by its number.
""".
-spec bart_machine_causal(table(), [number()], [number()], options()) -> result(wrapper() | build()).
bart_machine_causal(X, Treatment, Y, Opts) ->
    guarded(fun() ->
        W = wrapper_settings(Opts),
        Added = case maps:get(propensity, W) of none -> [<<"treatment">>]; _ -> [<<"treatment">>, <<"propensity_score">>] end,
        fit_wrapper(X, Opts, W, Added, fun(N) -> {causal, rows_of(treatment, Treatment, N), rows_of(y, Y, N)} end)
    end).

-doc "Survival (R's `bart_machine_survival()`): `Time` positive, `Event` 1 for an event and 0 for censoring. See `bart_machine_causal/4`.".
-spec bart_machine_survival(table(), [number()], [0 | 1], options()) -> result(wrapper() | build()).
bart_machine_survival(X, Time, Event, Opts) ->
    guarded(fun() ->
        is_list(Event) andalso lists:all(fun(E) -> E =:= 0 orelse E =:= 1 end, Event)
            orelse invalid("the events of survival are 0 (censored) or 1; use bart_machine_competing_risks/4 for several causes"),
        fit_events(X, Time, Event, Opts)
    end).

-doc """
Competing risks (R's `bart_machine_competing_risks()`): `Time` positive, `Cause` 0 for censoring and 1, ..., C for the cause, each of which must
occur (C at least 2). See `bart_machine_causal/4`.
""".
-spec bart_machine_competing_risks(table(), [number()], [non_neg_integer()], options()) -> result(wrapper() | build()).
bart_machine_competing_risks(X, Time, Cause, Opts) ->
    guarded(fun() ->
        is_list(Cause) andalso lists:any(fun(C) -> is_integer(C) andalso C > 1 end, Cause)
            orelse invalid("competing risks need at least two causes (1 and 2); use bart_machine_survival/4 for one"),
        fit_events(X, Time, Cause, Opts)
    end).

fit_events(X, Time, Event, Opts) ->
    fit_wrapper(X, Opts, wrapper_settings(Opts), [<<"time">>],
                fun(N) -> length(Event) =:= N orelse invalid("there must be one event per row"), {events, rows_of(time, Time, N), int32s(event, Event)} end).

-doc """
Recurrent events (R's `bart_machine_recurrent()`): `EventTimes` has a list of event times per subject (row), increasing and not after its
`EndTime`, the end of its follow-up. See `bart_machine_causal/4`.
""".
-spec bart_machine_recurrent(table(), [[number()]], [number()], options()) -> result(wrapper() | build()).
bart_machine_recurrent(X, EventTimes, EndTime, Opts) ->
    guarded(fun() ->
        fit_wrapper(X, Opts, wrapper_settings(Opts), [<<"time">>, <<"num_previous">>, <<"time_since">>],
                    fun(N) -> {Offsets, Times, Ends} = histories(EventTimes, EndTime, N), {recurrent, Offsets, Times, Ends} end)
    end).

-doc "A hurdle model (R's `bart_machine_hurdle()`) of `Y`, which is not negative, with zeros and at least 5 positive values. See `bart_machine_causal/4`.".
-spec bart_machine_hurdle(table(), [number()], options()) -> result(wrapper() | build()).
bart_machine_hurdle(X, Y, Opts) ->
    guarded(fun() -> fit_wrapper(X, Opts, wrapper_settings(Opts), [], fun(N) -> {hurdle, rows_of(y, Y, N)} end) end).

-doc """
Poisson or negative binomial regression of the counts `Y` with log-linear BART (Murray 2021; R's `bart_machine_count()`): whole numbers, not negative and not all 0. The
logarithm of the rate is a sum of trees, and the mean of a row is its exposure times its rate. Options: `family`, `exposure`, `prior_sd`, `dispersion_prior` and `conf_level` of
`default_wrapper_options/0`, and those of `default_options/0` but `sample_k => true`, `num_warm_start`, `dispersed_starts` and those of the error variance (`q`, `nu`, `s_sq_y`,
`sig_sq_est`), which a count model does not have. See `bart_machine_causal/4`.
""".
-spec bart_machine_count(table(), [number()], options()) -> result(wrapper() | build()).
bart_machine_count(X, Y, Opts) ->
    guarded(fun() ->
        fit_wrapper(X, Opts, wrapper_settings(Opts), [], fun(N) ->
            case Opts of
                #{exposure := Exposure} when Exposure =/= undefined -> rows_of(exposure, Exposure, N);
                _ -> ok
            end,
            {count, rows_of(y, Y, N)}
        end)
    end).

wrapper_settings(Opts) ->
    is_map(Opts) orelse invalid("the options must be a map"),
    check_keys(Opts, maps:keys(default_options()) ++ maps:keys(default_wrapper_options()) ++ [wait | ?CALL]),
    W = maps:merge(default_wrapper_options(), maps:with(maps:keys(default_wrapper_options()), Opts)),
    {Propensity, Scores} = case maps:get(propensity, W) of
                               true -> {estimated, undefined};
                               false -> {none, undefined};
                               Given when is_list(Given) -> {given, Given};
                               _ -> invalid("propensity must be true, false or a list of scores")
                           end,
    lists:member(maps:get(family, W), [poisson, negative_binomial]) orelse invalid("family must be poisson or negative_binomial"),
    case maps:get(dispersion_prior, W) of [_, _] -> ok; _ -> invalid("dispersion_prior must be a list of two positive numbers") end,
    W#{propensity => Propensity, propensity_scores => Scores}.

fit_wrapper(X, Opts, W, Added, Responses) ->
    {Columns, N, Names} = table(X),
    Options = engine_options(Opts, Names, false, Added),
    WOptions = W#{conf_level => number(conf_level, maps:get(conf_level, W)),
                  added_weights => optional_doubles(added_weights, maps:get(added_weights, W)),
                  propensity_scores => optional_doubles(propensity_scores, maps:get(propensity_scores, W)),
                  sparse_covariates_only => flag(sparse_covariates_only, W, false),
                  event_level => case maps:get(event_level, W) of undefined -> undefined; L -> text(L) end,
                  exposure => optional_doubles(exposure, maps:get(exposure, W)),
                  prior_sd => case maps:get(prior_sd, W) of undefined -> undefined; S -> number(prior_sd, S) end,
                  dispersion_prior => doubles(dispersion_prior, maps:get(dispersion_prior, W))},
    Made = bartmachine_nif:fit_wrapper(length(Added), Columns, N, Responses(N), Options, WOptions, progress_or_background(Opts), caller_flag(), user_flag(Opts)),
    made(Made, Opts, fun(Ref) -> fit_warning(Ref), {bartmachine_wrapper, Ref, maps:get(num_threads, Options)} end).

optional_doubles(_, undefined) -> undefined;
optional_doubles(Name, Values) -> doubles(Name, Values).

rows_of(Name, Values, N) when is_list(Values), length(Values) =:= N -> doubles(Name, Values);
rows_of(Name, _, N) -> invalid(io_lib:format("~s must have ~b rows, as the data", [Name, N])).

histories(EventTimes, EndTime, N) ->
    is_list(EventTimes) andalso length(EventTimes) =:= N andalso lists:all(fun is_list/1, EventTimes)
        orelse invalid(io_lib:format("there must be a list of event times for each of the ~b rows", [N])),
    Offsets = lists:reverse(lists:foldl(fun(H, [Last | _] = Acc) -> [Last + length(H) | Acc] end, [0], EventTimes)),
    {int32s(offsets, Offsets), doubles(event_times, lists:append(EventTimes)), rows_of(end_time, EndTime, N)}.

-doc """
What a model built on the fits is: a map with `kind` (`causal`, `survival`, `competing_risks`, `recurrent`, `hurdle`, `count`), `roles` (its forests,
`{Role, NumTrees}`), `num_samples`, `features`, `columns`, `use_missing_data` and `event_level`.
""".
-spec wrapper_info(wrapper()) -> result(map()).
wrapper_info({bartmachine_wrapper, Ref, _}) -> guarded(fun() -> {ok, bartmachine_nif:wrapper_info(Ref)} end);
wrapper_info(_) -> {error, {invalid, <<"this is not a model built on the fits">>}}.

-doc """
The kind of a model: `regression`, `classification`, `causal`, `survival`, `competing_risks`, `recurrent`, `hurdle`, `count`, `multiclass_sequential`,
`multiclass_probit_independent`, `multiclass_probit`, `multiclass_logit`, `linear_part`, `random_intercepts`, `ordinal`, `heteroskedastic`, `censored`, `log_response`, `quantile`, `nonparametric_errors` or `bcf`.
""".
-spec kind(model() | wrapper() | multiclass() | extended() | bcf()) -> atom().
kind({bartmachine_wrapper, _, _} = W) -> {ok, #{kind := Kind}} = wrapper_info(W), Kind;
kind({bartmachine_multiclass, _, _} = M) -> {ok, #{kind := Kind}} = multiclass_info(M), Kind;
kind({bartmachine_extended, _, _} = M) -> {ok, #{kind := Kind}} = extended_info(M), Kind;
kind({bartmachine_bcf, _, _}) -> bcf;
kind(Model) ->
    case info(Model) of
        {ok, #{classification := true}} -> classification;
        {ok, _} -> regression
    end.

-doc "The kind of model in the bytes of a model file, as `kind/1` names it.".
-spec kind_of(binary()) -> result(atom()).
kind_of(Bin) when is_binary(Bin) -> guarded(fun() -> bartmachine_nif:kind_of(Bin) end);
kind_of(_) -> {error, {invalid, <<"the bytes of a model must be a binary">>}}.

-doc "A model of any kind from the bytes of a file (`to_binary/1`), as `kind_of/1` tells it.".
-spec from_binary(binary()) -> result(model() | wrapper() | multiclass() | extended() | bcf()).
from_binary(Bin) ->
    Made = fun(Tag, Deserialize) ->
               guarded(fun() ->
                   case Deserialize(Bin) of
                       {ok, Ref} -> {ok, {Tag, Ref, default_threads()}};
                       Error -> Error
                   end
               end)
           end,
    case kind_of(Bin) of
        {ok, Kind} when Kind =:= regression; Kind =:= classification ->
            guarded(fun() ->
                {ok, Ref} = bartmachine_nif:deserialize(Bin),
                Classes = case bartmachine_nif:info(Ref) of
                              #{labels := [Target, Other]} -> {Other, Target};
                              _ -> undefined
                          end,
                {ok, {bartmachine_model, Ref, Classes, default_threads()}}
            end);
        {ok, Kind} when Kind =:= multiclass_sequential; Kind =:= multiclass_probit_independent; Kind =:= multiclass_probit; Kind =:= multiclass_logit ->
            Made(bartmachine_multiclass, fun bartmachine_nif:multiclass_deserialize/1);
        {ok, bcf} -> Made(bartmachine_bcf, fun bartmachine_nif:bcf_deserialize/1);
        {ok, Kind} when Kind =:= linear_part; Kind =:= random_intercepts; Kind =:= ordinal; Kind =:= heteroskedastic; Kind =:= censored;
                        Kind =:= log_response; Kind =:= quantile; Kind =:= nonparametric_errors ->
            Made(bartmachine_extended, fun bartmachine_nif:extended_deserialize/1);
        {ok, _} -> Made(bartmachine_wrapper, fun bartmachine_nif:wrapper_deserialize/1);
        Error -> Error
    end.

-doc "R's `bart_machine_load()`: reads a model of any kind that `bart_machine_save/2` wrote, in Erlang or another language; see `from_binary/1`.".
-spec bart_machine_load(file:name_all()) -> {ok, model() | wrapper() | multiclass() | extended() | bcf()} | {error, reason() | file:posix()}.
bart_machine_load(Path) ->
    case file:read_file(Path) of
        {ok, Bin} -> from_binary(Bin);
        Error -> Error
    end.


wrapper_values(W) -> wrapper_call(W, summary, #{}, []).

-doc """
What only fitting gives, at the training rows (survival and recurrent events: the person-time records, whose `record_subject` is the training row
from 1 and `record_time` the position in the grid of times from 1); empty for a model from a file.
""".
-spec fit_results(wrapper()) -> result(results()).
fit_results(W) -> subjects_from_one(wrapper_call(W, fit_results, #{}, [])).

causal_predict(W, X, Opts) ->
    wrapper_call(W, fun(Training) ->
        {Columns, N, _} = table_for_columns(Training, X),
        Scores = case maps:get(new_propensity, Opts, undefined) of undefined -> undefined; S -> rows_of(new_propensity, S, N) end,
        {causal_effects, Columns, N, Scores, number(conf_level, maps:get(conf_level, Opts, 0.95))}
    end, Opts, [conf_level, new_propensity]).

survival_predict(W, X, Opts) ->
    wrapper_call(W, fun(Training) ->
        {Columns, N, _} = table_for_columns(Training, X),
        Horizon = case maps:get(rmst_horizon, Opts, undefined) of undefined -> nan; H -> number(rmst_horizon, H) end,
        {event_curves, Columns, N, Horizon, number(conf_level, maps:get(conf_level, Opts, 0.95))}
    end, Opts, [rmst_horizon, conf_level]).

-doc """
Survival and competing risks: the ratio of the average hazards of the option `event` (1) over the rows of `X1` and over those of `X0` at each time
of the grid and of their sums (last): `mean`, `median`, `lower`, `upper`. Options: `event`, `conf_level` (0.95), `stop`.
""".
-spec bart_machine_hazard_ratio(wrapper(), table(), table(), options()) -> result(results()).
bart_machine_hazard_ratio(W, X1, X0, Opts) ->
    wrapper_call(W, fun(Training) ->
        {Columns1, N1, _} = table_for_columns(Training, X1),
        {Columns0, N0, _} = table_for_columns(Training, X0),
        {hazard_ratio, Columns1, N1, Columns0, N0, int(event, maps:get(event, Opts, 1)), number(conf_level, maps:get(conf_level, Opts, 0.95))}
    end, Opts, [event, conf_level]).

-doc """
The options of multiclass classification, besides those of `default_options/0`, with the engine's defaults: `multiclass_method` (`probit_independent`, the
multinomial probit with independent utilities and R's default; `probit`, with correlated utilities; `logit`, multinomial logistic
regression (Murray 2021), without `sample_k => true`, `num_warm_start` and `dispersed_starts`; `sequential`, K - 1 binary models),
`class_order` (sequential: the classes in the order of the binary models, all or all but the last; `undefined`: their sorted order),
`reference_class` (probit: the class whose utility is 0; `undefined`: the last), `gamma_variance`, `phi_df`, `phi_scale` (probit: the prior of
the covariance; `undefined`: the engine's defaults) and `num_mc` (probit: the normal vectors of the simulated probabilities of predictions).
""".
-spec default_multiclass_options() -> options().
default_multiclass_options() ->
    #{method := Method} = Defaults = bartmachine_nif:default_multiclass_options(),
    (maps:remove(method, Defaults))#{multiclass_method => Method}.

-doc """
A model of `Y`, three or more classes (binaries or atoms, sorted by their texts' bytes), at the rows of `X`. `bart_machine/3` makes one when `Y` has more
than two classes, as R's `bartMachine()` does. Options: those of `default_options/0` and `default_multiclass_options/0`, and `progress`,
`stop` and `wait` (`false` gives a build at once, as for `bart_machine/3`). The file holds the class labels (as binaries), so a model from a file has them.
""".
-spec bart_machine_multiclass(table(), [binary() | atom()], options()) -> result(multiclass() | build()).
bart_machine_multiclass(X, Y, Opts) ->
    guarded(fun() ->
        multiclass_problem(X, Y, Opts, [wait], fun(Call, _, Threads) ->
            verbose(Opts) andalso message(Call(fit_messages)),
            made(Call(fit), Opts, fun(Ref) -> {bartmachine_multiclass, Ref, Threads} end)
        end)
    end).

%% Use(Call, NumRows, Threads) with Call(What) the NIF for this problem; More: options of the calling function
multiclass_problem(X, Y, Opts, More, Use) ->
    is_map(Opts) orelse invalid("the options must be a map"),
    check_keys(Opts, maps:keys(default_options()) ++ maps:keys(default_multiclass_options()) ++ ?CALL ++ More),
    {Columns, N, Names} = table(X),
    is_list(Y) andalso length(Y) =:= N orelse invalid(io_lib:format("the response must have ~b rows, as the data", [N])),
    Texts = [case ?MISSING(V) orelse is_number(V) of
                 true -> invalid("the classes must be binaries or atoms, without missing values");
                 false -> text(V)
             end || V <- Y],
    Classes = lists:usort(Texts),
    Code = fun(C) -> case index_of(text(C), Classes) of undefined -> invalid(["there is no class \"", text(C), "\""]); I -> I end end,
    M = maps:merge(default_multiclass_options(), maps:with(maps:keys(default_multiclass_options()), Opts)),
    MOptions = M#{method => maps:get(multiclass_method, M), class_order => case maps:get(class_order, M) of undefined -> undefined; Order -> int32s(class_order, [Code(C) || C <- Order]) end,
                  reference_class => case maps:get(reference_class, M) of undefined -> undefined; R -> Code(R) end,
                  gamma_variance => number(gamma_variance, maps:get(gamma_variance, M)),
                  num_mc => int(num_mc, maps:get(num_mc, M))},
    Options = engine_options(Opts, Names, false, []),
    Codes = int32s(classes, [Code(T) || T <- Texts]),
    Call = fun(What) ->
               bartmachine_nif:fit_multiclass(What, Columns, N, Codes, Classes, Options, MOptions, progress_or_background(Opts), caller_flag(), user_flag(Opts))
           end,
    Use(Call, N, maps:get(num_threads, Options)).

-doc """
What a multiclass model is: a map with `kind`, `method`, `classes` (sorted; the order of the columns of the probabilities), `class_order` (the
class of every forest and then the last), `reference_class` (probit, else `undefined`), `num_samples`, `num_trees` (of every forest), `features`
and `columns`.
""".
-spec multiclass_info(multiclass()) -> result(map()).
multiclass_info({bartmachine_multiclass, Ref, _}) -> guarded(fun() -> {ok, bartmachine_nif:multiclass_info(Ref)} end);
multiclass_info(_) -> {error, {invalid, <<"this is not a multiclass model">>}}.

%% Use(Mean, Draws): a list per row of a probability per class, and a list per row of a list per posterior draw of a probability per class
multiclass_probabilities(M, X, Opts, Use) ->
    multiclass_call(M, X, Opts, [], fun(Columns, N) -> {probabilities, Columns, N} end,
                    fun({Mean, Draws}, N, S, _) ->
                        Use(rows(Mean, N), [transpose(chunks(Row, S)) || Row <- transpose(chunks(floats(Draws), N))])
                    end).

multiclass_intervals(M, X, Opts) ->
    multiclass_call(M, X, Opts, [conf_level], fun(Columns, N) -> {credible_intervals, Columns, N, number(conf_level, maps:get(conf_level, Opts, 0.95))} end,
                    fun(Bin, N, _, _) ->
                        %% rows x 2 x classes, the row fastest
                        Classes = chunks(floats(Bin), 2 * N),
                        PerClass = [begin {L, U} = lists:split(N, C), lists:zip(L, U) end || C <- Classes],
                        transpose(PerClass)
                    end).

-doc """
What fitting a multiclass model gives (nothing for a model from a file): `p_hat_train` (a list per row), `counts`, `misclassified`, `brier`,
`log_loss`, the numbers of leaves and, for the probit, `sigma22`.
""".
-spec multiclass_fit_results(multiclass()) -> result(results()).
multiclass_fit_results({bartmachine_multiclass, Ref, Threads}) ->
    guarded(fun() ->
        case bartmachine_nif:multiclass_call(Ref, fit_results, Threads, caller_flag(), undefined) of
            {ok, Items} -> {ok, maps:from_list([{binary_to_atom(Name, utf8), result_value(Dims, Bin)} || {Name, Dims, Bin} <- Items])};
            Error -> Error
        end
    end);
multiclass_fit_results(_) -> {error, {invalid, <<"this is not a multiclass model">>}}.

-doc "The errors of class probabilities (a list per row, as `predict/3` gives them) for the classes `Y`: `counts`, `misclassified`, `brier`, `log_loss`.".
-spec multiclass_errors(multiclass(), [binary() | atom()], [[number()]]) -> result(results()).
multiclass_errors(M, Y, Probabilities) ->
    guarded(fun() ->
        {ok, #{classes := Classes}} = multiclass_info(M),
        K = length(Classes),
        is_list(Y) andalso is_list(Probabilities) andalso length(Y) =:= length(Probabilities)
            andalso lists:all(fun(R) -> is_list(R) andalso length(R) =:= K end, Probabilities)
            orelse invalid("the probabilities must have a list per class label with a number per class"),
        Codes = [case index_of(text(C), Classes) of undefined -> invalid(["there is no class \"", text(C), "\""]); I -> I end || C <- Y],
        case bartmachine_nif:multiclass_errors(int32s(classes, Codes), by_columns(probabilities, Probabilities), K) of
            {ok, Items} -> {ok, maps:from_list([{binary_to_atom(Name, utf8), result_value(Dims, Bin)} || {Name, Dims, Bin} <- Items])};
            Error -> Error
        end
    end).

-doc "Probit: the covariance of the utilities of every kept sample, a list per draw of D rows of D numbers (D = classes - 1), in the order of `class_order`.".
-spec multiclass_covariances(multiclass()) -> result([[[float()]]]).
multiclass_covariances({bartmachine_multiclass, Ref, Threads} = M) ->
    guarded(fun() ->
        {ok, #{classes := Classes}} = multiclass_info(M),
        D = length(Classes) - 1,
        case bartmachine_nif:multiclass_call(Ref, covariances, Threads, caller_flag(), undefined) of
            {ok, Bin} -> {ok, [rows(<< <<V:64/float-native>> || V <- Draw >>, D) || Draw <- chunks(floats(Bin), D * D)]};
            Error -> Error
        end
    end);
multiclass_covariances(_) -> {error, {invalid, <<"this is not a multiclass model">>}}.

-doc #{equiv => investigate_var_importance(M, #{})}.
-spec investigate_var_importance(multiclass()) -> result(map()).
investigate_var_importance(M) -> investigate_var_importance(M, #{}).

-doc """
How much the forests of a multiclass model use every feature (R's `investigate_var_importance()` of such a model, which fits no other models):
`#{features, mean, forests, by_forest}`. `by_forest` is, for every forest, the share of every feature among the splits, or with the option
`type => trees` among the uses by trees; `mean` their average, by which R sorts the features; `forests` the class of every forest, of the sequential
method followed by ` vs later`. A model from a file has it too. `plot_investigate_var_importance/2` draws it. For other models see `investigate_var_importance/3`.
""".
-spec investigate_var_importance(multiclass(), options()) -> result(#{features := [binary()], mean := [float()], forests := [binary()], by_forest := [[float()]]}).
investigate_var_importance({bartmachine_multiclass, Ref, Threads} = M, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [type]),
        {ok, #{features := Features, classes := Classes, method := Method}} = multiclass_info(M),
        case bartmachine_nif:multiclass_call(Ref, {inclusion, by_trees(Opts)}, Threads, caller_flag(), undefined) of
            {ok, Items} ->
                #{by_forest := ByForest, mean := Mean, forest_class := Forests} =
                    maps:from_list([{binary_to_atom(Name, utf8), result_value(Dims, Bin)} || {Name, Dims, Bin} <- Items]),
                Later = case Method of sequential -> <<" vs later">>; _ -> <<>> end,
                {ok, #{features => Features, mean => Mean, by_forest => ByForest,
                       forests => [<<(lists:nth(round(K) + 1, Classes))/binary, Later/binary>> || K <- Forests]}};
            Error -> Error
        end
    end);
investigate_var_importance(_, _) -> {error, {invalid, <<"this is not a multiclass model">>}}.

multiclass_call({bartmachine_multiclass, Ref, Threads} = M, X, Opts, More, What, Decode) ->
    guarded(fun() ->
        check_keys(Opts, [stop, verbose | More]),
        {ok, #{columns := Training, num_samples := S, classes := Classes}} = multiclass_info(M),
        {Columns, N, _} = table_for_columns(Training, X),
        verbose(Opts) andalso warn_new_data(Ref, Columns, N),
        case bartmachine_nif:multiclass_call(Ref, What(Columns, N), Threads, caller_flag(), user_flag(Opts)) of
            {ok, Result} -> {ok, Decode(Result, N, S, length(Classes))};
            Error -> Error
        end
    end);
multiclass_call(_, _, _, _, _, _) -> {error, {invalid, <<"this is not a multiclass model">>}}.

%% ---- models whose sampler does more than the trees (bartMachine 2.3.0) ---------------------------------------------------------------------

-define(PARTS, [linear_covariates, random_intercepts]).

-doc """
A regression or, for `Y` of two classes, a classification whose sampler does more than the trees, as R's `bartMachine()` with these arguments. At least one
of the parts must be used, or `response_transform => log`, which combines with all of them but censoring, or a `quantile`, which combines with linear covariates and random
intercepts, and they can be combined; censoring and
heteroskedastic noise need a regression. `nonparametric_errors => true` needs none of the parts either, and combines with `linear_covariates` only. The options, besides
those of `bart_machine/3`:

- `linear_covariates`: names of columns of numbers that enter linearly; the trees do not split on them;
- `random_intercepts`: the name of a factor whose levels are groups, each with an intercept of its own; the trees do not split on it either;
- `censored`: a list of `true` for each row whose response is known only to be more than `Y` (right censored), else `false`; or
- `y_upper`: the response of a row lies between `Y` and `y_upper` (equal: observed exactly; `infinity`: right censored);
- `heteroskedastic`: `true` if the standard deviation of the noise depends on the predictors, by a forest of `num_variance_trees` (50) trees;
- `variance_prior_sd`: how much that standard deviation, s(x), may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10 (1.5). With a probability of
  about 95% s(x) is a priori within a factor of exp(`variance_prior_sd`) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75. Heteroskedastic models only;
- `prob_rule_class`: of a classification, the cut-off of the confusion matrix of the summary (0.5).

`verbose` prints what R prints before it builds such a model, and `print_tree_illustrations` draws the trees of f(x), without the other parts of the model. An ordinal response has `bart_machine_ordinal/4`.
`wait => false` gives a build at once, as for `bart_machine/3`.
""".
-spec bart_machine_extended(table(), response(), options()) -> result(extended() | build()).
bart_machine_extended(X, Y, Opts) ->
    guarded(fun() ->
        {{Columns, N, _}, {YBin, _, Classes}, Options} =
            problem(X, Y, Opts, [target, censored, y_upper, heteroskedastic, num_variance_trees, variance_prior_sd, prob_rule_class, print_tree_illustrations, wait | ?PARTS]),
        is_map_key(censored, Opts) andalso is_map_key(y_upper, Opts) andalso invalid("give censored or y_upper, not both"),
        Upper = case Opts of
                    #{y_upper := U} -> #{y_upper => rows_of(y_upper, U, N)};
                    #{censored := C} when is_list(C), length(C) =:= N ->
                        lists:all(fun is_boolean/1, C) orelse invalid("censored must be true or false per row"),
                        #{y_upper => << <<(case Is of true -> double(y, infinity); false -> V end)/binary>> || {Is, V} <- lists:zip(C, doubles_of(YBin)) >>};
                    #{censored := _} -> invalid("censored must have an element per row of the data");
                    _ -> #{}
                end,
        Labels = case Classes of undefined -> #{}; {Other, Target} -> #{labels => [text(Target), text(Other)]} end,  % that of the class coded 1 first
        More = maps:from_list([{heteroskedastic, flag(heteroskedastic, Opts, false)}] ++
                              [{num_variance_trees, int(num_variance_trees, V)} || #{num_variance_trees := V} <- [Opts]] ++
                              [{variance_prior_sd, number(variance_prior_sd, V)} || #{variance_prior_sd := V} <- [Opts]] ++
                              [{prob_rule, number(prob_rule_class, V)} || #{prob_rule_class := V} <- [Opts]]),
        Extended = lists:foldl(fun maps:merge/2, parts_of(Opts), [Upper, Labels, More]),
        Integers = Classes =:= undefined andalso not is_log(Opts) andalso lists:all(fun is_integer/1, Y),  % of which R warns
        extended_model({extended, Integers}, {Columns, N}, YBin, Options, Extended, Opts)
    end).

-doc """
A model of an ordinal response, as R's `bartMachine()` of an ordered factor: `Levels` are the values of `Y` (binaries or atoms) from the lowest to the
highest, at least three, each of which occurs. A latent variable is cut at points that are drawn with the trees. The options, besides those of `bart_machine/3`:
`ordinal_link`, `probit` (the default) or `cloglog` (cumulative complementary log-log), which takes neither of the others; `linear_covariates` and
`random_intercepts` as in `bart_machine_extended/3`. `wait => false` gives a build at once, as for `bart_machine/3`.
""".
-spec bart_machine_ordinal(table(), [binary() | atom()], [binary() | atom()], options()) -> result(extended() | build()).
bart_machine_ordinal(X, Y, Levels, Opts) ->
    guarded(fun() ->
        {_, Table, Codes, Options, Extended} = ordinal_problem(X, Y, Levels, Opts, [print_tree_illustrations, wait]),
        extended_model({ordinal, false}, Table, Codes, Options, Extended, Opts)
    end).

%% The levels as texts, and the arguments of the engine; More: the names of what a function takes besides the options of the model
ordinal_problem(X, Y, Levels, Opts, More) ->
    is_map(Opts) orelse invalid("the options must be a map"),
    check_keys(Opts, maps:keys(default_options()) ++ [ordinal_link | ?PARTS] ++ ?CALL ++ More),
    {Columns, N, Names} = table(X),
    is_list(Y) andalso length(Y) =:= N orelse invalid(io_lib:format("the response must have ~b rows, as the data", [N])),
    is_list(Levels) orelse invalid("the levels must be a list"),
    Texts = [text(L) || L <- Levels],
    length(lists:usort(Texts)) =:= length(Texts) orelse invalid("the levels must be different"),
    Codes = [case index_of(V, Texts) of undefined -> invalid(["\"", V, "\" is not one of the levels"]); I -> I end || V <- [text(V) || V <- Y]],
    Extended = (parts_of(Opts))#{labels => Texts, ordinal_link => choice(ordinal_link, maps:get(ordinal_link, Opts, probit), [probit, cloglog])},
    {Texts, {Columns, N}, int32s(levels, Codes), engine_options(Opts, Names, false, []), Extended}.

parts_of(Opts) ->
    Linear = case maps:get(linear_covariates, Opts, []) of
                 L when is_list(L) -> #{linear_covariates => [text(Name) || Name <- L]};
                 _ -> invalid("linear_covariates must be a list of names")
             end,
    case maps:get(random_intercepts, Opts, undefined) of
        undefined -> Linear;
        Name -> Linear#{random_intercepts => text(Name)}
    end.

extended_model({What, Integers}, {Columns, N}, Y, Options, Extended, Opts) ->
    Draw = flag(print_tree_illustrations, Opts, false),
    verbose(Opts) andalso begin
        Target = case Extended of #{labels := [T, _]} when What =:= extended -> T; _ -> <<>> end,
        message(bartmachine_nif:fit_extended({fit_messages, What, Target, Integers}, Columns, N, Y, Options, Extended, undefined, caller_flag(), undefined))
    end,
    Threads = maps:get(num_threads, Options),
    made(bartmachine_nif:fit_extended(What, Columns, N, Y, Options, Extended, progress_or_background(Opts), caller_flag(), user_flag(Opts)), Opts, fun(Ref) ->
        Draw andalso illustrate_extended(Ref, Threads, Opts),
        {bartmachine_extended, Ref, Threads}
    end).

%% ---- Many ordinal models: what the functions with the option levels do, as R's of an ordered factor

ordinal_study(What, {_, {Columns, N}, Codes, Options, Extended}, Opts) ->
    bartmachine_nif:fit_extended({ordinal, What}, Columns, N, Codes, Options, Extended, progress_or_background(Opts), caller_flag(), user_flag(Opts)).

%% What the trees split on: linear covariates and the random intercepts are no features
ordinal_features(Problem, Opts) ->
    {ok, Names} = ordinal_study(feature_names, Problem, maps:without([progress], Opts)),
    binary:split(Names, <<0>>, [global, trim_all]).

ordinal_k_fold_cv(X, Y, Levels, Opts) ->
    guarded(fun() ->
        {Texts, {_, N}, _, _, _} = Problem = ordinal_problem(X, Y, Levels, Opts, [levels, grid, k_folds, folds_vec, loss_function]),
        Points = points_of(maps:get(grid, Opts, #{}), [k, alpha, num_trees]),
        Of = fun(Key) -> case hd(Points) of #{Key := _} -> [maps:get(Key, P) || P <- Points]; _ -> [] end end,
        What = {cross_validate, length(Points), doubles(k, Of(k)), doubles(alpha, Of(alpha)), int32s(num_trees, Of(num_trees)), folds_given(Opts, N),
                choice(loss_function, maps:get(loss_function, Opts, rps), ?LOSSES)},
        case ordinal_study(What, Problem, Opts) of
            {ok, Items} ->
                R = results_of(Items),
                K = length(Texts),
                Errors = maps:with([misclassification_error, ranked_probability_score, brier_score, log_loss, oos_error], R),
                Best = case maps:get(best, R) of [B] when is_number(B) -> round(B) + 1; _ -> undefined end,
                {ok, Errors#{predictions => beside(maps:get(phat, R), K), class => [[C + 1 || C <- whole(P)] || P <- transpose(maps:get(y_hat, R))],
                             confusion_matrix => beside(maps:get(confusion_matrix, R), K + 1), classes => Texts, points => Points,
                             folds => whole(maps:get(folds, R)), best => Best}};
            Error -> Error
        end
    end).

%% The matrices of so many columns that lie side by side in one
beside(Rows, Columns) -> transpose([chunks(Row, Columns) || Row <- Rows]).

ordinal_cv(X, Y, Levels, Opts) ->
    guarded(fun() ->
        {_, {Columns, N}, Codes, Options, Extended} = Problem = ordinal_problem(X, Y, Levels, Opts, [levels, print_tree_illustrations, wait | ?CV_OPTIONS]),
        Cv = maps:merge(#{loss => choice(loss_function, rps, ?LOSSES)}, cv_options(Opts, N)),
        Messages = fun(#{num_trees := [Trees | _], num_cuts := [Cuts | _]}) ->
                       Best = Options#{num_trees => round(Trees), num_cuts => case Cuts of nan -> 0; _ -> round(Cuts) end},
                       bartmachine_nif:fit_extended({fit_messages, ordinal, <<>>, false}, Columns, N, Codes, Best, Extended, undefined, caller_flag(), undefined)
                   end,
        Threads = maps:get(num_threads, Options),
        cv_fit(fun(What) -> ordinal_study(What, Problem, Opts) end, Cv, {fit_cv, Cv}, fun({extended, Ref}) -> {bartmachine_extended, Ref, Threads} end, Opts, Messages)
    end).

ordinal_permutation_test(X, Y, Levels, Opts) ->
    guarded(fun() ->
        Problem = ordinal_problem(X, Y, Levels, Opts, [levels, covariates, num_permutations, stop_alpha]),
        {_, _, Names} = table(X),
        Columns = int32s(covariates, [position(Name, Names) || Name <- maps:get(covariates, Opts, [])]),
        NumPermutations = int(num_permutations, maps:get(num_permutations, Opts, 100)),
        {ok, StopAfter} = permutation_stop_after(maps:get(stop_alpha, Opts, undefined), NumPermutations),
        permutations_result(ordinal_study({permutation_test, Columns, NumPermutations, StopAfter}, Problem, Opts))
    end).

ordinal_importance(X, Y, Levels, Given) ->
    guarded(fun() ->
        Opts = twenty_trees(Given),
        Problem = ordinal_problem(X, Y, Levels, Opts, [levels, num_replicates, type]),
        Models = int(num_replicates, maps:get(num_replicates, Opts, 5)),
        case ordinal_study({replicate_inclusion, Models, by_trees(Opts)}, Problem, Opts) of
            {ok, Items} -> {ok, shares_of(transpose(maps:get(inclusion, results_of(Items))), ordinal_features(Problem, Opts), Models)};
            Error -> Error
        end
    end).

ordinal_interactions(X, Y, Levels, Given) ->
    guarded(fun() ->
        Opts = twenty_trees(Given),
        Problem = ordinal_problem(X, Y, Levels, Opts, [levels, num_replicates]),
        Models = int(num_replicates, maps:get(num_replicates, Opts, 5)),
        case ordinal_study({replicate_interactions, Models}, Problem, Opts) of
            {ok, Items} -> {ok, (maps:with([mean, sd], results_of(Items)))#{features => ordinal_features(Problem, Opts), num_replicates => Models}};
            Error -> Error
        end
    end).

ordinal_selection(X, Y, Levels, Opts) ->
    guarded(fun() ->
        Problem = ordinal_problem(X, Y, Levels, options_of_models(Opts, [num_trees, alpha]), [levels, num_replicates, num_permutations]),
        {Permutations, Trees, Alpha} = selection_of(Opts),
        case ordinal_study({select_variables, int(num_replicates, maps:get(num_replicates, Opts, 10)), Permutations, Trees, Alpha}, Problem, Opts) of
            {ok, Items} ->
                #{chosen := Chosen, global_max_cutoff := [Max]} = R = results_of(Items),
                Features = ordinal_features(Problem, Opts),
                [ByLocal, ByMax, BySE] = Rules = [whole(Rule) || Rule <- transpose(Chosen)],
                Names = fun(Rule) -> [F || {F, 1} <- lists:zip(Features, Rule)] end,
                {ok, (maps:with([inclusion, local_cutoffs, global_se_cutoffs], R))#{features => Features, local => Names(ByLocal), global_max => Names(ByMax),
                                                                                   global_se => Names(BySE), chosen => Rules, global_max_cutoff => Max}};
            Error -> Error
        end
    end).

ordinal_selection_cv(X, Y, Levels, Opts) ->
    guarded(fun() ->
        {_, {_, N}, _, _, _} = Problem = ordinal_problem(X, Y, Levels, options_of_models(Opts, [num_trees, alpha]),
                                                         [levels, k_folds, folds_vec, num_replicates, num_permutations, num_trees_final]),
        Folds = folds_given(Opts, N),
        {Permutations, Trees, Alpha} = selection_of(Opts),
        What = {select_variables_cv, Folds, int(num_replicates, maps:get(num_replicates, Opts, 5)), Permutations, Trees, Alpha,
                int(num_trees_final, maps:get(num_trees_final, Opts, 50))},
        case ordinal_study(What, Problem, Opts) of
            {ok, Items} -> {ok, selected_by_cv(Items, ordinal_features(Problem, Opts))};
            Error -> Error
        end
    end).

ordinal_pd_plot({_, Ref, _} = Model, X, J, Values, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [conf_level, plot, stop, verbose]),
        Level = #{conf_level => number(conf_level, maps:get(conf_level, Opts, 0.95))},
        #{kind := Kind, labels := Labels, num_samples := S, linear_covariates := Linear} = bartmachine_nif:extended_info(Ref),
        Kind =:= ordinal orelse invalid("pd_plot is for ordinal models here: R has none for the others with additions to the sampler"),
        is_list(Values) andalso Values =/= [] orelse invalid("there are no values"),
        {ok, Trees} = extended_trees(Model),
        {ok, #{features := Features}} = info(Trees),
        Names = Features ++ Linear,
        Index = feature_index(J, Names),
        {Columns, N, _} = extended_table(Model, X),
        case extended_call(Model, {partial_dependence, Columns, N, Index, doubles(values, Values)}, maps:with([stop, verbose], Opts)) of
            {ok, #{averages := Rows, latent := Latent}} ->
                Averages = lists:zip(Labels, beside(Rows, S)),
                Made = #{values => Values, averages => Averages, latent => Latent},
                case flag(plot, Opts, true) of
                    false -> {ok, Made};
                    true ->
                        {ok, Figure} = partial_dependence_figure(Values, Averages, lists:nth(Index + 1, Names), Level),
                        {ok, Made#{figure => Figure}}
                end;
            Error -> Error
        end
    end).

%% the numbers of a binary, each as its bytes
doubles_of(Bin) -> [V || <<V:8/binary>> <= Bin].

-doc """
What a model of `bart_machine_extended/3` or `bart_machine_ordinal/4` is: a map with `kind` (`quantile`, `log_response`, `ordinal`, `nonparametric_errors`, `heteroskedastic`, `random_intercepts`, `linear_part` or `censored`, the
first that applies), `classification`, `censored`, `heteroskedastic`, `log_response` (a model of the logarithm of the response: `predict/3` is on the scale of the
response; the standard deviation of the noise, the linear part, the trees, the fitted values and the summary are on that of its logarithm), `quantile` (the probability of the quantile that the predictions are of, or `undefined`; sigma^2 of the trees is then the variance of the working
errors, not that of the noise, and there are no prediction intervals: for an interval that contains a new response with probability 0.9, build two models, of the quantiles 0.05 and
0.95), `nonparametric_errors` (the errors are a mixture: `predict/3` gives E(y | x), and the variance of the errors is where sigma^2 is for normal errors), `num_samples`, `labels` (of an ordinal model from the lowest level; of a classification the
target class first; else `[]`), `linear_covariates`, `random_intercepts` (the column of the groups, or `undefined`) and `groups`.
""".
-spec extended_info(extended()) -> result(map()).
extended_info({bartmachine_extended, Ref, _}) -> guarded(fun() -> {ok, bartmachine_nif:extended_info(Ref)} end);
extended_info(_) -> {error, {invalid, <<"this is not a model of bart_machine_extended/3 or bart_machine_ordinal/4">>}}.

extended_predict(M, X, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [conf_level, keep_draws, summarize_posterior_via, stop, verbose]),
        {Columns, N, _} = extended_table(M, X),
        case extended_call(M, {predict, Columns, N, number(conf_level, maps:get(conf_level, Opts, 0.95)), flag(keep_draws, Opts, false), summary_of(Opts)}, Opts) of
            {ok, #{class_draws := Draws, class_probs := [First | _]} = R} ->
                S = length(hd(Draws)) div length(First),
                {ok, classes_from_one(R#{class_draws => [transpose(chunks(Row, S)) || Row <- Draws]})};
            {ok, R} -> warn_unreliable_means(R, N, Opts), {ok, classes_from_one(R)};
            Error -> Error
        end
    end).

classes_from_one(#{class := Classes} = R) -> R#{class => [C + 1 || C <- whole(Classes)]};
classes_from_one(R) -> R.

extended_class(M, X, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [prob_rule_class, stop, verbose]),
        ProbRule = number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5)),
        {ok, #{labels := Labels, classification := Classification}} = extended_info(M),
        Labels =/= [] orelse invalid("a regression model has no classes"),
        {ok, #{mean := Mean} = R} = extended_predict(M, X, maps:remove(prob_rule_class, Opts)),
        {ok, case Classification of
                 true -> [Target, Other] = Labels, [case P > ProbRule of true -> Target; false -> Other end || P <- Mean];
                 false -> [lists:nth(C, Labels) || C <- maps:get(class, R)]
             end}
    end).

-doc #{equiv => bart_machine_get_sd_posterior(Model, NewData, #{})}.
-spec bart_machine_get_sd_posterior(extended(), table()) -> result([[float()]]).
bart_machine_get_sd_posterior(Model, NewData) -> bart_machine_get_sd_posterior(Model, NewData, #{}).

-doc """
R's `bart_machine_get_sd_posterior()`: the posterior draws of the standard deviation of the noise, for every row of `NewData` the list of its draws, whose mean is
R's `sd_hat`. Only for a model of `bart_machine_extended/3` with `heteroskedastic => true`. Options: `stop`, `verbose`.

This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
largest and median posterior mean of it over the training rows.
""".
-spec bart_machine_get_sd_posterior(extended(), table(), options()) -> result([[float()]]).
bart_machine_get_sd_posterior(Model, NewData, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [stop, verbose]),
        case Model of
            {bartmachine_extended, _, _} -> {ok, #{heteroskedastic := Is}} = extended_info(Model);
            _ -> Is = false
        end,
        Is orelse invalid("This model was not built with heteroskedastic => true."),
        {ok, #{sd_draws := Draws}} = predict(Model, NewData, Opts#{keep_draws => true}),
        {ok, Draws}
    end).

-doc """
R's `get_linear_part()`: the posterior draws of what the model has besides its trees: `beta` (a list per draw of a coefficient per linear covariate, per unit of
each), `random_intercepts` (a list per draw of an intercept per group) and `tau_sq` (the variance of the intercepts), on the scale of the response (of the probit
for classes). An error if the model has neither.
""".
-spec get_linear_part(extended()) -> result(results()).
get_linear_part(M) -> guarded(fun() -> extended_call(M, linear_part, #{}) end).

-doc "R's `get_cutpoints()`: the draws of the cut points of the latent variable of an ordinal model, a list per draw of (levels - 1) numbers.".
-spec get_cutpoints(extended()) -> result([[float()]]).
get_cutpoints(M) -> guarded(fun() -> {ok, #{cutpoints := Cuts}} = extended_call(M, cutpoints, #{}), {ok, Cuts} end).

-doc #{equiv => get_error_density(Model, #{})}.
-spec get_error_density(extended()) -> result(results()).
get_error_density(M) -> get_error_density(M, #{}).

-doc """
R's `get_error_density()` of a model with `nonparametric_errors => true`: the density of the errors y - E(y | x), on the scale of the response, as a map: `grid`; `density`,
its posterior mean, which is the predictive density of an error; `intervals` (a list per point of the ends of its credible interval); `density_posterior_samples` (a
list of draws per point); and by draw `num_clusters`, the number of clusters of the training rows, and `concentration`. Options: `grid`, the errors at which it is wanted
(`undefined`: 201 equally spaced points between the 0.001 and the 0.999 quantile of an error), `conf_level` (0.95), `stop`.
""".
-spec get_error_density(extended(), options()) -> result(results()).
get_error_density(M, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [grid, conf_level, stop]),
        Grid = case maps:get(grid, Opts, undefined) of
                   undefined -> <<>>;
                   [] -> invalid("the grid must have a point");
                   Points -> doubles(grid, Points)
               end,
        extended_call(M, {error_density, Grid, number(conf_level, maps:get(conf_level, Opts, 0.95))}, Opts)
    end).

-doc """
R's `bart_machine_aft_survival()`: the survival curves of an accelerated failure time model, that is of a censored model of the logarithm of the time (or of
the time itself, with `log_scale => false`), at the rows of `X` and the increasing `Times`, with the names of `predict/3`: `survival_mean`, `survival_lower`,
`survival_upper` (a row per time), `median_estimate`, `rmst_mean`, ... and the averages over the rows. Options: `log_scale` (`true`), `rmst_horizon` of the restricted
mean survival time (`undefined`: the last time), `conf_level` (0.95), `keep_draws` (`false`; `true` adds `median` and `rmst`), `stop`, `verbose`.
""".
-spec bart_machine_aft_survival(extended(), table(), [number()], options()) -> result(results()).
bart_machine_aft_survival(M, X, Times, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [log_scale, rmst_horizon, conf_level, keep_draws, stop, verbose]),
        {Columns, N, _} = extended_table(M, X),
        Horizon = case maps:get(rmst_horizon, Opts, undefined) of undefined -> nan; H -> number(rmst_horizon, H) end,
        extended_call(M, {aft_survival, Columns, N, doubles(times, Times), flag(log_scale, Opts, true), Horizon,
                          number(conf_level, maps:get(conf_level, Opts, 0.95)), flag(keep_draws, Opts, false)}, Opts)
    end).

-doc """
The trees of the model as a plain model, for what is asked about trees: `info/1`, `get_var_counts_over_chain/1`, `tree_shapes/1`, `get_sigsqs/1`, the record of the sampler. Its
predictions leave the other parts of the model out.
""".
-spec extended_trees(extended()) -> result(model()).
extended_trees({bartmachine_extended, Ref, Threads}) ->
    guarded(fun() ->
        case bartmachine_nif:extended_call(Ref, trees, Threads, caller_flag(), undefined) of
            {ok, Trees} -> {ok, {bartmachine_model, Trees, undefined, Threads}};
            Error -> Error
        end
    end);
extended_trees(_) -> {error, {invalid, <<"this is not a model of bart_machine_extended/3 or bart_machine_ordinal/4">>}}.

-doc """
What only fitting gives (nothing for a model from a file): `in_sample_mean` and, for an ordinal model, `class_probs`, `class` (from 1) and
`misclassification_error`.
""".
-spec extended_fit_results(extended()) -> result(results()).
extended_fit_results(M) -> guarded(fun() -> {ok, R} = extended_call(M, fit_results, #{}), {ok, classes_from_one(R)} end).

extended_call({bartmachine_extended, Ref, Threads}, What, Opts) ->
    verbose(Opts) andalso warn_new_data(Ref, element(2, What), element(3, What)),
    case bartmachine_nif:extended_call(Ref, What, Threads, caller_flag(), user_flag(Opts)) of
        {ok, Items} -> {ok, results_of(Items)};
        Error -> Error
    end;
extended_call(_, _, _) -> invalid("this is not a model of bart_machine_extended/3 or bart_machine_ordinal/4").

%% ---- Bayesian causal forests (bartMachine 2.3.0) --------------------------------------------------------------------------------------------

-doc """
The options of `bart_machine_bcf/4` with the engine's defaults: those of `default_options/0` for the forest of mu, of which `num_trees` (200), `num_burn_in` (500) and
`num_samples` (1000) are others here; `num_effect_trees`, `effect_alpha`, `effect_beta` and `effect_k` of the forest of the effect, which is of fewer and
shallower trees; `propensity` (`undefined`: the scores are estimated by a probit model of the treatment; else one per row); and `overlap_rule`, `overlap_cut`,
`exclude_flagged` and `conf_level` of the average effects, as in `default_wrapper_options/0`.

`impute` (`true`): missing values of a covariate are imputed: each covariate that has some is predicted from the other covariates by a `bart_machine/3` model of the rows that have it, a
number by its posterior mean and a factor by its most probable level. Never from the treatment or the response, which would bias the effects. These models also impute new data. The
uncertainty of the imputed values is not part of that of the effects. With `false`, missing values are an error. The models are not in the file of `bart_machine_save/2`: a model read from
it needs new data without missing values. (`bart_machine_causal/4` can also let the trees use the missing values: `use_missing_data => true`.)
""".
-spec default_bcf_options() -> options().
default_bcf_options() ->
    (maps:remove(propensity_scores, bartmachine_nif:default_bcf_options()))#{propensity => undefined, cov_prior_vec => undefined, interaction_constraints => [], num_threads => default_threads()}.

-doc """
A Bayesian causal forest (Hahn, Murray and Carvalho 2020; R's `bart_machine_bcf()`): Y = mu(x, propensity) + b(x) treatment + noise, with a forest for mu and one
for the effect b. `Treatment` is 0 or 1 per row, both present, and `Y` numbers. Missing values of `X` are imputed unless `impute => false`. A covariate of numbers
named `propensity`, as the column that the model adds, is called `x_propensity` in the trees, with a warning; new data keep the name. Options: those
of `default_bcf_options/0`, `progress`, `stop`, `verbose` (R's messages, off by default) and `wait` (`false` gives a build at once, as for `bart_machine/3`).
""".
-spec bart_machine_bcf(table(), [0 | 1], [number()], options()) -> result(bcf() | build()).
bart_machine_bcf(X, Treatment, Y, Opts) ->
    guarded(fun() ->
        is_map(Opts) orelse invalid("the options must be a map"),
        Defaults = default_bcf_options(),
        check_keys(Opts, maps:keys(Defaults) ++ [wait | ?CALL]),
        All = maps:merge(Defaults, maps:without([wait | ?CALL], Opts)),
        {Columns, N, Names} = table(X),
        Number = fun(Name) -> number(Name, maps:get(Name, All)) end,
        lists:member(maps:get(overlap_rule, All), [sd, chisq]) orelse invalid("overlap_rule must be sd or chisq"),
        Options = maps:merge(engine_options(All, Names, false, []), #{
            num_effect_trees => int(num_effect_trees, maps:get(num_effect_trees, All)), effect_alpha => Number(effect_alpha), effect_beta => Number(effect_beta),
            effect_k => Number(effect_k), overlap_rule => maps:get(overlap_rule, All), exclude_flagged => flag(exclude_flagged, All, false), impute => flag(impute, All, true),
            conf_level => Number(conf_level), overlap_cut => case maps:get(overlap_cut, All) of undefined -> undefined; Cut -> number(overlap_cut, Cut) end,
            propensity_scores => case maps:get(propensity, All) of undefined -> undefined; S -> rows_of(propensity, S, N) end}),
        verbose(Opts) andalso message(bartmachine_nif:bcf_fit_messages(maps:get(propensity, All) =/= undefined)),
        Made = bartmachine_nif:fit_bcf(Columns, N, rows_of(treatment, Treatment, N), rows_of(y, Y, N), Options, progress_or_background(Opts), caller_flag(), user_flag(Opts)),
        made(Made, Opts, fun(Ref) -> fit_warning(Ref), {bartmachine_bcf, Ref, maps:get(num_threads, Options)} end)
    end).

-doc """
What a causal forest is: a map with `kind` (`bcf`), `num_samples`, `num_trees`, `num_effect_trees`, `estimated_propensity` (`false` if the model was given its
scores: `bcf_effects/3` then needs those of the new rows) and `columns`, those of the covariates.
""".
-spec bcf_info(bcf()) -> result(map()).
bcf_info({bartmachine_bcf, Ref, _}) -> guarded(fun() -> {ok, bartmachine_nif:bcf_info(Ref)} end);
bcf_info(_) -> {error, {invalid, <<"this is not a Bayesian causal forest">>}}.

bcf_values(M) -> guarded(fun() -> bcf_call(M, results, #{}) end).

-doc """
What only fitting gives, at the training rows (nothing for a model from a file): the effects as `bcf_effects/3` names them, `sd_factual`, `sd_counterfactual`,
`flagged` and `propensity`.
""".
-spec bcf_fit_results(bcf()) -> result(results()).
bcf_fit_results(M) -> guarded(fun() -> bcf_call(M, fit_results, #{}) end).

-doc """
R's `bcf_effects()`: the effects at the rows of `X`, with the names of a causal model (`predict/3`): `cate_draws` (a row per row, of the draws), `cate_mean`, `cate_sd`,
`cate_lower`, `cate_upper`, `mu_0`, `mu_1`, `sd_0`, `sd_1`, and `ate_draws`, the draws of their mean over the rows. Options: `propensity` (the rows', if the
model was given scores), `conf_level` (0.95), `stop`, `verbose`. Missing values are imputed by the models of the fit (`impute` of `default_bcf_options/0`); an error for a covariate that
had none there, and for a model read from a file.
""".
-spec bcf_effects(bcf(), table(), options()) -> result(results()).
bcf_effects(M, X, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [propensity, conf_level, stop, verbose]),
        {ok, #{columns := Training}} = bcf_info(M),
        {Columns, N, _} = table_for_columns(Training, X),
        Scores = case maps:get(propensity, Opts, undefined) of undefined -> undefined; S -> rows_of(propensity, S, N) end,
        bcf_call(M, {effects, Columns, N, Scores, number(conf_level, maps:get(conf_level, Opts, 0.95))}, Opts)
    end).

bcf_call({bartmachine_bcf, Ref, Threads}, What, Opts) ->
    verbose(Opts) andalso warn_new_data(Ref, element(2, What), element(3, What)),
    case bartmachine_nif:bcf_call(Ref, What, Threads, caller_flag(), user_flag(Opts)) of
        {ok, Items} -> {ok, results_of(Items)};
        Error -> Error
    end;
bcf_call(_, _, _) -> invalid("this is not a Bayesian causal forest").

%% ---- the assumptions about the noise, the list of summary(), and tidy(), glance() and augment() (bartMachine 2.3.0) --------------------------

-doc #{equiv => check_assumption_homoskedasticity(Model, Training, #{})}.
-spec check_assumption_homoskedasticity(model(), table()) -> result(map()).
check_assumption_homoskedasticity(Model, Training) -> check_assumption_homoskedasticity(Model, Training, #{}).

-doc """
R's `check_assumption_homoskedasticity()`: tests of whether the noise has the same variance everywhere. `breusch_pagan` sees a variance that changes linearly
with the predictors, `white` one that changes with the mean, and `bart`, a permutation test of a BART model of the squared residuals, one that depends on the
predictors in any way. If a test rejects, `heteroskedastic => true` of `bart_machine_extended/3` may give better intervals. `Training`: the data the model was fitted to.
Only for a regression that was fitted in this node, not for one from a file or a binary.

Options, with R's defaults: `tests`, a list of the names above (all); `residuals`, those to test: `in_sample`, or `out_of_fold` for those of
models of `k_folds` (5) folds, with which the tests reject too often; `num_permutations` (50) and `num_trees` (20) of the test `bart`; `seed`; `plot` (`true`) and
`hetero_plot`, whether the plot shows the tested residuals against their fitted values (`yhats`) or the response (`ys`); `progress`, `stop`.

Returns `#{tests, residuals, fitted, figure}`: `tests` has a map per test, `#{test, statistic, df, p_value, n}` (`df` is `undefined` if it has none; a small `p_value` is
evidence against the assumption), `residuals` those tested, `fitted` their fitted values, and `figure` R's plot, for `figure_png/2`; without it if `plot` is `false`.
""".
-spec check_assumption_homoskedasticity(model(), table(), options()) -> result(map()).
check_assumption_homoskedasticity(Model, Training, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [tests, residuals, k_folds, num_permutations, num_trees, seed, plot, hetero_plot, progress, stop]),
        {Columns, N} = optional_table(Model, Training),
        Folds = case choice(residuals, maps:get(residuals, Opts, in_sample), [in_sample, out_of_fold]) of
                    0 -> 0;
                    1 -> setting(k_folds, Opts, 5)
                end,
        Folds =:= 0 orelse Folds >= 2 orelse invalid("k_folds must be at least 2"),
        Plot = flag(plot, Opts, true),
        Against = choice(hetero_plot, maps:get(hetero_plot, Opts, yhats), [yhats, ys]),
        Made = check(Model, {homoskedasticity, Columns, N, test_codes(Opts), Folds, setting(num_permutations, Opts, 50),
                             setting(num_trees, Opts, 20), seed_of(Opts)}, Opts),
        case Made of
            {ok, #{residuals := E, fitted := F} = Checks} when Plot ->
                {ok, Figure} = case Against of
                    0 -> plot_check_assumption_homoskedasticity(F, E, fitted);
                    1 -> plot_check_assumption_homoskedasticity([A + B || {A, B} <- lists:zip(F, E)], E, response)
                end,
                {ok, Checks#{figure => Figure}};
            _ -> Made
        end
    end).

-doc """
R's `check_assumption_independence()`: tests of whether the noise of different rows is independent, along at least one of these options:

- `order`, a number per training row, such as a time (ties keep the order of the rows), for the tests `ljung_box`, `durbin_watson` and `bart_order`;
- `groups`, the group of every training row (binaries, atoms or integers, which are sorted), for `groups` and `bart_groups`;
- `coordinates`, a list of numbers per training row, for `morans_i` and `bart_coordinates` (scale them first if their units differ).

If a test rejects: for groups, fit with `random_intercepts` (`bart_machine_extended/3`); for an order or places, add them to the predictors. Only for a regression that
was fitted in this node, not for one from a file or a binary.

The other options, with R's defaults: `tests` (every one that the structures given allow); `max_lag` of `ljung_box` (0: the smaller of 10 and a fifth of the
rows); `k_neighbors` (8) of `morans_i`; `num_permutations` (199) of `durbin_watson`, `groups` and `morans_i`; `bart_permutations` (39), the fits of each BART
test, and `num_trees` (20) of their models; `seed`; `progress`, `stop`.

Returns `#{tests, residuals}` as `check_assumption_homoskedasticity/3`, with the `structure` (`order`, `groups` or `coordinates`) of every test.
""".
-spec check_assumption_independence(model(), options()) -> result(map()).
check_assumption_independence(Model, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [order, groups, coordinates, tests, max_lag, k_neighbors, num_permutations, bart_permutations, num_trees, seed, progress, stop]),
        Order = case Opts of #{order := O} -> doubles(order, O); _ -> <<>> end,
        Groups = case Opts of
                     #{groups := G} when is_list(G) ->
                         Named = [case V of _ when is_integer(V) -> V; _ -> text(V) end || V <- G],
                         Code = maps:from_list(lists:zip(lists:usort(Named), lists:seq(0, length(lists:usort(Named)) - 1))),
                         int32s(groups, [maps:get(V, Code) || V <- Named]);
                     #{groups := _} -> invalid("groups must be a list");
                     _ -> <<>>
                 end,
        {Places, Dimensions} = case Opts of
                                   #{coordinates := [First | _] = C} when is_list(First) ->
                                       lists:all(fun(P) -> is_list(P) andalso length(P) =:= length(First) end, C)
                                           orelse invalid("every row of coordinates must have the same number of them"),
                                       {by_columns(coordinates, C), length(First)};
                                   #{coordinates := _} -> invalid("coordinates must be a list of numbers per row");
                                   _ -> {<<>>, 0}
                               end,
        check(Model, {independence, Order, Groups, Places, Dimensions, test_codes(Opts), setting(max_lag, Opts, 0), setting(k_neighbors, Opts, 8),
                      setting(num_permutations, Opts, 199), setting(bart_permutations, Opts, 39), setting(num_trees, Opts, 20), seed_of(Opts)}, Opts)
    end).

-doc #{equiv => check_assumption_error_normality(Model, #{})}.
-spec check_assumption_error_normality(model() | extended()) -> result(map()).
check_assumption_error_normality(Model) -> check_assumption_error_normality(Model, #{}).

-doc """
R's `check_assumption_error_normality()`: the Shapiro-Wilk test of the residuals (`shapiro_wilk`) and the t-test of their mean being zero (`t_test_mean_zero`).
Returns `#{tests, residuals, figure}` as `check_assumption_homoskedasticity/3`; `figure` is the QQ plot of the residuals, which the option `plot => false`
leaves out. Only for a regression that was fitted in this node, also one of `bart_machine_extended/3`.
""".
-spec check_assumption_error_normality(model() | extended(), options()) -> result(map()).
check_assumption_error_normality({bartmachine_extended, _, _} = Model, Opts) ->
    guarded(fun() -> {ok, Trees} = extended_trees(Model), check_assumption_error_normality(Trees, Opts) end);
check_assumption_error_normality(Model, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [plot]),
        Plot = flag(plot, Opts, true),
        case check(Model, normality, #{}) of
            {ok, #{residuals := Residuals} = Checks} when Plot ->
                {ok, Figure} = plot_check_assumption_error_normality(Residuals),
                {ok, Checks#{figure => Figure}};
            Made -> Made
        end
    end).

setting(Name, Opts, Default) -> int(Name, maps:get(Name, Opts, Default)).

seed_of(Opts) ->
    case maps:get(seed, Opts, undefined) of
        undefined -> undefined;
        Seed -> int(seed, Seed)
    end.

%% the tests by the engine's codes, from 0; none: all
test_codes(Opts) ->
    Names = [binary_to_atom(Name) || {Name, _} <- bartmachine_nif:assumption_tests()],
    case maps:get(tests, Opts, []) of
        Tests when is_list(Tests) -> int32s(tests, [choice(test, T, Names) || T <- Tests]);
        _ -> invalid("tests must be a list of names")
    end.

check({bartmachine_model, Ref, _, Threads}, What, Opts) ->
    case bartmachine_nif:check(Ref, What, Threads, progress(Opts), caller_flag(), user_flag(Opts)) of
        {ok, Items} ->
            #{test := Codes, statistic := Statistics, p_value := PValues, n := Ns, residuals := Residuals} = R = results_of(Items),
            Dfs = maps:get(df, R, [nan || _ <- Codes]),
            Known = bartmachine_nif:assumption_tests(),
            Tests = [begin
                         {Name, Structure} = lists:nth(round(Code) + 1, Known),
                         Test = #{test => binary_to_atom(Name), statistic => S, df => case Df of nan -> undefined; _ -> Df end, p_value => P, n => round(N)},
                         case Structure of <<>> -> Test; _ -> Test#{structure => binary_to_atom(Structure)} end
                     end || {Code, {S, Df, {P, N}}} <- lists:zip(Codes, lists:zip3(Statistics, Dfs, lists:zip(PValues, Ns)))],
            {ok, maps:merge(#{tests => Tests, residuals => Residuals}, maps:with([fitted], R))};
        Error -> Error
    end;
check(_, _, _) -> invalid("this is not a model of bart_machine/3").

%% ---- the checks of fitted models (bartMachine 2.4.0) -------------------------------------------------------------------------------------------

-define(CHECK, [k_folds, folds_vec, seed, progress, stop]).
-define(NEW, [new_data, new_y, new_exposure]).

-doc #{equiv => check_calibration(Model, Training, #{})}.
-spec check_calibration(model() | multiclass() | extended() | wrapper(), table() | undefined) -> result(map()).
check_calibration(Model, Training) -> check_calibration(Model, Training, #{}).

-doc """
R's `check_calibration()`: whether the predicted distributions (or the probabilities of classes) are those of the responses, by tests, a histogram or bins, and
the coverage of prediction intervals. `Training`: the data the model was fitted to, each fold of which is predicted by a model of the others; with the option
`new_data` it may be `undefined`, and a model from a file, which has no training data, needs new data. Not for quantile, survival and causal models.

Options, with R's defaults: `new_data` and `new_y`, data that the model was not fitted to (`new_y`: numbers, or the classes or levels by their names); `new_exposure` of a count
model, a number per row or `[Number]` for all; `new_y_upper` of a model with censored responses, their upper ends, `infinity` for a right-censored one (all observed);
`num_bins` (10); `num_groups` (4) by the size of the prediction and `coverage_level` (0.9), both of `coverage_by_prediction`; `conf_level` (0.95); `k_folds` (5; `infinity` for leave-one-out) or `folds_vec`, any integers, equal for the training rows of a fold; `seed`; `plot`
(`true`); `progress`, `stop`, and `verbose`, which prints nothing here, as in `k_fold_cv/3`: `progress` tells what R prints.

Returns a map. As all these checks it has `text`, what R prints (`print/1` prints it, `check_text/2` gives it with other digits), `check`, from which the plots can be drawn
again, and its tables as maps of columns by R's names, which are themselves tables of this module. Here:

- `table`: `test`, `statistic`, `df` (`nan`: the test has none), `p_value` (a small one speaks against the calibration), `n` and, of classes, `level`;
- of classes `bins` (`level`, `predicted`, `observed`, `lower`, `upper`, `n`), `calibration_error` (one per level in `table`), `p_hat` (a list of rows) and `levels`, the names of its columns;
- of others `pit`, the probability integral transform of every response, uniform for a calibrated model, `histogram` (`from`, `to`, `density`, `lower`, `upper`), `coverage`
  (`level`, `coverage`, `lower`, `upper`), the share of the responses in the prediction intervals of the levels 0.01 to 0.99, and `coverage_by_prediction` (`from`, `to`, `n`,
  `coverage`, `lower`, `upper`), their share in those of `coverage_level` by the size of the held-out prediction;
- `folds`, the fold of every training row, from 1, unless there are new data; and `figure`, R's plot, for `figure_png/2`, unless `plot` is `false`.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large ones can
pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the held-out prediction (4, `num_groups`):
whether the 90% intervals (`coverage_level`) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose intervals follow
the noise.
""".
-spec check_calibration(model() | multiclass() | extended() | wrapper(), table() | undefined, options()) -> result(map()).
check_calibration(Model, Training, Opts) ->
    check_model(?FUNCTION_NAME, Model, Training, Opts, ?NEW ++ [new_y_upper, num_bins, num_groups, coverage_level, conf_level, plot]).

-doc #{equiv => log_predictive_density(Model, Training, #{})}.
-spec log_predictive_density(model() | multiclass() | extended() | wrapper(), table() | undefined) -> result(map()).
log_predictive_density(Model, Training) -> log_predictive_density(Model, Training, #{}).

-doc """
R's `log_predictive_density()`: the logarithm of the predicted density (or probability) of every response, by which models of the same data can be compared: larger is
better. The models, `Training` and the options are as those of `check_calibration/3`, without `num_bins`, `num_groups`, `coverage_level`, `conf_level` and `plot`.

Returns `#{table, pointwise, folds, text, check}`: `table` has one row of `log_density` (the sum), `se` (its standard error), `mean` and `n`; `pointwise` is of every record.
""".
-spec log_predictive_density(model() | multiclass() | extended() | wrapper(), table() | undefined, options()) -> result(map()).
log_predictive_density(Model, Training, Opts) -> check_model(?FUNCTION_NAME, Model, Training, Opts, ?NEW ++ [new_y_upper]).

-doc #{equiv => check_posterior_predictive(Model, Training, #{})}.
-spec check_posterior_predictive(model() | extended() | wrapper(), table()) -> result(map()).
check_posterior_predictive(Model, Training) -> check_posterior_predictive(Model, Training, #{}).

-doc """
R's `check_posterior_predictive()`: whether statistics of the responses are like those of responses that the model simulates. `Training`: the data the model was
fitted to. Not for a model from a file, nor for classes, censored responses, quantile, survival and causal models.

Options, with R's defaults: `statistics`, a list of R's names `mean`, `variance`, `skewness`, `min`, `max` and `share_zeros`, of functions of yours, which take a list of
responses and return a number, and of `{Name, One of these}` (R's choice); `predictions`, `in_sample` or `out_of_fold` (the sets are simulated by the models of a cross-validation,
with `k_folds` or `folds_vec`); `num_draws`, the number of simulated sets (1000); `conf_level` (0.95); `seed`; `plot` (`true`); `progress`, `stop`, `verbose`.

Returns `#{table, replicated, text, check, figure}` (`check_calibration/3` says what they have in common): `table` has `statistic`, `observed`, `mean`, `lower`,
`upper`, `p_value` and `num_draws`; `replicated` the statistics of every simulated set, a list of rows.
""".
-spec check_posterior_predictive(model() | extended() | wrapper(), table(), options()) -> result(map()).
check_posterior_predictive(Model, Training, Opts) ->
    Allowed = [statistics, predictions, num_draws, conf_level, plot],
    case is_map(Opts) andalso maps:get(statistics, Opts, []) of
        Statistics when is_list(Statistics) ->
            case [F || S <- Statistics, F <- [case S of {_, G} -> G; _ -> S end], is_function(F, 1)] of
                [] -> check_model(?FUNCTION_NAME, Model, Training, Opts, Allowed);
                Functions ->
                    case guarded(fun() -> check_items(?FUNCTION_NAME, Model, Training, Opts, Allowed) end) of
                        {ok, {Ref, Items}} -> with_statistics(Ref, Items, Functions, maps:get(plot, Opts, true));
                        Error -> Error
                    end
            end;
        false -> {error, {invalid, <<"the options must be a map">>}};
        _ -> {error, {invalid, <<"statistics must be a list">>}}
    end.

%% The engine simulated the sets, and takes the values of the functions. These run outside of guarded/1, so that their errors stay theirs.
with_statistics(Ref, Items, Functions, Plot) ->
    {_, Dims, Sets} = lists:keyfind(<<"replicates">>, 1, Items),
    {_, _, Observed} = lists:keyfind(<<"y">>, 1, Items),
    {_, _, IsFunction} = lists:keyfind(<<"is_function">>, 1, Items),
    {_, AllNames} = lists:keyfind(<<"statistics">>, 1, Items),
    Names = [Name || {Name, Is} <- lists:zip(AllNames, floats(IsFunction)), Is == 1],
    Y = floats(Observed),
    Replicates = chunks(floats(Sets), hd(Dims)),
    Values = [{Name, [F(V) || V <- [Y | Replicates]]} || {Name, F} <- lists:zip(Names, Functions)],
    guarded(fun() ->
        [lists:all(fun(V) -> is_number(V) orelse V =:= nan orelse V =:= infinity orelse V =:= neg_infinity end, Of)
            orelse invalid(["The statistic \"", Name, "\" must return one number for a vector of responses."]) || {Name, Of} <- Values],
        case bartmachine_nif:check_finish(Ref, doubles(statistics, [hd(Of) || {_, Of} <- Values]), doubles(statistics, lists:append([tl(Of) || {_, Of} <- Values]))) of
            {ok, {Finished, Found}} -> check_result(check_posterior_predictive, Finished, Found, Plot);
            Error -> Error
        end
    end).

-doc #{equiv => check_survival_predictions(Model, Training, #{})}.
-spec check_survival_predictions(wrapper() | extended(), table() | undefined) -> result(map()).
check_survival_predictions(Model, Training) -> check_survival_predictions(Model, Training, #{}).

-doc """
R's `check_survival_predictions()`: the Brier score, observed and expected events, and the Kaplan-Meier curves of groups of the predicted risk. For models of
`bart_machine_survival/4` and regressions of times with right-censored ones (`censored` of `bart_machine_extended/3`). `Training` as for `check_calibration/3`.

Options, with R's defaults: `new_data` with `new_time` and `new_event` (1, or 0 for a censored time), data that the model was not fitted to; `times` at which to compare,
increasing (chosen from the data); `num_groups` of the predicted risk (3); `log_scale` (`true`: a regression is of the logarithm of the time); `k_folds`, `folds_vec`,
`conf_level`, `seed`, `plot`, `progress`, `stop`, `verbose`.

Returns `#{title, summary, risk_groups, brier, curves, survival, folds, text, check, figures}` (`check_calibration/3` says what they have in common): `summary` has `measure`,
`estimate`, `lower`, `upper`; `risk_groups` has `group`, `n`, `observed`, `expected`, `statistic`, `p_value`; `brier` has `time`, `brier`, `brier_km` (that of the Kaplan-Meier
curve), `scaled_brier`; `curves` has `group`, `time`, `predicted`, `observed`, `lower`, `upper`, `at_risk`; `survival` is a list per subject of the predicted survival at the times of
`brier`. `figures` is a map of `brier` and `risk_groups`.
""".
-spec check_survival_predictions(wrapper() | extended(), table() | undefined, options()) -> result(map()).
check_survival_predictions(Model, Training, Opts) ->
    check_model(?FUNCTION_NAME, Model, Training, Opts, [new_data, new_time, new_event, times, num_groups, log_scale, conf_level, plot]).

-doc #{equiv => check_causal_assumptions(Model, Training, #{})}.
-spec check_causal_assumptions(wrapper() | bcf(), table()) -> result(map()).
check_causal_assumptions(Model, Training) -> check_causal_assumptions(Model, Training, #{}).

-doc """
R's `check_causal_assumptions()`: the overlap of the arms, the balance of the covariates, and how strong an unobserved confounder would have to be to change the
conclusion. For models of `bart_machine_causal/4` and `bart_machine_bcf/4` that were fitted in this node; `Training`: their covariates.

Options, with R's defaults: `estimand`, `ate`, `att` or `atc`; `propensity`, a list of scores, one per training row, or `model` for those of the model's own forest
(scores predicted by cross-validation, or those that the model was given); `conf_level` (that of the model); `k_folds`, `folds_vec`, `seed`, `plot`, `progress`, `stop`.

Returns `#{title, overlap, balance, sensitivity, benchmarks, propensity, weights, text, check, figures}` (`check_calibration/3` says what they have in common): `overlap`
has `arm`, `n`, `effective_n`, `min`, `median`, `max`, `outside`, `flagged`; `balance` has `covariate`, `mean_treated`, `mean_control`, `difference`, `weighted_difference`,
`variance_ratio`, `weighted_variance_ratio`; `sensitivity` has `estimand`, `estimate`, `lower`, `upper`, `bias_estimate`, `bias_interval`, `strength_estimate`, `strength_interval`;
`benchmarks` has `covariate`, `difference`, `effect`, `bias`; `propensity` and `weights` are of every unit. `figures` is a map of `overlap`, `balance` and `sensitivity`.
""".
-spec check_causal_assumptions(wrapper() | bcf(), table(), options()) -> result(map()).
check_causal_assumptions(Model, Training, Opts) -> check_model(?FUNCTION_NAME, Model, Training, Opts, [estimand, propensity, conf_level, plot]).

-doc #{equiv => check_systematic_error_regions(Model, Training, #{})}.
-spec check_systematic_error_regions(model() | extended() | wrapper(), table() | undefined) -> result(map()).
check_systematic_error_regions(Model, Training) -> check_systematic_error_regions(Model, Training, #{}).

-doc """
R's `check_systematic_error_regions()`: a tree finds the regions of the data where the model errs most in one direction, with p-values. `Training` as for
`check_calibration/3`. Not for ordinal, multiclass, quantile, survival and causal models.

Options, with R's defaults: `new_data`, `new_y`, `new_exposure`; `search_in`, a table of other columns to search in, a row per record; `max_depth` (2); `min_size`, the fewest
records of a region (the larger of 10 and 5% of them); `num_sign_flips` (199); `conf_level` (0.95); `k_folds`, `folds_vec`, `seed`, `plot`, `progress`, `stop`, `verbose`.

Returns `#{table, errors, region_of_record, folds, text, check, figure}` (`check_calibration/3` says what they have in common): `table` has `region`, `n`, `mean_error`, `lower`,
`upper`, `statistic`, `p_value`, `share_of_mse`; `errors` are of every record, and `region_of_record` is the row of `table`, from 1, that it is in.
""".
-spec check_systematic_error_regions(model() | extended() | wrapper(), table() | undefined, options()) -> result(map()).
check_systematic_error_regions(Model, Training, Opts) ->
    check_model(?FUNCTION_NAME, Model, Training, Opts, ?NEW ++ [search_in, max_depth, min_size, num_sign_flips, conf_level, plot]).

-doc #{equiv => check_extrapolation(Model, Training, NewData, #{})}.
-spec check_extrapolation(model() | extended() | multiclass(), table(), table()) -> result(map()).
check_extrapolation(Model, Training, NewData) -> check_extrapolation(Model, Training, NewData, #{}).

-doc """
R's `check_extrapolation()`: which rows of `NewData` are unlike the data the model was fitted to (`Training`), in the features that it uses. For models of `bart_machine/3`,
`bart_machine_extended/3`, `bart_machine_ordinal/4` and `bart_machine_multiclass/3` that were fitted in this node. Options: `plot` (`true`), `stop`.

Returns `#{table, threshold, training, features, weights, text, check, figure}` (`check_calibration/3` says what they have in common): `table` has `dissimilarity`, `flagged` (whether
it is above the `threshold`; `undefined` if that is not known), `nearest`, the most similar training row, from 1, and `outside`, the names of the columns whose values are
outside of those of the training data, with ", " between them; `training` is the dissimilarity of every training row, and `weights` say how much each of the `features` counts.
""".
-spec check_extrapolation(model() | extended() | multiclass(), table(), table(), options()) -> result(map()).
check_extrapolation(Model, Training, NewData, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [plot, stop]),
        NewData =:= undefined andalso invalid("new_data are needed"),
        {ok, {Ref, Items}} = check_items(?FUNCTION_NAME, Model, Training, Opts#{new_data => NewData}, [new_data, plot]),
        check_result(?FUNCTION_NAME, Ref, Items, maps:get(plot, Opts, true))
    end).

-doc "What R prints of the results of a check of a model, such as `check_calibration/3`, with so many significant digits; 0 for R's default (R's `print(digits = )`).".
-spec check_text(#{check := check(), _ => _}, non_neg_integer()) -> result(binary()).
check_text(#{check := {bartmachine_check, _, Ref}}, Digits) -> guarded(fun() -> bartmachine_nif:check_text(Ref, int(digits, Digits)) end).

-doc "R's plot of the results of `check_calibration/3`, which has it as `figure`, unless `plot` was `false`.".
-spec plot_check_calibration(map()) -> result(figure()).
plot_check_calibration(Check) -> check_figure(check_calibration, Check).

-doc "R's plot of the results of `check_posterior_predictive/3`.".
-spec plot_check_posterior_predictive(map()) -> result(figure()).
plot_check_posterior_predictive(Check) -> check_figure(check_posterior_predictive, Check).

-doc "R's plots of the results of `check_survival_predictions/3`: a map of `brier` and `risk_groups`.".
-spec plot_check_survival_predictions(map()) -> result(#{atom() => figure()}).
plot_check_survival_predictions(Check) -> check_figure(check_survival_predictions, Check).

-doc "R's plots of the results of `check_causal_assumptions/3`: a map of `overlap`, `balance` and `sensitivity`.".
-spec plot_check_causal_assumptions(map()) -> result(#{atom() => figure()}).
plot_check_causal_assumptions(Check) -> check_figure(check_causal_assumptions, Check).

-doc "R's plot of the results of `check_systematic_error_regions/3`.".
-spec plot_check_systematic_error_regions(map()) -> result(figure()).
plot_check_systematic_error_regions(Check) -> check_figure(check_systematic_error_regions, Check).

-doc "R's plot of the results of `check_extrapolation/4`.".
-spec plot_check_extrapolation(map()) -> result(figure()).
plot_check_extrapolation(Check) -> check_figure(check_extrapolation, Check).

check_figure(What, #{check := {bartmachine_check, What, Ref}}) -> guarded(fun() -> {ok, check_figures(What, Ref)} end);
check_figure(What, _) -> {error, {invalid, iolist_to_binary(io_lib:format("these are not results of ~s", [What]))}}.

%% a figure, or a map of them
check_figures(What, Ref) ->
    Draw = fun(Which) -> {ok, Figure} = bartmachine_nif:check_figure(Ref, Which), {bartmachine_figure, Figure} end,
    case What of
        check_survival_predictions -> #{brier => Draw(0), risk_groups => Draw(1)};
        check_causal_assumptions -> #{overlap => Draw(0), balance => Draw(1), sensitivity => Draw(2)};
        _ -> Draw(0)
    end.

check_model(What, Model, Training, Opts, Allowed) ->
    guarded(fun() ->
        {ok, {Ref, Items}} = check_items(What, Model, Training, Opts, Allowed),
        check_result(What, Ref, Items, maps:get(plot, Opts, true))
    end).

%% the engine's results of a check, and their numbers and texts
check_items(What, Model, Training, Opts, Allowed) ->
    check_keys(Opts, case What of check_extrapolation -> [stop]; check_causal_assumptions -> ?CHECK; _ -> [verbose | ?CHECK] end ++ Allowed),
    flag(plot, Opts, true),
    verbose(Opts),
    {Ref, Threads} = checked_ref(Model),
    Table = case Training of undefined -> undefined; _ -> checked_table(Model, Training) end,
    Given = maps:from_list(lists:append([check_option(Name, Value, Model) || Name := Value <- maps:without([plot, progress, stop, verbose], Opts), Value =/= undefined])),
    bartmachine_nif:check_model(Ref, What, Table, Given, Threads, progress(Opts), caller_flag(), user_flag(Opts)).

checked_ref({bartmachine_model, Ref, _, Threads}) -> {Ref, Threads};
checked_ref({Kind, Ref, Threads}) when Kind =:= bartmachine_extended; Kind =:= bartmachine_multiclass; Kind =:= bartmachine_wrapper; Kind =:= bartmachine_bcf -> {Ref, Threads};
checked_ref(_) -> invalid("this is not a model").

checked_table(Model, X) ->
    {Columns, N, _} = case Model of
                          {bartmachine_model, _, _, _} -> table_for(Model, X);
                          {bartmachine_multiclass, _, _} -> {ok, #{columns := Training}} = multiclass_info(Model), table_for_columns(Training, X);
                          {bartmachine_extended, _, _} -> extended_table(Model, X);
                          {bartmachine_wrapper, _, _} -> {ok, #{columns := Training}} = wrapper_info(Model), table_for_columns(Training, X);
                          {bartmachine_bcf, _, _} -> {ok, #{columns := Training}} = bcf_info(Model), table_for_columns(Training, X)
                      end,
    {Columns, N}.

%% an option as the NIF takes it
check_option(new_data, X, Model) -> [{new_data, checked_table(Model, X)}];
check_option(search_in, X, _) -> {Columns, N, _} = table(X), [{search_in, {Columns, N}}];
check_option(new_y, Y, Model) -> [{new_y, doubles(new_y, checked_responses(Y, checked_classes(Model)))}];
check_option(Name, Values, _) when Name =:= new_exposure; Name =:= new_y_upper; Name =:= new_time; Name =:= times -> [{Name, doubles(Name, Values)}];
check_option(Name, Values, _) when Name =:= new_event; Name =:= folds_vec -> [{Name, int32s(Name, Values)}];
check_option(Name, V, _) when Name =:= k_folds; Name =:= conf_level; Name =:= coverage_level -> [{Name, double(Name, V)}];
check_option(log_scale, V, _) -> [{log_scale, case flag(log_scale, #{log_scale => V}, true) of true -> 1; false -> 0 end}];
check_option(estimand, V, _) -> [{estimand, choice(estimand, V, [ate, att, atc])}];
check_option(predictions, V, _) -> [{out_of_fold, choice(predictions, V, [in_sample, out_of_fold])}];
check_option(propensity, model, _) -> [{model_propensity, 1}];
check_option(propensity, [_ | _] = Scores, _) -> [{propensity, doubles(propensity, Scores)}];
check_option(propensity, _, _) -> invalid("propensity must be model or a list of scores");
check_option(statistics, Statistics, _) ->
    Of = fun(S) when is_function(S, 1) -> undefined;
            (S) when is_atom(S); is_binary(S) -> text(S);
            (_) -> invalid("statistics must be names of statistics, functions of one argument, or {Name, one of these}")
         end,
    Both = [case S of {Name, What} -> {text(Name), Of(What)}; _ -> {undefined, Of(S)} end || S <- Statistics],
    [{statistic_names, [Name || {Name, _} <- Both]}, {statistics, [What || {_, What} <- Both]}];
check_option(Name, V, _) -> [{Name, int(Name, V)}].

%% the names of the classes in the order of their codes; undefined: a regression, or a classification from a file without the names, which takes 1 and 0
checked_classes({bartmachine_model, _, undefined, _}) -> undefined;
checked_classes({bartmachine_model, _, _, _} = Model) -> element(3, held_out_model(Model));
checked_classes({Kind, _, _} = Model) when Kind =:= bartmachine_multiclass; Kind =:= bartmachine_extended -> element(3, held_out_model(Model));
checked_classes(_) -> undefined.

checked_responses(Y, undefined) -> Y;
checked_responses(Y, Classes) ->
    is_list(Y) andalso lists:all(fun(V) -> (is_binary(V) orelse is_atom(V)) andalso not ?MISSING(V) end, Y)
        orelse invalid("new_y must be classes, binaries or atoms without missing values"),
    Names = [text(V) || V <- Y],
    case lists:uniq(Names) -- Classes of
        [] -> [index_of(Name, Classes) || Name <- Names];
        Others -> invalid(["new_y has levels the model was not trained on: ", lists:join(", ", Others), "."])
    end.

%% The map that a check returns: "<table>.<column>" of the engine is a column of a table
check_result(What, Ref, Items, Plot) ->
    {ok, Text} = bartmachine_nif:check_text(Ref, 0),
    Unsaid = [<<"check">>, <<"conf_level">>, <<"shown_levels">>, <<"treatment">>, <<"sd_y">>, <<"propensity_source">>, <<"estimand">>],
    Add = fun(Item, Map) ->
        Name = element(1, Item),
        Value = check_value(What, Item),
        case binary:split(Name, <<".">>) of
            [Table, Column] ->
                Key = binary_to_atom(Table),
                Map#{Key => (maps:get(Key, Map, #{}))#{binary_to_atom(Column) => Value}};
            [_] -> case lists:member(Name, Unsaid) of true -> Map; false -> Map#{binary_to_atom(Name) => Value} end
        end
    end,
    Result = lists:foldl(Add, #{text => Text, check => {bartmachine_check, What, Ref}}, Items),
    {ok, case Plot andalso What =/= log_predictive_density of
             false -> Result;
             true ->
                 Figures = check_figures(What, Ref),
                 Result#{case is_map(Figures) of true -> figures; false -> figure end => Figures}
         end}.

check_value(_, {<<"title">>, [Title]}) -> Title;
check_value(_, {_, Texts}) -> Texts;
check_value(_, {<<"threshold">>, _, Bin}) -> hd(floats(Bin));
check_value(check_extrapolation, {<<"table.flagged">>, _, Bin}) -> [case V of nan -> undefined; _ -> V /= 0 end || V <- floats(Bin)];
check_value(_, {Name, Dims, Bin}) ->
    Whole = [<<"table.n">>, <<"bins.n">>, <<"risk_groups.n">>, <<"overlap.n">>, <<"overlap.outside">>, <<"overlap.flagged">>, <<"table.num_draws">>, <<"curves.at_risk">>,
             <<"table.nearest">>, <<"folds">>, <<"region_of_record">>],
    case lists:member(Name, Whole) of
        true -> [round(V) || V <- floats(Bin)];
        false -> result_value(Dims, Bin)
    end.

-doc #{equiv => summary_values(Model, #{})}.
-spec summary_values(model() | wrapper() | multiclass() | extended() | bcf()) -> result(map()).
summary_values(Model) -> summary_values(Model, #{}).

-doc """
The list that R's `summary()` returns, unrounded: the numbers behind `summary/1`, by R's names. Always `version` (of the engine), `pred_type` (`regression`,
`classification`, `ordinal` or `multiclass`), `n`, `num_trees`, `num_burn_in`, `num_samples` and `time_to_build` (seconds), and but for a multiclass model `p`,
`num_chains`, `num_cores`, `thin` and `use_missing_data`; `rhat` and `rhat_of` (`'f(x)'`: the largest split R-hat at 50 training rows; `nan` for a model from a file) and `sampling_error` (that of the mean prediction, as a share of the variance of the response; `nan` also with one chain or a censored response) for a regression or classification; `k` (posterior mean and
95% interval) if it was sampled. Regression: `sig_sq_est`, `sigsq_mean`
(of a heteroskedastic model `nan`, and then `noise_sd_min`, `noise_sd_median`, `noise_sd_max`: the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), `'L1_err'`, `'L2_err'`, `rmse`, `'PseudoRsq'`, `normality_p_val`, `zero_mean_p_val` (of a quantile instead of these from `'L1_err'` on `quantile`, `prior_k`, `check_loss`, `'PseudoR1'`, `share_below`);
classification and multiclass: `confusion_matrix`; classification and ordinal: `misclassification_error`; multiclass: `classes` and `multiclass_method`. `nan` is R's
`NA`. What a model does not know, as one from a file its fit to the training data, is not there. Option of a classification: `prob_rule_class` (0.5).

With the options `new_data` and `new_y`, as for `summary/2`, also `held_out_n` and `held_out_rmse`, `held_out_coverage` or `held_out_misclassification_error`, `held_out_brier_score`,
and of a model of the logarithm of the response `unreliable_means`, as `predict/3` gives it, here a number.

Of a model built on the fits: what R's `print()` and `$estimates` show of a model built on the fits, which the file holds besides the forests: for causal effects `estimates` (3
rows ATE, ATT, ATC by mean, sd, lower, upper), `ate_draws`, ...; for the others the grid `times` and counts. Results are maps from R's names to
lists of numbers, and matrices to lists of rows.

Of a causal forest: the average effects: `num_units`, `num_treated`, `ate_draws` (the draws of the mean effect over the training rows) and, unless the model is from a file,
`averaged_ate_draws` (over the units not left out), `att_draws`, `atc_draws`, `estimates` (3 rows ATE, ATT, ATC by mean, sd, lower, upper), `num_averaged` and `num_flagged`.
""".
-spec summary_values(model() | wrapper() | multiclass() | extended() | bcf(), options()) -> result(map()).
summary_values({bartmachine_wrapper, _, _} = W, Opts) -> guarded(fun() -> check_keys(Opts, []), wrapper_values(W) end);
summary_values({bartmachine_bcf, _, _} = M, Opts) -> guarded(fun() -> check_keys(Opts, []), bcf_values(M) end);
summary_values(Model, Opts) ->
    guarded(fun() ->
        check_keys(Opts, case Model of {bartmachine_extended, _, _} -> [verbose]; _ -> [] end ++ [prob_rule_class | ?HELD_OUT]),
        {Ref, More} = case Model of
                          {bartmachine_model, R, _, _} ->
                              {ok, #{classification := Is}} = info(Model),
                              {R, pred_type(Is)};
                          {bartmachine_extended, R, _} ->
                              {ok, #{kind := Kind, classification := Is}} = extended_info(Model),
                              {R, case Kind of ordinal -> #{pred_type => ordinal}; _ -> pred_type(Is) end};
                          {bartmachine_multiclass, R, _} ->
                              {ok, #{classes := Classes, method := Method}} = multiclass_info(Model),
                              {R, #{pred_type => multiclass, classes => Classes, multiclass_method => Method}};
                          _ -> invalid("this is not a model of bart_machine/3, bart_machine_multiclass/3, bart_machine_extended/3 or bart_machine_ordinal/4")
                      end,
        case bartmachine_nif:summary_values(Ref, number(prob_rule_class, maps:get(prob_rule_class, Opts, 0.5))) of
            {ok, Items} ->
                Errors = case is_map_key(new_data, Opts) orelse is_map_key(new_y, Opts) of
                             true ->
                                 {ok, Text} = summary(Model),
                                 case held_out(Model, Opts, Text) of undefined -> []; {E, _} -> E end;
                             false -> []
                         end,
                {ok, maps:merge(More#{version => engine_version()}, maps:map(fun summary_value/2, results_of(Items ++ Errors)))};
            Error -> Error
        end
    end).

pred_type(true) -> #{pred_type => classification, rhat_of => 'f(x)'};
pred_type(false) -> #{pred_type => regression, rhat_of => 'f(x)'}.

summary_value(use_missing_data, [V]) -> V /= 0;
summary_value(Name, [V]) when is_number(V), (Name =:= n orelse Name =:= p orelse Name =:= num_trees orelse Name =:= num_burn_in orelse Name =:= num_samples orelse
                                             Name =:= num_chains orelse Name =:= num_cores orelse Name =:= thin orelse Name =:= held_out_n orelse Name =:= unreliable_means) -> round(V);
summary_value(_, [V]) when not is_list(V) -> V;
summary_value(_, Values) -> Values.

-doc """
The size, fit and convergence of a model in one row, R's `generics::glance()`: `#{pred_type, nobs, num_predictors, num_trees, num_samples, num_chains, rhat}` and for a
regression `sigma` (the square root of the posterior mean of sigma^2), `rmse` and `r_squared` (R's `r.squared`, the in-sample pseudo-R^2), for a model of a quantile `undefined` with `quantile`, `check_loss` and `pseudo_r1` beside them, for a heteroskedastic model `sigma` `undefined` with
`noise_sd_min`, `noise_sd_median` and `noise_sd_max` (the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows), else
`misclassification_error`. `undefined` stands for what is not known, as the fit to the training data of a model from a file.
""".
-spec glance(model() | extended()) -> result(map()).
glance({bartmachine_multiclass, _, _}) -> {error, {invalid, <<"glance/1 is not for a multiclass model">>}};
glance(Model) ->
    guarded(fun() ->
        {ok, #{pred_type := Type} = V} = summary_values(Model),
        Get = fun(Name) -> case maps:get(Name, V, nan) of nan -> undefined; Value -> Value end end,
        Row = #{pred_type => Type, nobs => Get(n), num_predictors => Get(p), num_trees => Get(num_trees), num_samples => Get(num_samples),
                num_chains => Get(num_chains), rhat => Get(rhat)},
        {ok, case Type of
                 regression when is_map_key(quantile, V) ->
                     Row#{sigma => undefined, rmse => undefined, r_squared => undefined, quantile => Get(quantile), check_loss => Get(check_loss), pseudo_r1 => Get('PseudoR1')};
                 regression when is_map_key(noise_sd_min, V) ->
                     Row#{sigma => undefined, rmse => Get(rmse), r_squared => Get('PseudoRsq'), noise_sd_min => Get(noise_sd_min), noise_sd_median => Get(noise_sd_median),
                          noise_sd_max => Get(noise_sd_max)};
                 regression -> Row#{sigma => math:sqrt(Get(sigsq_mean)), rmse => Get(rmse), r_squared => Get('PseudoRsq')};
                 _ -> Row#{misclassification_error => Get(misclassification_error)}
             end}
    end).

-doc #{equiv => tidy(Model, #{})}.
-spec tidy(model() | wrapper() | bcf()) -> result([map()]).
tidy(Model) -> tidy(Model, #{}).

-doc """
R's `generics::tidy()`. Of a model of `bart_machine/3`: how much the trees use every feature, the most used first, a map `#{term, inclusion_proportion, count}` per feature: its share of
the splits and their number over all draws; with `type => trees` those of the trees that split on it.

Of a causal model (`bart_machine_causal/4`, or `bart_machine_bcf/4` in this node: a file holds the draws of the ATE only): the average effects, a map `#{term, estimate, std_error, conf_low, conf_high, n}` for each of `ate`, `att` and `atc`: the posterior
mean and standard deviation, the credible interval of the probability `conf_level` (by default that of `bart_machine_causal/4`, 0.95 of `bart_machine_bcf/4`) and the number of units averaged.
""".
-spec tidy(model() | wrapper() | bcf(), options()) -> result([map()]).
tidy({bartmachine_wrapper, _, _} = W, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [conf_level]),
        causal(W),
        {ok, #{conf_level := [Level]} = Summary} = wrapper_values(W),
        average_effects(Summary, maps:get(conf_level, Opts, Level))
    end);
tidy({bartmachine_bcf, _, _} = M, Opts) ->
    guarded(fun() ->
        check_keys(Opts, [conf_level]),
        {ok, Summary} = bcf_values(M),
        average_effects(Summary, maps:get(conf_level, Opts, 0.95))
    end);
tidy(Model, Opts) ->
    guarded(fun() ->
        {ok, Shares} = get_var_props_over_chain(Model, Opts),
        {ok, Counts} = get_var_counts_over_chain(Model, Opts),
        Rows = [#{term => Name, inclusion_proportion => Share, count => lists:sum(Of)} || {{Name, Share}, Of} <- lists:zip(Shares, transpose(Counts))],
        %% stable: ties stay in the order of the features
        {ok, lists:sort(fun(#{inclusion_proportion := A}, #{inclusion_proportion := B}) -> A >= B end, Rows)}
    end).

%% a causal forest's ate_draws are over all units; those of the average that leaves flagged units out, as the others do, have their own name
average_effects(#{averaged_ate_draws := ATE} = Summary, Level) -> average_effects(maps:remove(averaged_ate_draws, Summary#{ate_draws := ATE}), Level);
average_effects(#{ate_draws := ATE, att_draws := ATT, atc_draws := ATC, num_averaged := Ns}, Level) ->
    case bartmachine_nif:summarize_draws(doubles(draws, lists:append(transpose([ATE, ATT, ATC]))), 3, number(conf_level, Level)) of
        {ok, Bin} ->
            {ok, [#{term => Term, estimate => Mean, std_error => SD, conf_low => Low, conf_high => High, n => round(N)}
                  || {Term, [Mean, SD, Low, High], N} <- lists:zip3([ate, att, atc], rows(Bin, 3), Ns)]};
        Error -> Error
    end;
average_effects(_, _) -> invalid("tidy/2 needs a model that was fitted in this node: a file does not hold the draws of its average effects").

-doc """
R's `augment()` of a causal model (`bart_machine_causal/4`, `bart_machine_bcf/4`): what it adds to the covariates, a map per training row: `treatment`, `fitted` (the mean response under this treatment), `mu_0`, `mu_1`,
`cate`, `cate_sd`, `cate_lower`, `cate_upper` and `flagged` (whether the overlap rule flags the unit). `Treatment` is that which the model was fitted to, as it does not
keep it. Only for a model that was fitted in this node, not for one from a file or a binary.
""".
-spec augment(wrapper() | bcf(), [0 | 1]) -> result([map()]).
augment(W, Treatment) ->
    guarded(fun() ->
        Fit = case W of
                  {bartmachine_bcf, _, _} -> bcf_fit_results(W);
                  _ -> causal(W), fit_results(W)
              end,
        case Fit of
            {ok, #{mu_0 := Mu0, mu_1 := Mu1, cate_mean := Cate, cate_sd := SD, cate_lower := Lower, cate_upper := Upper, flagged := Flagged}} ->
                rows_of(treatment, Treatment, length(Mu0)),
                {ok, [#{treatment => Z, fitted => case Z == 1 of true -> M1; false -> M0 end, mu_0 => M0, mu_1 => M1, cate => C, cate_sd => S, cate_lower => L,
                        cate_upper => U, flagged => F /= 0}
                      || [Z, M0, M1, C, S, L, U, F] <- transpose([Treatment, Mu0, Mu1, Cate, SD, Lower, Upper, Flagged])]};
            {ok, _} -> invalid("augment/2 needs a model that was fitted in this node: one from a file does not know its training rows");
            Error -> Error
        end
    end).

causal(W) ->
    case kind(W) of
        causal -> ok;
        Kind -> invalid(io_lib:format("only a causal model has average effects; this one is of kind ~s", [Kind]))
    end.

-doc """
How the engine was built, what R's `bart_machine_build_info()` gives of it: a map of `version`, `compiler`, `openmp` (`~"true"` or `~"false"`), `kernels` (the vectorized
version of the inner loops in use on this processor) and `fast_math` (always `~"false"`).
""".
-spec bart_machine_build_info() -> #{atom() => binary()}.
bart_machine_build_info() ->
    {ok, Text} = bartmachine_nif:build_info(),
    maps:from_list([begin [Name, Value] = binary:split(Line, <<"=">>), {binary_to_atom(Name), Value} end
                    || Line <- binary:split(Text, <<"\n">>, [global, trim_all])]).

-doc "`set_bart_machine_gpu/1` with `auto`.".
-spec set_bart_machine_gpu() -> ok | {error, reason()}.
set_bart_machine_gpu() -> set_bart_machine_gpu(auto).

-doc """
Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the node (R's `set_bart_machine_gpu()`): `auto` for the best one there
is, `nvidia`, `amd`, `intel`, `apple`, or `off`, with which a node starts. It needs the GPU library, whose path is the environment variable `BARTMACHINE_GPU_LIBRARY` that the
node was started with. The CPU does the work whenever a GPU cannot: `bart_machine_gpu_status/0` says why.
""".
-spec set_bart_machine_gpu(atom()) -> ok | {error, reason()}.
set_bart_machine_gpu(Gpu) when is_atom(Gpu) -> bartmachine_nif:set_gpu(atom_to_binary(Gpu)).

-doc "The GPU that predicted last, or `CPU` and why; before the first prediction, what would be used (R's `bart_machine_gpu_status()`).".
-spec bart_machine_gpu_status() -> binary().
bart_machine_gpu_status() ->
    {ok, Text} = bartmachine_nif:gpu_status(),
    Text.

-doc """
The GPUs of this computer, best first (R's `bart_machine_gpu_devices()`), a map each: `name`, `vendor`, `backend`, `precision` (`~"double"` or `~"single"`), `integrated` (part of the
processor, which `auto` leaves out) and `memory` in bytes. Empty without the GPU library.
""".
-spec bart_machine_gpu_devices() -> [#{name := binary(), vendor := binary(), backend := binary(), precision := binary(), integrated := boolean(), memory := integer()}].
bart_machine_gpu_devices() ->
    {ok, Text} = bartmachine_nif:gpu_devices(),
    [begin
         [Name, Vendor, Backend, Precision, Integrated, Memory] = binary:split(Line, <<"\t">>, [global]),
         #{name => Name, vendor => Vendor, backend => Backend, precision => Precision, integrated => Integrated =:= <<"true">>, memory => binary_to_integer(Memory)}
     end || Line <- binary:split(Text, <<"\n">>, [global, trim_all])].
