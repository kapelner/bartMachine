-module(bartmachine_nif).
-moduledoc false.

%% The functions of c_src/bartmachine_nif.cpp. Use the module bartmachine.

-export([version/0, default_options/0, stop_new/0, stop_set/2, build_call/2, build_progress/4, build_look/2, fit/7, serialize/1, deserialize/1, set_labels/2, info/1, data/2, predict/7, study/8, plot/1,
         figure/5, shapiro_wilk/1, serialize_version/2, default_wrapper_options/0, fit_wrapper/9, wrapper_serialize/1,
         wrapper_deserialize/1, kind_of/1, wrapper_info/1, wrapper_call/5, default_multiclass_options/0, fit_multiclass/10,
         multiclass_serialize/1, multiclass_deserialize/1, multiclass_info/1, multiclass_call/5, multiclass_errors/3, reduce/6, errors/3, average_prediction/6, replicates/8, summary/4,
         model_call/5, permutation_stop_after/2, permutations_warning/2, unreliable_means_warning/2, new_data_warning/3, fit_warning/1,
         fit_extended/9, extended_serialize/1, extended_deserialize/1, extended_info/1, extended_call/5, default_bcf_options/0,
         fit_bcf/8, bcf_serialize/1, bcf_deserialize/1, bcf_info/1, bcf_call/5,
         bcf_fit_messages/1, build_info/0, set_gpu/1, gpu_status/0, gpu_devices/0, summary_values/2, held_out/9, summarize_draws/3, assumption_tests/0, check/6,
         check_model/8, check_finish/3, check_text/2, check_figure/2,
         tree_illustrations/4]).
-on_load(init/0).
-nifs([version/0, default_options/0, stop_new/0, stop_set/2, build_call/2, build_progress/4, build_look/2, fit/7, serialize/1, deserialize/1, set_labels/2, info/1, data/2, predict/7, study/8, plot/1,
       figure/5, shapiro_wilk/1, serialize_version/2, default_wrapper_options/0, fit_wrapper/9, wrapper_serialize/1, wrapper_deserialize/1,
       kind_of/1, wrapper_info/1, wrapper_call/5, default_multiclass_options/0, fit_multiclass/10, multiclass_serialize/1,
       multiclass_deserialize/1, multiclass_info/1, multiclass_call/5, multiclass_errors/3, reduce/6, errors/3, average_prediction/6, replicates/8, summary/4,
         model_call/5, permutation_stop_after/2, permutations_warning/2, unreliable_means_warning/2, new_data_warning/3, fit_warning/1,
         fit_extended/9, extended_serialize/1, extended_deserialize/1, extended_info/1, extended_call/5, default_bcf_options/0,
         fit_bcf/8, bcf_serialize/1, bcf_deserialize/1, bcf_info/1, bcf_call/5,
         bcf_fit_messages/1, build_info/0, set_gpu/1, gpu_status/0, gpu_devices/0, summary_values/2, held_out/9, summarize_draws/3, assumption_tests/0, check/6,
         check_model/8, check_finish/3, check_text/2, check_figure/2,
         tree_illustrations/4]).

init() ->
    Dir = case code:priv_dir(bartmachine) of
              {error, bad_name} -> filename:join(filename:dirname(filename:dirname(code:which(?MODULE))), "priv");
              Path -> Path
          end,
    erlang:load_nif(filename:join(Dir, "bartmachine_nif"), 0).

version() -> erlang:nif_error(not_loaded).
default_options() -> erlang:nif_error(not_loaded).
stop_new() -> erlang:nif_error(not_loaded).
stop_set(_, _) -> erlang:nif_error(not_loaded).
build_call(_, _) -> erlang:nif_error(not_loaded).
build_progress(_, _, _, _) -> erlang:nif_error(not_loaded).
build_look(_, _) -> erlang:nif_error(not_loaded).
fit(_, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
serialize(_) -> erlang:nif_error(not_loaded).
deserialize(_) -> erlang:nif_error(not_loaded).
set_labels(_, _) -> erlang:nif_error(not_loaded).
info(_) -> erlang:nif_error(not_loaded).
data(_, _) -> erlang:nif_error(not_loaded).
predict(_, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
study(_, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
plot(_) -> erlang:nif_error(not_loaded).
figure(_, _, _, _, _) -> erlang:nif_error(not_loaded).
shapiro_wilk(_) -> erlang:nif_error(not_loaded).
serialize_version(_, _) -> erlang:nif_error(not_loaded).
default_wrapper_options() -> erlang:nif_error(not_loaded).
fit_wrapper(_, _, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
wrapper_serialize(_) -> erlang:nif_error(not_loaded).
wrapper_deserialize(_) -> erlang:nif_error(not_loaded).
kind_of(_) -> erlang:nif_error(not_loaded).
wrapper_info(_) -> erlang:nif_error(not_loaded).
wrapper_call(_, _, _, _, _) -> erlang:nif_error(not_loaded).
default_multiclass_options() -> erlang:nif_error(not_loaded).
fit_multiclass(_, _, _, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
multiclass_serialize(_) -> erlang:nif_error(not_loaded).
multiclass_deserialize(_) -> erlang:nif_error(not_loaded).
multiclass_info(_) -> erlang:nif_error(not_loaded).
multiclass_call(_, _, _, _, _) -> erlang:nif_error(not_loaded).
multiclass_errors(_, _, _) -> erlang:nif_error(not_loaded).
reduce(_, _, _, _, _, _) -> erlang:nif_error(not_loaded).
average_prediction(_, _, _, _, _, _) -> erlang:nif_error(not_loaded).
replicates(_, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
summary(_, _, _, _) -> erlang:nif_error(not_loaded).
errors(_, _, _) -> erlang:nif_error(not_loaded).
model_call(_, _, _, _, _) -> erlang:nif_error(not_loaded).
permutation_stop_after(_, _) -> erlang:nif_error(not_loaded).
permutations_warning(_, _) -> erlang:nif_error(not_loaded).
unreliable_means_warning(_, _) -> erlang:nif_error(not_loaded).
new_data_warning(_, _, _) -> erlang:nif_error(not_loaded).
fit_warning(_) -> erlang:nif_error(not_loaded).
fit_extended(_, _, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
extended_serialize(_) -> erlang:nif_error(not_loaded).
extended_deserialize(_) -> erlang:nif_error(not_loaded).
extended_info(_) -> erlang:nif_error(not_loaded).
extended_call(_, _, _, _, _) -> erlang:nif_error(not_loaded).
default_bcf_options() -> erlang:nif_error(not_loaded).
fit_bcf(_, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
bcf_serialize(_) -> erlang:nif_error(not_loaded).
bcf_deserialize(_) -> erlang:nif_error(not_loaded).
bcf_info(_) -> erlang:nif_error(not_loaded).
bcf_call(_, _, _, _, _) -> erlang:nif_error(not_loaded).
bcf_fit_messages(_) -> erlang:nif_error(not_loaded).
build_info() -> erlang:nif_error(not_loaded).
set_gpu(_) -> erlang:nif_error(not_loaded).
gpu_status() -> erlang:nif_error(not_loaded).
gpu_devices() -> erlang:nif_error(not_loaded).
summary_values(_, _) -> erlang:nif_error(not_loaded).
held_out(_, _, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
summarize_draws(_, _, _) -> erlang:nif_error(not_loaded).
assumption_tests() -> erlang:nif_error(not_loaded).
check(_, _, _, _, _, _) -> erlang:nif_error(not_loaded).
check_model(_, _, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
check_finish(_, _, _) -> erlang:nif_error(not_loaded).
check_text(_, _) -> erlang:nif_error(not_loaded).
check_figure(_, _) -> erlang:nif_error(not_loaded).
tree_illustrations(_, _, _, _) -> erlang:nif_error(not_loaded).
