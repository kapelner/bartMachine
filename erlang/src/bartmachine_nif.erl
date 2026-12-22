-module(bartmachine_nif).
-moduledoc false.

%% The functions of c_src/bartmachine_nif.cpp. Use the module bartmachine.

-export([version/0, default_options/0, stop_new/0, stop_set/2, fit/7, serialize/1, deserialize/1, info/1, data/2, predict/7, study/8, plot/1,
         figure/5, shapiro_wilk/1, serialize_version/2, default_wrapper_options/0, fit_wrapper/9, wrapper_serialize/1,
         wrapper_deserialize/1, kind_of/1, wrapper_info/1, wrapper_call/5, default_multiclass_options/0, fit_multiclass/10,
         multiclass_serialize/1, multiclass_deserialize/1, multiclass_info/1, multiclass_call/5, multiclass_errors/3, reduce/6, errors/3, average_prediction/6, replicates/8, summary/4,
         model_call/5, permutation_stop_after/2, permutations_warning/2, new_data_warning/3]).
-on_load(init/0).
-nifs([version/0, default_options/0, stop_new/0, stop_set/2, fit/7, serialize/1, deserialize/1, info/1, data/2, predict/7, study/8, plot/1,
       figure/5, shapiro_wilk/1, serialize_version/2, default_wrapper_options/0, fit_wrapper/9, wrapper_serialize/1, wrapper_deserialize/1,
       kind_of/1, wrapper_info/1, wrapper_call/5, default_multiclass_options/0, fit_multiclass/10, multiclass_serialize/1,
       multiclass_deserialize/1, multiclass_info/1, multiclass_call/5, multiclass_errors/3, reduce/6, errors/3, average_prediction/6, replicates/8, summary/4,
         model_call/5, permutation_stop_after/2, permutations_warning/2, new_data_warning/3]).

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
fit(_, _, _, _, _, _, _) -> erlang:nif_error(not_loaded).
serialize(_) -> erlang:nif_error(not_loaded).
deserialize(_) -> erlang:nif_error(not_loaded).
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
new_data_warning(_, _, _) -> erlang:nif_error(not_loaded).
