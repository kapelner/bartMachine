"""
Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with intervals, the importance of variables and more. A thin layer over the C++ engine of the R package bartMachine.

```julia
using BartMachine
model = bart_machine(X, y; seed = 1, num_chains = 4)   # X: any table, or a matrix
predict(model, X_new)
calc_prediction_intervals(model, X_new)
```

The functions have the names of R's. See the manual, or `?bart_machine`, `?BartModel`.
"""
module BartMachine

using Libdl: Libdl
using StatsAPI: StatsAPI, fit, predict
using Tables: Tables
import MLJModelInterface as MMI
import bartmachine_jll

# R's functions, by R's names
export bart_machine, bart_machine_multiclass, bart_machine_extended, bart_machine_ordinal, bart_machine_cv, bart_machine_arr, predict_bart_machine_arr
export bart_machine_causal, bart_machine_survival, bart_machine_competing_risks, bart_machine_recurrent, bart_machine_hurdle, bart_machine_count, bart_machine_bcf
export k_fold_cv, var_selection_by_permute, var_selection_by_permute_cv, cov_importance_test, linearity_test, investigate_var_importance, interaction_investigator
export rmse_by_num_trees, dummify_data, predict, predict_class, bart_predict_for_test_data, bart_machine_get_posterior, bart_machine_get_sd_posterior
export calc_credible_intervals, calc_prediction_intervals, pd_plot, plot_convergence_diagnostics, plot_y_vs_yhat, get_sigsqs, get_var_counts_over_chain
export get_var_props_over_chain, get_linear_part, get_cutpoints, get_error_density, bart_machine_aft_survival, bart_machine_hazard_ratio, bcf_effects, extract_raw_node_data
export node_prediction_training_data_indices, get_projection_weights, bart_machine_convergence_diagnostics, check_assumption_homoskedasticity
export check_calibration, log_predictive_density, check_posterior_predictive, check_survival_predictions, check_causal_assumptions, check_systematic_error_regions, check_extrapolation
export check_assumption_independence, check_assumption_error_normality, summary_values, tidy, glance, augment, bart_machine_build_info, bart_machine_save, bart_machine_load
export bart_machine_progress, bart_machine_watch, bart_machine_stop, bart_machine_wait
export set_bart_machine_gpu, bart_machine_gpu_status, bart_machine_gpu_devices
# The models, their options and what they are
export BartModel, BartMulticlassModel, BartWrapperModel, BartExtendedModel, BartBcfModel, BartMachineBuild, StopFlag, request!, reset!, fit
export default_options, default_multiclass_options, default_wrapper_options, default_bcf_options, engine_version
export feature_names, training_columns, num_rows, num_trees, num_samples, num_features, num_iterations, num_chains, num_burn_in, is_classification, class_names, set_classes!
export kind, kind_of, bytes, roles, use_missing_data, event_level, multiclass_method, class_order, reference_class, covariances, tree_model, linear_covariates
export random_intercepts, is_censored, is_heteroskedastic, is_log_response, model_quantile, has_nonparametric_errors, num_effect_trees, estimated_propensity, fit_results, extended_predictions, class_probabilities
# The model types of MLJ
export BartRegressor, BartClassifier
# What R has no function for
export engine_sum, engine_mean, regression_errors, classification_errors, replicates, split_probabilities, split_concentrations, interaction_counts, convergence
export tree_shapes, sigsq_record, acceptance_record, ConvergenceDiagnostics, leaves, ols_residuals, permutation_stop_after, shapiro_wilk
export Figure, png_bytes, pixels, description, plot_check_assumption_error_normality, plot_check_assumption_homoskedasticity, plot_sigsqs_histogram, plot_investigate_var_importance, plot_interaction_investigator
export plot_rmse_by_num_trees, plot_cov_importance_test, plot_var_selection_by_permute
export BartCheck, plot_check_calibration, plot_check_posterior_predictive, plot_check_survival_predictions, plot_check_causal_assumptions, plot_check_systematic_error_regions
export plot_check_extrapolation

include("library.jl")
include("data.jl")
include("options.jl")
include("model.jl")
include("studies.jl")
include("plots.jl")
include("wrappers.jl")
include("tuning.jl")
include("extended.jl")
include("background.jl")
include("ordinal.jl")
include("nodes.jl")
include("checks.jl")
include("model_checks.jl")
include("mlj.jl")

end
