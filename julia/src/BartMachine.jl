"""
Bayesian additive regression trees (BART): regression and classification with a sum of many small trees, whose posterior distribution gives
predictions with intervals, the importance of variables and more. A thin layer over the C++ engine of the R package bartMachine.

```julia
using BartMachine
model = fit(BartModel, X, y; seed = 1, num_chains = 4)   # X: any table, or a matrix
predict(model, X_new)
prediction_intervals(model, X_new)
```

See the manual, or `?fit`, `?BartModel`.
"""
module BartMachine

using Libdl: Libdl
using StatsAPI: StatsAPI, fit, predict
using Tables: Tables
import bartmachine_jll

export engine_sum, engine_mean, regression_errors, classification_errors
export BartModel, StopFlag, fit, predict, summary_text, num_rows, average_prediction, replicates, fit_array, predict_classes, posterior, credible_intervals, prediction_intervals, partial_dependence
export sigsqs, split_counts, inclusion_proportions, split_probabilities, split_concentrations, interaction_counts, convergence
export feature_names, training_columns, num_trees, num_samples, num_features, is_classification, class_names, set_classes!, engine_version
export default_options, cross_validate, fit_cv, permutation_test, select_variables, select_variables_cv, bytes, request!, reset!
export replicate_inclusion, replicate_interactions, rmse_by_num_trees, tree_shapes, num_iterations, num_chains, num_burn_in, sigsq_record, acceptance_record
export Figure, png_bytes, pixels, description, shapiro_wilk, plot_residuals_qq, plot_residuals, plot_y_vs_yhat, plot_sigsqs, plot_acceptance, plot_tree_num_nodes
export plot_tree_depths, plot_sigsq_histogram, plot_var_importance, plot_interactions, plot_partial_dependence, plot_rmse_by_num_trees
export plot_permutation_test, plot_variable_selection
export BartWrapperModel, fit_causal, fit_survival, fit_competing_risks, fit_recurrent, fit_hurdle, default_wrapper_options, model_summary, fit_results
export BartMulticlassModel, default_multiclass_options, multiclass_method, class_order, reference_class, class_probabilities, classification_errors, covariances
export var_importance
export ConvergenceDiagnostics, convergence_diagnostics, leaves, same_leaf, projection_weights, node_table, model_matrix, ols_residuals
export permutation_stop_after, linearity_test
export BartExtendedModel, fit_extended, fit_ordinal, extended_predictions, linear_part, cutpoints, aft_survival, tree_model, linear_covariates
export random_intercepts, is_censored, is_heteroskedastic, BartBcfModel, fit_bcf, default_bcf_options, num_effect_trees, estimated_propensity
export causal_effects, event_curves, hazard_ratio, recurrent_events, hurdle_predictions, kind, kind_of, load_model, roles, use_missing_data, event_level
export check_assumption_homoskedasticity, check_assumption_independence, check_assumption_error_normality, summary_values, tidy, glance, augment, build_info

include("library.jl")
include("data.jl")
include("options.jl")
include("model.jl")
include("studies.jl")
include("plots.jl")
include("wrappers.jl")
include("tuning.jl")
include("extended.jl")
include("nodes.jl")
include("checks.jl")

end
