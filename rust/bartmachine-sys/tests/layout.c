/* What tests/layout.rs compares with the declarations in src/lib.rs. The compiler checks the types of the functions. */
#include "bart.h"

#include <stdio.h>

static const char* (*last_error)(void) = bart_last_error;
static const char* (*version)(void) = bart_version;
static int32_t (*regression_errors)(const double*, const double*, int32_t, double*) = bart_regression_errors;
static int32_t (*quantile_errors)(const double*, const double*, int32_t, double, double*) = bart_quantile_errors;
static int32_t (*classification_errors)(const double*, const double*, int32_t, double, int32_t*, double*) = bart_classification_errors;
static int32_t (*reduce)(const double*, int32_t, int32_t, int32_t, int32_t, int32_t, double*) = bart_reduce;
static bart_table* (*table_new)(int32_t) = bart_table_new;
static void (*table_free)(bart_table*) = bart_table_free;
static int32_t (*add_numbers)(bart_table*, const char*, const double*) = bart_table_add_numbers;
static int32_t (*add_factor)(bart_table*, const char*, const int32_t*, const char* const*, int32_t) = bart_table_add_factor;
static void (*options_default)(bart_options*, size_t) = bart_options_default;
static void (*set_interrupt)(int (*)(void*), void*) = bart_set_interrupt;
static bart_stop* (*stop_new)(void) = bart_stop_new;
static void (*stop_free)(bart_stop*) = bart_stop_free;
static void (*stop_request)(bart_stop*) = bart_stop_request;
static void (*stop_reset)(bart_stop*) = bart_stop_reset;
static void (*set_stop)(const bart_stop*) = bart_set_stop;
static int32_t (*fit)(const bart_table*, const double*, const bart_options*, int32_t, int (*)(double, void*), void*, bart_model**) = bart_fit;
static int32_t (*replicates)(const bart_table*, const double*, const bart_options*, int32_t, int32_t, int (*)(double, void*), void*,
                             bart_model**) = bart_replicates;
static void (*model_free)(bart_model*) = bart_free;
static int32_t (*save)(const bart_model*, const char*) = bart_save;
static int32_t (*load)(const char*, bart_model**) = bart_load;
static int32_t (*serialize)(const bart_model*, unsigned char*, size_t*) = bart_serialize;
static int32_t (*deserialize)(const unsigned char*, size_t, bart_model**) = bart_deserialize;
static int32_t (*number_of[])(const bart_model*) = {bart_is_classification, bart_num_samples, bart_num_trees, bart_num_columns, bart_num_features};
static const char* (*name_of[])(const bart_model*, int32_t) = {bart_column_name, bart_feature_name};
static int32_t (*num_levels)(const bart_model*, int32_t) = bart_column_num_levels;
static const char* (*level)(const bart_model*, int32_t, int32_t) = bart_column_level;
static int32_t (*predict[])(const bart_model*, const bart_table*, int32_t, double*) = {bart_predict, bart_posterior};
static int32_t (*predict_via)(const bart_model*, const bart_table*, int32_t, int32_t, double*) = bart_predict_via;
static int32_t (*average_prediction)(const bart_model* const*, int32_t, const bart_table*, int32_t, double*) = bart_average_prediction;
static int32_t (*credible)(const bart_model*, const bart_table*, double, int32_t, double*) = bart_credible_intervals;
static int32_t (*prediction)(const bart_model*, const bart_table*, double, int32_t, int32_t, double*) = bart_prediction_intervals;
static int32_t (*dependence)(const bart_model*, const bart_table*, int32_t, const double*, int32_t, int32_t, double*) = bart_partial_dependence;
static int32_t (*doubles_of[])(const bart_model*, double*) = {bart_sigsqs, bart_convergence};
static int32_t (*counts_of[])(const bart_model*, int32_t*) = {bart_split_counts, bart_interaction_counts};
static int32_t (*cross_validate)(const bart_table*, const double*, const bart_options*, const bart_grid*, const int32_t*, int32_t, int32_t,
                                 int (*)(double, void*), void*, double*) = bart_cross_validate;
static int32_t (*permutation_test)(const bart_table*, const double*, const bart_options*, const int32_t*, int32_t, int32_t, int32_t,
                                   int (*)(double, void*), void*, double*, double*, double*) = bart_permutation_test;
static int32_t (*count_features)(const bart_table*, const bart_options*, int32_t*) = bart_count_features;
static int32_t (*select_variables)(const bart_table*, const double*, const bart_options*, int32_t, int32_t, int32_t, double, int32_t,
                                   int (*)(double, void*), void*, double*, int32_t*) = bart_select_variables;

static int32_t (*tree_shapes)(const bart_model*, int32_t*, int32_t*) = bart_tree_shapes;
static int32_t (*record_size[])(const bart_model*) = {bart_num_iterations, bart_num_chains, bart_num_burn_in};
static int32_t (*records[])(const bart_model*, double*) = {bart_sigsq_record, bart_acceptance_record};
static int32_t (*names_of)(const bart_table*, const bart_options*, char*, size_t*) = bart_feature_names_of;
static int32_t (*replicate_inclusion)(const bart_table*, const double*, const bart_options*, int32_t, int32_t, int32_t, int (*)(double, void*), void*,
                                      double*) = bart_replicate_inclusion;
static int32_t (*replicate_interactions)(const bart_table*, const double*, const bart_options*, int32_t, int32_t, int (*)(double, void*), void*, double*,
                                         double*) = bart_replicate_interactions;
static int32_t (*rmse_by_num_trees)(const bart_table*, const double*, const bart_options*, const int32_t*, int32_t, int32_t, int32_t, double, int32_t,
                                    int (*)(double, void*), void*, double*) = bart_rmse_by_num_trees;
static int32_t (*with_cutoffs)(const bart_table*, const double*, const bart_options*, int32_t, int32_t, int32_t, double, int32_t,
                               int (*)(double, void*), void*, double*, int32_t*, double*, double*, double*) = bart_select_variables_with_cutoffs;
static void (*figure_free)(bart_figure*) = bart_figure_free;
static int32_t (*render)(const bart_figure*, int32_t, int32_t, double, uint8_t*) = bart_figure_render;
static int32_t (*png)(const bart_figure*, int32_t, int32_t, double, uint8_t*, size_t*) = bart_figure_png;
static int32_t (*json)(const bart_figure*, char*, size_t*) = bart_figure_json;
static int32_t (*convergence_diagnostics)(const bart_model*, const bart_table*, int32_t, const int32_t*, double, double, double, double, int32_t,
                                         bart_results**) = bart_convergence_diagnostics;
static int32_t (*convergence_text)(const bart_results*, int32_t, char*, size_t*) = bart_convergence_text;
static int32_t (*leaves)(const bart_model*, const bart_table*, int32_t*) = bart_leaves;
static int32_t (*model_matrix)(const bart_table*, const bart_options*, double*) = bart_model_matrix;
static int32_t (*multiclass_summary)(const bart_multiclass*, char*, size_t*) = bart_multiclass_summary;
static int32_t (*node_table)(const bart_model*, const bart_table*, int32_t, bart_results**) = bart_node_table;
static int32_t (*linearity_test)(const bart_table*, const double*, const bart_options*, int32_t, int32_t, int32_t, int (*)(double, void*), void*,
                                 double*, double*, int32_t*, double*) = bart_linearity_test;
static int32_t (*ols_residuals)(const bart_table*, const double*, double*) = bart_ols_residuals;
static int32_t (*stop_after)(double, int32_t, int32_t*) = bart_permutation_stop_after;
static int32_t (*permutation_test_ex)(const bart_table*, const double*, const bart_options*, const int32_t*, int32_t, int32_t, int32_t, int32_t,
                                      int (*)(double, void*), void*, double*, double*, int32_t*, double*) = bart_permutation_test_ex;
static int32_t (*projection_weights)(const bart_model*, const bart_table*, const bart_table*, int32_t, double*) = bart_projection_weights;
static int32_t (*same_leaf)(const bart_model*, const bart_table*, const bart_table*, uint8_t*) = bart_same_leaf;
static int32_t (*wrapper_summary_text)(const bart_wrapper*, char*, size_t*) = bart_wrapper_summary_text;
static int32_t (*summary)(const bart_model*, const char*, const char*, double, char*, size_t*) = bart_summary;
static int32_t (*num_rows)(const bart_model*) = bart_num_rows;
static int32_t (*png_of)(const uint8_t*, int32_t, int32_t, uint8_t*, size_t*) = bart_png_of;
static int32_t (*plot_qq)(const double*, int32_t, bart_figure**) = bart_plot_residuals_qq;
static int32_t (*plot_vs)(const double*, const double*, int32_t, int32_t, bart_figure**) = bart_plot_residuals_vs;
static int32_t (*plot_model[])(const bart_model*, bart_figure**) = {bart_plot_sigsqs, bart_plot_acceptance, bart_plot_tree_num_nodes, bart_plot_tree_depths};
static int32_t (*plot_y)(const double*, const double*, const double*, const double*, int32_t, int32_t, double, int32_t, bart_figure**) = bart_plot_y_vs_yhat;
static int32_t (*plot_histogram)(const bart_model*, double, int32_t, bart_figure**) = bart_plot_sigsq_histogram;
static int32_t (*plot_features[])(const char* const*, const double*, const double*, int32_t, int32_t, int32_t, bart_figure**) = {bart_plot_var_importance,
                                                                                                                             bart_plot_interactions};
static int32_t (*plot_dependence)(const double*, int32_t, const double*, int32_t, double, const char*, int32_t, bart_figure**) = bart_plot_partial_dependence;
static int32_t (*plot_rmse)(const int32_t*, int32_t, const double*, int32_t, int32_t, bart_figure**) = bart_plot_rmse_by_num_trees;
static int32_t (*plot_test)(double, const double*, int32_t, double, int32_t, int32_t, const char*, bart_figure**) = bart_plot_permutation_test;
static int32_t (*plot_selection)(const char* const*, int32_t, const double*, const int32_t*, const double*, double, const double*, int32_t,
                                 bart_figure**) = bart_plot_variable_selection;
static int32_t (*print_tree_illustrations)(const bart_model*, const char*, bart_progress, void*) = bart_print_tree_illustrations;
static int32_t (*tree_illustration)(const bart_model*, int32_t, uint8_t*, size_t*) = bart_tree_illustration;
static int32_t (*tree_layout_json)(const bart_model*, int32_t, char*, size_t*) = bart_tree_layout_json;
static int32_t (*tree_illustrations_message)(const bart_model*, char*, size_t*) = bart_tree_illustrations_message;
static int32_t (*shapiro_wilk)(const double*, int32_t, double*, double*) = bart_shapiro_wilk;
static int32_t (*save_version)(const bart_model*, const char*, int32_t) = bart_save_version;
static int32_t (*num_labels_)(const bart_model*) = bart_num_labels;
static const char* (*label_)(const bart_model*, int32_t) = bart_label;
static int32_t (*set_labels_)(bart_model*, const char* const*) = bart_set_labels;
static int32_t (*serialize_version)(const bart_model*, int32_t, unsigned char*, size_t*) = bart_serialize_version;
static void (*results_free)(bart_results*) = bart_results_free;
static int32_t (*results_count)(const bart_results*) = bart_results_count;
static const char* (*results_name)(const bart_results*, int32_t) = bart_results_name;
static int32_t (*results_index)(const bart_results*, const char*) = bart_results_index;
static int32_t (*results_num_dims)(const bart_results*, int32_t) = bart_results_num_dims;
static int64_t (*results_size[])(const bart_results*, int32_t) = {bart_results_length};
static int64_t (*results_dim)(const bart_results*, int32_t, int32_t) = bart_results_dim;
static const double* (*results_values)(const bart_results*, int32_t) = bart_results_values;
static void (*wrapper_options_default)(bart_wrapper_options*, size_t) = bart_wrapper_options_default;
static int32_t (*fit_causal)(const bart_table*, const double*, const double*, const bart_options*, const bart_wrapper_options*, int32_t,
                             int (*)(double, void*), void*, bart_wrapper**) = bart_fit_causal;
static int32_t (*fit_events)(const bart_table*, const double*, const int32_t*, const bart_options*, const bart_wrapper_options*, int32_t,
                             int (*)(double, void*), void*, bart_wrapper**) = bart_fit_events;
static int32_t (*fit_recurrent)(const bart_table*, const int32_t*, const double*, const double*, const bart_options*, const bart_wrapper_options*,
                                int32_t, int (*)(double, void*), void*, bart_wrapper**) = bart_fit_recurrent;
static int32_t (*fit_hurdle)(const bart_table*, const double*, const bart_options*, const bart_wrapper_options*, int32_t, int (*)(double, void*), void*,
                             bart_wrapper**) = bart_fit_hurdle;
static int32_t (*fit_count)(const bart_table*, const double*, const bart_options*, const bart_wrapper_options*, int32_t, int (*)(double, void*), void*,
                            bart_wrapper**) = bart_fit_count;
static void (*wrapper_free)(bart_wrapper*) = bart_wrapper_free;
static int32_t (*wrapper_save)(const bart_wrapper*, const char*) = bart_wrapper_save;
static int32_t (*wrapper_load)(const char*, bart_wrapper**) = bart_wrapper_load;
static int32_t (*wrapper_serialize)(const bart_wrapper*, unsigned char*, size_t*) = bart_wrapper_serialize;
static int32_t (*wrapper_deserialize)(const unsigned char*, size_t, bart_wrapper**) = bart_wrapper_deserialize;
static int32_t (*kind_of)(const unsigned char*, size_t, int32_t*) = bart_kind_of;
static int32_t (*kind_of_file)(const char*, int32_t*) = bart_kind_of_file;
static const char* (*kind_name)(int32_t) = bart_kind_name;
static int32_t (*wrapper_numbers[])(const bart_wrapper*) = {bart_wrapper_kind, bart_wrapper_use_missing_data, bart_wrapper_num_samples,
                                                           bart_wrapper_num_roles, bart_wrapper_num_columns, bart_wrapper_num_features};
static const char* (*wrapper_names[])(const bart_wrapper*, int32_t) = {bart_wrapper_role, bart_wrapper_column_name, bart_wrapper_feature_name};
static int32_t (*wrapper_per[])(const bart_wrapper*, int32_t) = {bart_wrapper_num_trees, bart_wrapper_column_num_levels};
static const char* (*wrapper_level)(const bart_wrapper*, int32_t, int32_t) = bart_wrapper_column_level;
static const char* (*wrapper_event_level)(const bart_wrapper*) = bart_wrapper_event_level;
static int32_t (*wrapper_results[])(const bart_wrapper*, bart_results**) = {bart_wrapper_summary, bart_wrapper_fit_results};
static int32_t (*causal_effects)(const bart_wrapper*, const bart_table*, const double*, double, int32_t, bart_results**) = bart_wrapper_causal_effects;
static int32_t (*event_curves)(const bart_wrapper*, const bart_table*, double, double, int32_t, bart_results**) = bart_wrapper_event_curves;
static int32_t (*hazard_ratio)(const bart_wrapper*, const bart_table*, const bart_table*, int32_t, double, int32_t, bart_results**) =
    bart_wrapper_hazard_ratio;
static int32_t (*recurrent)(const bart_wrapper*, const bart_table*, const int32_t*, const double*, const double*, double, int32_t, bart_results**) =
    bart_wrapper_recurrent;
static void (*multiclass_options_default)(bart_multiclass_options*, size_t) = bart_multiclass_options_default;
static int32_t (*fit_multiclass)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_multiclass_options*,
                                 int32_t, int (*)(double, void*), void*, bart_multiclass**) = bart_fit_multiclass;
static void (*multiclass_free)(bart_multiclass*) = bart_multiclass_free;
static int32_t (*multiclass_save)(const bart_multiclass*, const char*) = bart_multiclass_save;
static int32_t (*multiclass_load)(const char*, bart_multiclass**) = bart_multiclass_load;
static int32_t (*multiclass_serialize)(const bart_multiclass*, unsigned char*, size_t*) = bart_multiclass_serialize;
static int32_t (*multiclass_deserialize)(const unsigned char*, size_t, bart_multiclass**) = bart_multiclass_deserialize;
static int32_t (*multiclass_numbers[])(const bart_multiclass*) = {bart_multiclass_kind, bart_multiclass_method, bart_multiclass_num_classes,
                                                                bart_multiclass_num_samples, bart_multiclass_num_trees, bart_multiclass_reference_class,
                                                                bart_multiclass_num_columns, bart_multiclass_num_features};
static const char* (*multiclass_names[])(const bart_multiclass*, int32_t) = {bart_multiclass_class_label, bart_multiclass_column_name,
                                                                           bart_multiclass_feature_name};
static int32_t (*multiclass_class_order)(const bart_multiclass*, int32_t*) = bart_multiclass_class_order;
static int32_t (*multiclass_num_levels)(const bart_multiclass*, int32_t) = bart_multiclass_column_num_levels;
static const char* (*multiclass_level)(const bart_multiclass*, int32_t, int32_t) = bart_multiclass_column_level;
static int32_t (*multiclass_probabilities)(const bart_multiclass*, const bart_table*, int32_t, double*, double*) = bart_multiclass_probabilities;
static int32_t (*multiclass_intervals)(const bart_multiclass*, const bart_table*, double, int32_t, double*) = bart_multiclass_credible_intervals;
static int32_t (*multiclass_fit_results)(const bart_multiclass*, bart_results**) = bart_multiclass_fit_results;
static int32_t (*multiclass_errors)(const int32_t*, const double*, int32_t, int32_t, bart_results**) = bart_multiclass_errors;
static int32_t (*multiclass_partial_dependence)(const bart_multiclass*, const bart_table*, int32_t, const double*, int32_t, int32_t, double*) =
    bart_multiclass_partial_dependence;
static int32_t (*multiclass_inclusion)(const bart_multiclass*, int32_t, bart_results**) = bart_multiclass_inclusion;
static int32_t (*multiclass_permutation_test)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*,
                                              const bart_multiclass_options*, const int32_t*, int32_t, int32_t, int32_t, int (*)(double, void*), void*,
                                              double*, double*, double*) = bart_multiclass_permutation_test;
static int32_t (*plot_multiclass_partial_dependence)(const double*, int32_t, const double*, int32_t, const char* const*, int32_t, double, const char*,
                                                     bart_figure**) = bart_plot_multiclass_partial_dependence;
static int32_t (*plot_multiclass_var_importance)(const char* const*, const double*, int32_t, int32_t, bart_figure**) = bart_plot_multiclass_var_importance;
static int32_t (*plot_multiclass_permutation_test)(double, const double*, int32_t, double, const char*, bart_figure**) = bart_plot_multiclass_permutation_test;
static int32_t (*multiclass_covariances)(const bart_multiclass*, double*) = bart_multiclass_covariances;
static int32_t (*hurdle)(const bart_wrapper*, const bart_table*, double, const int32_t*, int32_t, int32_t, bart_results**) = bart_wrapper_hurdle;
static int32_t (*count)(const bart_wrapper*, const bart_table*, const double*, double, int32_t, int32_t, bart_results**) = bart_wrapper_count;
static int32_t (*fit_messages)(const bart_table*, const bart_options*, const char*, int32_t, char*, size_t*) = bart_fit_messages;
static int32_t (*permutations_warning)(int32_t, double, char*, size_t*) = bart_permutations_warning;
static int32_t (*unreliable_means_warning)(int32_t, int32_t, char*, size_t*) = bart_unreliable_means_warning;
static int32_t (*new_data_warning)(const bart_model*, const bart_table*, char*, size_t*) = bart_new_data_warning;
static int32_t (*wrapper_new_data_warning)(const bart_wrapper*, const bart_table*, char*, size_t*) = bart_wrapper_new_data_warning;
static int32_t (*multiclass_new_data_warning)(const bart_multiclass*, const bart_table*, char*, size_t*) = bart_multiclass_new_data_warning;
static int32_t (*multiclass_fit_messages)(int32_t, const bart_multiclass_options*, char*, size_t*) = bart_multiclass_fit_messages;
static int32_t (*k_fold_cv)(const bart_table*, const double*, const bart_options*, const bart_grid*, const int32_t*, int32_t, int32_t, double,
                            int32_t, int (*)(double, void*), void*, bart_results**) = bart_k_fold_cv;
static void (*cv_options_default)(bart_cv_options*, size_t) = bart_cv_options_default;
static int32_t (*fit_cv)(const bart_table*, const double*, const bart_options*, const bart_cv_options*, int32_t, int (*)(double, void*), void*,
                         bart_model**, bart_results**) = bart_fit_cv;
static int32_t (*cv_messages)(const bart_options*, const bart_cv_options*, const bart_results*, char*, size_t*) = bart_cv_messages;
static int32_t (*fit_multiclass_cv)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*,
                                    const bart_multiclass_options*, const bart_cv_options*, int32_t, int (*)(double, void*), void*,
                                    bart_multiclass**, bart_results**) = bart_fit_multiclass_cv;
static int32_t (*multiclass_cv_messages)(const bart_options*, const bart_multiclass_options*, const bart_cv_options*, const bart_results*,
                                         char*, size_t*) = bart_multiclass_cv_messages;
static int32_t (*select_variables_cv)(const bart_table*, const double*, const bart_options*, const int32_t*, int32_t, int32_t, int32_t, int32_t,
                                      double, int32_t, double, int32_t, int (*)(double, void*), void*, bart_results**) = bart_select_variables_cv;
static int32_t (*inclusion_counts)(const bart_model*, int32_t, int32_t*) = bart_inclusion_counts;
static int32_t (*inclusion_shares)(const bart_model*, int32_t, double*) = bart_inclusion_shares;
static int32_t (*split_probabilities)(const bart_model*, double*) = bart_split_probabilities;
static int32_t (*split_concentrations)(const bart_model*, double*) = bart_split_concentrations;
static int32_t (*scaled_projection_weights)(const bart_model*, const bart_table*, const double*, const bart_table*, int32_t, double*) = bart_scaled_projection_weights;
static int32_t (*multiclass_convergence_diagnostics)(const bart_multiclass*, const bart_table*, int32_t, const int32_t*, double, double, double,
                                                     double, int32_t, bart_results**) = bart_multiclass_convergence_diagnostics;
static int32_t (*multiclass_convergence_text)(const bart_multiclass*, const bart_results*, int32_t, char*, size_t*) = bart_multiclass_convergence_text;
static void (*extended_options_default_)(bart_extended_options*, size_t) = bart_extended_options_default;
static int32_t (*fit_extended_)(const bart_table*, const double*, const char* const*, const bart_options*, const bart_extended_options*,
                                int32_t, int (*)(double, void*), void*, bart_extended**) = bart_fit_extended;
static int32_t (*fit_ordinal_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*,
                               const bart_extended_options*, int32_t, int (*)(double, void*), void*, bart_extended**) = bart_fit_ordinal;
static int32_t (*build_supported)(void) = bart_build_supported;
static int32_t (*fit_start)(const bart_table*, const double*, const bart_options*, int32_t, bart_build**) = bart_fit_start;
static int32_t (*fit_extended_start)(const bart_table*, const double*, const char* const*, const bart_options*, const bart_extended_options*, int32_t,
                                     bart_build**) = bart_fit_extended_start;
static int32_t (*fit_ordinal_start)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_extended_options*, int32_t,
                                    bart_build**) = bart_fit_ordinal_start;
static int32_t (*fit_causal_start)(const bart_table*, const double*, const double*, const bart_options*, const bart_wrapper_options*, int32_t,
                                   bart_build**) = bart_fit_causal_start;
static int32_t (*fit_events_start)(const bart_table*, const double*, const int32_t*, const bart_options*, const bart_wrapper_options*, int32_t,
                                   bart_build**) = bart_fit_events_start;
static int32_t (*fit_recurrent_start)(const bart_table*, const int32_t*, const double*, const double*, const bart_options*, const bart_wrapper_options*,
                                      int32_t, bart_build**) = bart_fit_recurrent_start;
static int32_t (*fit_hurdle_start)(const bart_table*, const double*, const bart_options*, const bart_wrapper_options*, int32_t,
                                   bart_build**) = bart_fit_hurdle_start;
static int32_t (*fit_count_start)(const bart_table*, const double*, const bart_options*, const bart_wrapper_options*, int32_t,
                                  bart_build**) = bart_fit_count_start;
static int32_t (*fit_bcf_start)(const bart_table*, const double*, const double*, const bart_options*, const bart_bcf_options*, int32_t,
                                bart_build**) = bart_fit_bcf_start;
static int32_t (*fit_multiclass_start)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_multiclass_options*,
                                       int32_t, bart_build**) = bart_fit_multiclass_start;
static int32_t (*fit_cv_start)(const bart_table*, const double*, const bart_options*, const bart_cv_options*, int32_t, bart_build**) = bart_fit_cv_start;
static int32_t (*fit_extended_cv_start)(const bart_table*, const double*, const bart_options*, const bart_cv_options*, int32_t,
                                        bart_build**) = bart_fit_extended_cv_start;
static int32_t (*fit_regression_cv_start)(const bart_table*, const double*, const bart_options*, const bart_extended_options*, const bart_cv_options*, int32_t,
                                          bart_build**) = bart_fit_regression_cv_start;
static int32_t (*fit_ordinal_cv_start)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_extended_options*,
                                       const bart_cv_options*, int32_t, bart_build**) = bart_fit_ordinal_cv_start;
static int32_t (*fit_multiclass_cv_start)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_multiclass_options*,
                                          const bart_cv_options*, int32_t, bart_build**) = bart_fit_multiclass_cv_start;
static void (*build_free)(bart_build*) = bart_build_free;
static int32_t (*build_progress)(const bart_build*, bart_results**) = bart_build_progress;
static int32_t (*build_progress_convergence)(const bart_build*, bart_results**) = bart_build_progress_convergence;
static int32_t (*build_progress_draws)(const bart_build*, bart_results**) = bart_build_progress_draws;
static int32_t (*plot_build)(const bart_results*, bart_figure**) = bart_plot_build;
static int32_t (*build_text)(const bart_results*, int32_t, char*, size_t*) = bart_build_text;
static int32_t (*build_stop)(bart_build*, int32_t*) = bart_build_stop;
static const char* (*build_stop_text)(int32_t) = bart_build_stop_text;
static int32_t (*build_wait)(const bart_build*, double, int32_t*) = bart_build_wait;
static int32_t (*build_kind)(const bart_build*) = bart_build_kind;
static int32_t (*build_is_extended)(const bart_build*) = bart_build_is_extended;
static int32_t (*build_model)(const bart_build*, bart_model**) = bart_build_model;
static int32_t (*build_extended)(const bart_build*, bart_extended**) = bart_build_extended;
static int32_t (*build_multiclass)(const bart_build*, bart_multiclass**) = bart_build_multiclass;
static int32_t (*build_wrapper)(const bart_build*, bart_wrapper**) = bart_build_wrapper;
static int32_t (*build_bcf)(const bart_build*, bart_bcf**) = bart_build_bcf;
static int32_t (*build_stats)(const bart_build*, bart_results**) = bart_build_stats;
static int32_t (*fit_extended_cv_)(const bart_table*, const double*, const bart_options*, const bart_cv_options*, int32_t, int (*)(double, void*),
                                   void*, bart_extended**, bart_results**) = bart_fit_extended_cv;
static int32_t (*fit_regression_cv_)(const bart_table*, const double*, const bart_options*, const bart_extended_options*, const bart_cv_options*, int32_t,
                                     int (*)(double, void*), void*, bart_model**, bart_extended**, bart_results**) = bart_fit_regression_cv;
static int32_t (*regression_k_fold_cv_)(const bart_table*, const double*, const bart_options*, const bart_extended_options*, const bart_grid*, const int32_t*,
                                        int32_t, int32_t, int32_t, int (*)(double, void*), void*, bart_results**) = bart_regression_k_fold_cv;
static int32_t (*k_fold_cv_via_)(const bart_table*, const double*, const bart_options*, const bart_extended_options*, const bart_grid*, const int32_t*, int32_t, int32_t,
                                 double, int32_t, int32_t, int (*)(double, void*), void*, bart_results**) = bart_k_fold_cv_via;
static int32_t (*ordinal_k_fold_cv_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_extended_options*, const
                               bart_grid*, const int32_t*, int32_t, int32_t, int32_t, int (*)(double, void*), void*, bart_results**) = bart_ordinal_k_fold_cv;
static int32_t (*fit_ordinal_cv_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_extended_options*, const
                               bart_cv_options*, int32_t, int (*)(double, void*), void*, bart_extended**, bart_results**) = bart_fit_ordinal_cv;
static int32_t (*ordinal_cv_messages_)(const bart_options*, const bart_extended_options*, const bart_cv_options*, const bart_results*, char*, size_t*) =
                               bart_ordinal_cv_messages;
static int32_t (*ordinal_permutation_test_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_extended_options*,
                               const int32_t*, int32_t, int32_t, int32_t, int32_t, int (*)(double, void*), void*, double*, double*, int32_t*, double*) =
                               bart_ordinal_permutation_test;
static int32_t (*ordinal_feature_names_of_)(const bart_table*, const bart_options*, const bart_extended_options*, char*, size_t*) =
                               bart_ordinal_feature_names_of;
static int32_t (*ordinal_replicate_inclusion_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const
                               bart_extended_options*, int32_t, int32_t, int32_t, int (*)(double, void*), void*, bart_results**) =
                               bart_ordinal_replicate_inclusion;
static int32_t (*ordinal_replicate_interactions_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const
                               bart_extended_options*, int32_t, int32_t, int (*)(double, void*), void*, bart_results**) = bart_ordinal_replicate_interactions;
static int32_t (*ordinal_select_variables_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const bart_extended_options*,
                               int32_t, int32_t, int32_t, double, int32_t, int (*)(double, void*), void*, bart_results**) = bart_ordinal_select_variables;
static int32_t (*ordinal_select_variables_cv_)(const bart_table*, const int32_t*, const char* const*, int32_t, const bart_options*, const
                               bart_extended_options*, const int32_t*, int32_t, int32_t, int32_t, int32_t, double, int32_t, int32_t, int (*)(double, void*),
                               void*, bart_results**) = bart_ordinal_select_variables_cv;
static int32_t (*ordinal_partial_dependence_)(const bart_extended*, const bart_table*, int32_t, const double*, int32_t, int32_t, bart_results**) =
                               bart_ordinal_partial_dependence;
static int32_t (*plot_ordinal_permutation_test_)(double, const double*, int32_t, double, const char*, bart_figure**) = bart_plot_ordinal_permutation_test;
static void (*extended_free_)(bart_extended*) = bart_extended_free;
static int32_t (*extended_save_)(const bart_extended*, const char*) = bart_extended_save;
static int32_t (*extended_load_)(const char*, bart_extended**) = bart_extended_load;
static int32_t (*extended_serialize_)(const bart_extended*, unsigned char*, size_t*) = bart_extended_serialize;
static int32_t (*extended_deserialize_)(const unsigned char*, size_t, bart_extended**) = bart_extended_deserialize;
static int32_t (*extended_kind_)(const bart_extended*) = bart_extended_kind;
static int32_t (*extended_is_classification_)(const bart_extended*) = bart_extended_is_classification;
static int32_t (*extended_is_censored_)(const bart_extended*) = bart_extended_is_censored;
static int32_t (*extended_is_heteroskedastic_)(const bart_extended*) = bart_extended_is_heteroskedastic;
static int32_t (*extended_is_log_response_)(const bart_extended*) = bart_extended_is_log_response;
static double (*extended_quantile_)(const bart_extended*) = bart_extended_quantile;
static double (*extended_prior_k_)(const bart_extended*) = bart_extended_prior_k;
static int32_t (*extended_has_nonparametric_errors_)(const bart_extended*) = bart_extended_has_nonparametric_errors;
static int32_t (*extended_num_samples_)(const bart_extended*) = bart_extended_num_samples;
static int32_t (*extended_num_labels_)(const bart_extended*) = bart_extended_num_labels;
static const char* (*extended_label_)(const bart_extended*, int32_t) = bart_extended_label;
static int32_t (*extended_num_linear_covariates_)(const bart_extended*) = bart_extended_num_linear_covariates;
static const char* (*extended_linear_covariate_)(const bart_extended*, int32_t) = bart_extended_linear_covariate;
static const char* (*extended_random_intercepts_)(const bart_extended*) = bart_extended_random_intercepts;
static int32_t (*extended_num_groups_)(const bart_extended*) = bart_extended_num_groups;
static const char* (*extended_group_)(const bart_extended*, int32_t) = bart_extended_group;
static int32_t (*extended_trees_)(const bart_extended*, bart_model**) = bart_extended_trees;
static int32_t (*extended_predict_)(const bart_extended*, const bart_table*, double, int32_t, int32_t, bart_results**) = bart_extended_predict;
static int32_t (*extended_predict_via_)(const bart_extended*, const bart_table*, double, int32_t, int32_t, int32_t, bart_results**) = bart_extended_predict_via;
static int32_t (*extended_convergence_diagnostics)(const bart_extended*, const bart_table*, int32_t, const int32_t*, double, double, double, double,
                                                   int32_t, bart_results**) = bart_extended_convergence_diagnostics;
static int32_t (*extended_linear_part_)(const bart_extended*, bart_results**) = bart_extended_linear_part;
static int32_t (*extended_cutpoints_)(const bart_extended*, bart_results**) = bart_extended_cutpoints;
static int32_t (*extended_error_density_)(const bart_extended*, const double*, int32_t, double, int32_t, bart_results**) = bart_extended_error_density;
static int32_t (*extended_aft_survival_)(const bart_extended*, const bart_table*, const double*, int32_t, int32_t, double, double, int32_t,
                                         int32_t, bart_results**) = bart_extended_aft_survival;
static int32_t (*extended_fit_results_)(const bart_extended*, bart_results**) = bart_extended_fit_results;
static int32_t (*extended_summary_)(const bart_extended*, char*, size_t*) = bart_extended_summary;
static int32_t (*extended_new_data_warning_)(const bart_extended*, const bart_table*, char*, size_t*) = bart_extended_new_data_warning;
static void (*bcf_options_default_)(bart_options*, size_t, bart_bcf_options*, size_t) = bart_bcf_options_default;
static int32_t (*fit_bcf_)(const bart_table*, const double*, const double*, const bart_options*, const bart_bcf_options*, int32_t,
                           int (*)(double, void*), void*, bart_bcf**) = bart_fit_bcf;
static void (*bcf_free_)(bart_bcf*) = bart_bcf_free;
static int32_t (*bcf_save_)(const bart_bcf*, const char*) = bart_bcf_save;
static int32_t (*bcf_load_)(const char*, bart_bcf**) = bart_bcf_load;
static int32_t (*bcf_serialize_)(const bart_bcf*, unsigned char*, size_t*) = bart_bcf_serialize;
static int32_t (*bcf_deserialize_)(const unsigned char*, size_t, bart_bcf**) = bart_bcf_deserialize;
static int32_t (*bcf_num_samples_)(const bart_bcf*) = bart_bcf_num_samples;
static int32_t (*bcf_num_trees_)(const bart_bcf*) = bart_bcf_num_trees;
static int32_t (*bcf_num_effect_trees_)(const bart_bcf*) = bart_bcf_num_effect_trees;
static int32_t (*bcf_estimated_propensity_)(const bart_bcf*) = bart_bcf_estimated_propensity;
static int32_t (*bcf_num_columns_)(const bart_bcf*) = bart_bcf_num_columns;
static const char* (*bcf_column_name_)(const bart_bcf*, int32_t) = bart_bcf_column_name;
static int32_t (*bcf_column_num_levels_)(const bart_bcf*, int32_t) = bart_bcf_column_num_levels;
static const char* (*bcf_column_level_)(const bart_bcf*, int32_t, int32_t) = bart_bcf_column_level;
static int32_t (*bcf_results_)(const bart_bcf*, bart_results**) = bart_bcf_results;
static int32_t (*bcf_fit_results_)(const bart_bcf*, bart_results**) = bart_bcf_fit_results;
static int32_t (*bcf_effects_)(const bart_bcf*, const bart_table*, const double*, double, int32_t, bart_results**) = bart_bcf_effects;
static int32_t (*bcf_summary_text_)(const bart_bcf*, char*, size_t*) = bart_bcf_summary_text;
static int32_t (*bcf_fit_warning_)(const bart_bcf*, char*, size_t*) = bart_bcf_fit_warning;
static int32_t (*wrapper_fit_warning_)(const bart_wrapper*, char*, size_t*) = bart_wrapper_fit_warning;
static int32_t (*bcf_new_data_warning_)(const bart_bcf*, const bart_table*, char*, size_t*) = bart_bcf_new_data_warning;
static int32_t (*summary_values_)(const bart_model*, double, bart_results**) = bart_summary_values;
static int32_t (*extended_summary_values_)(const bart_extended*, bart_results**) = bart_extended_summary_values;
static int32_t (*multiclass_summary_values_)(const bart_multiclass*, bart_results**) = bart_multiclass_summary_values;
static int32_t (*held_out_errors_)(const bart_model*, const bart_table*, const double*, double, int32_t, bart_results**) = bart_held_out_errors;
static int32_t (*extended_held_out_errors_)(const bart_extended*, const bart_table*, const double*, int32_t, bart_results**) = bart_extended_held_out_errors;
static int32_t (*multiclass_held_out_errors_)(const bart_multiclass*, const bart_table*, const int32_t*, int32_t, bart_results**) =
    bart_multiclass_held_out_errors;
static int32_t (*summary_with_held_out_)(const char*, const bart_results*, char*, size_t*) = bart_summary_with_held_out;
static int32_t (*summarize_draws_)(const double*, int32_t, int32_t, double, double*) = bart_summarize_draws;
static int32_t (*extended_fit_messages_)(const bart_table*, const bart_options*, const bart_extended_options*, int32_t, const char*, int32_t, char*,
                                         size_t*) = bart_extended_fit_messages;
static int32_t (*bcf_fit_messages_)(const bart_bcf_options*, char*, size_t*) = bart_bcf_fit_messages;
static int32_t (*build_info_)(char*, size_t*) = bart_build_info;
static int32_t (*set_gpu_)(const char*) = bart_set_gpu;
static int32_t (*gpu_status_)(char*, size_t*) = bart_gpu_status;
static int32_t (*gpu_devices_)(char*, size_t*) = bart_gpu_devices;
static const char* (*assumption_test_name_)(int32_t) = bart_assumption_test_name;
static const char* (*assumption_test_structure_)(int32_t) = bart_assumption_test_structure;
static int32_t (*check_homoskedasticity_)(const bart_model*, const bart_table*, const int32_t*, int32_t, int32_t, int32_t, int32_t, const int32_t*,
                                          int32_t, int (*)(double, void*), void*, bart_results**) = bart_check_homoskedasticity;
static int32_t (*check_independence_)(const bart_model*, const double*, const int32_t*, const double*, int32_t, const int32_t*, int32_t, int32_t, int32_t,
                                      int32_t, int32_t, int32_t, const int32_t*, int32_t, int (*)(double, void*), void*,
                                      bart_results**) = bart_check_independence;
static int32_t (*check_error_normality_)(const bart_model*, bart_results**) = bart_check_error_normality;

static int64_t (*num_texts)(const bart_results*, int32_t) = bart_results_num_texts;
static const char* (*result_text)(const bart_results*, int32_t, int64_t) = bart_results_text;
static void (*check_options_default)(bart_check_options*, size_t) = bart_check_options_default;
static int32_t (*checks_of_models[])(int32_t, const void*, const bart_table*, const bart_check_options*, int32_t, int (*)(double, void*), void*, bart_results**) = {
    bart_check_calibration,        bart_log_predictive_density,        bart_check_posterior_predictive, bart_check_survival_predictions,
    bart_check_causal_assumptions, bart_check_systematic_error_regions};
static int32_t (*check_extrapolation)(int32_t, const void*, const bart_table*, const bart_check_options*, int32_t, bart_results**) = bart_check_extrapolation;
static int32_t (*finish_predictive)(const bart_results*, const double*, const double*, int32_t, bart_results**) = bart_finish_posterior_predictive;
static int32_t (*check_text)(const bart_results*, int32_t, char*, size_t*) = bart_check_text;
static int32_t (*num_check_figures)(const bart_results*) = bart_num_check_figures;
static int32_t (*plot_check)(const bart_results*, int32_t, bart_figure**) = bart_plot_check;

#define FIELD(type, name) printf("%s.%s %zu %zu\n", #type, #name, offsetof(type, name), sizeof(((type*)0)->name))
#define OPTION(name) FIELD(bart_options, name)
#define GRID(name) FIELD(bart_grid, name)
#define WOPTION(name) FIELD(bart_wrapper_options, name)
#define MOPTION(name) FIELD(bart_multiclass_options, name)
#define CVOPTION(name) FIELD(bart_cv_options, name)

int main(void) {
  printf("bart_options %zu\nbart_grid %zu\n", sizeof(bart_options), sizeof(bart_grid));
  OPTION(size);
  OPTION(classification);
  OPTION(num_trees);
  OPTION(num_burn_in);
  OPTION(num_samples);
  OPTION(alpha);
  OPTION(beta);
  OPTION(k);
  OPTION(q);
  OPTION(nu);
  OPTION(mh_prob_steps);
  OPTION(num_chains);
  OPTION(thin);
  OPTION(num_cuts);
  OPTION(dispersed_starts);
  OPTION(change_any_node);
  OPTION(sample_k);
  OPTION(sparse);
  OPTION(num_warm_start);
  OPTION(factor_orders);
  OPTION(use_missing_data);
  OPTION(missing_indicators);
  OPTION(s_sq_y);
  OPTION(sig_sq_est);
  OPTION(has_seed);
  OPTION(seed);
  OPTION(cov_prior_vec);
  OPTION(num_interaction_groups);
  OPTION(interaction_group_starts);
  OPTION(interaction_columns);
  OPTION(keep_leaf_y_avg);
  OPTION(response_transform);
  OPTION(quantile);
  OPTION(nonparametric_errors);
  OPTION(error_prior_nu);
  OPTION(error_prior_q);
  OPTION(error_prior_mean_scale);
  OPTION(error_prior_max_clusters);
  OPTION(error_prior_power);
  OPTION(error_prior_concentration);
  GRID(num_points);
  GRID(k);
  GRID(q);
  GRID(nu);
  GRID(alpha);
  GRID(num_trees);
  printf("bart_wrapper_options %zu\n", sizeof(bart_wrapper_options));
  WOPTION(size);
  WOPTION(conf_level);
  WOPTION(added_weights);
  WOPTION(num_added_weights);
  WOPTION(binary);
  WOPTION(propensity);
  WOPTION(propensity_scores);
  WOPTION(overlap_chisq);
  WOPTION(overlap_cut);
  WOPTION(exclude_flagged);
  WOPTION(event_level);
  WOPTION(num_time_points);
  WOPTION(log_transform);
  WOPTION(negative_binomial);
  WOPTION(exposure);
  WOPTION(prior_sd);
  WOPTION(dispersion_prior);
  WOPTION(sparse_covariates_only);
  printf("bart_multiclass_options %zu\n", sizeof(bart_multiclass_options));
  MOPTION(size);
  MOPTION(method);
  MOPTION(class_order);
  MOPTION(num_class_order);
  MOPTION(reference_class);
  MOPTION(gamma_variance);
  MOPTION(phi_df);
  MOPTION(phi_scale);
  MOPTION(num_mc);
  printf("bart_cv_options %zu\n", sizeof(bart_cv_options));
  CVOPTION(size);
  CVOPTION(num_trees_cvs);
  CVOPTION(num_num_trees_cvs);
  CVOPTION(k_cvs);
  CVOPTION(num_k_cvs);
  CVOPTION(nu_cvs);
  CVOPTION(q_cvs);
  CVOPTION(num_nu_q_cvs);
  CVOPTION(alpha_cvs);
  CVOPTION(num_alpha_cvs);
  CVOPTION(num_cuts_cvs);
  CVOPTION(num_num_cuts_cvs);
  CVOPTION(folds);
  CVOPTION(num_folds);
  CVOPTION(search);
  CVOPTION(search_budget);
  CVOPTION(loss);
  CVOPTION(prob_rule);
  CVOPTION(cv_chain_share);
  CVOPTION(share_models);
  CVOPTION(sample_k_cvs);
  CVOPTION(num_sample_k_cvs);
  CVOPTION(sparse_cvs);
  CVOPTION(num_sparse_cvs);
  CVOPTION(heteroskedastic_cvs);
  CVOPTION(num_heteroskedastic_cvs);
  printf("losses %d %d %d\n", BART_LOSS_RPS, BART_LOSS_RMSE, BART_LOSS_LOG_DENSITY);
  printf("cv %d %d %d %d %d %d %d\n", BART_LOSS_BRIER, BART_LOSS_LOG, BART_LOSS_MISCLASSIFICATION, BART_SEARCH_GRID, BART_SEARCH_RANDOM,
         BART_SEARCH_HALVING, BART_SEARCH_BAYESOPT);
  printf("bart_extended_options %zu\n", sizeof(bart_extended_options));
  FIELD(bart_extended_options, size);
  FIELD(bart_extended_options, linear_covariates);
  FIELD(bart_extended_options, num_linear_covariates);
  FIELD(bart_extended_options, random_intercepts);
  FIELD(bart_extended_options, y_upper);
  FIELD(bart_extended_options, heteroskedastic);
  FIELD(bart_extended_options, num_variance_trees);
  FIELD(bart_extended_options, ordinal_link);
  FIELD(bart_extended_options, prob_rule);
  FIELD(bart_extended_options, variance_prior_sd);
  printf("bart_bcf_options %zu\n", sizeof(bart_bcf_options));
  FIELD(bart_bcf_options, size);
  FIELD(bart_bcf_options, num_effect_trees);
  FIELD(bart_bcf_options, effect_alpha);
  FIELD(bart_bcf_options, effect_beta);
  FIELD(bart_bcf_options, effect_k);
  FIELD(bart_bcf_options, propensity_scores);
  FIELD(bart_bcf_options, overlap_chisq);
  FIELD(bart_bcf_options, overlap_cut);
  FIELD(bart_bcf_options, exclude_flagged);
  FIELD(bart_bcf_options, conf_level);
  FIELD(bart_bcf_options, impute);
  printf("bart_check_options %zu\n", sizeof(bart_check_options));
  FIELD(bart_check_options, size);
  FIELD(bart_check_options, new_data);
  FIELD(bart_check_options, new_y);
  FIELD(bart_check_options, num_new_y);
  FIELD(bart_check_options, new_exposure);
  FIELD(bart_check_options, num_new_exposure);
  FIELD(bart_check_options, new_y_upper);
  FIELD(bart_check_options, num_new_y_upper);
  FIELD(bart_check_options, new_time);
  FIELD(bart_check_options, num_new_time);
  FIELD(bart_check_options, new_event);
  FIELD(bart_check_options, num_new_event);
  FIELD(bart_check_options, k_folds);
  FIELD(bart_check_options, folds_vec);
  FIELD(bart_check_options, num_folds_vec);
  FIELD(bart_check_options, conf_level);
  FIELD(bart_check_options, has_seed);
  FIELD(bart_check_options, seed);
  FIELD(bart_check_options, num_bins);
  FIELD(bart_check_options, statistics);
  FIELD(bart_check_options, statistic_names);
  FIELD(bart_check_options, num_statistics);
  FIELD(bart_check_options, out_of_fold);
  FIELD(bart_check_options, num_draws);
  FIELD(bart_check_options, times);
  FIELD(bart_check_options, num_times);
  FIELD(bart_check_options, num_groups);
  FIELD(bart_check_options, log_scale);
  FIELD(bart_check_options, estimand);
  FIELD(bart_check_options, model_propensity);
  FIELD(bart_check_options, propensity);
  FIELD(bart_check_options, num_propensity);
  FIELD(bart_check_options, search_in);
  FIELD(bart_check_options, max_depth);
  FIELD(bart_check_options, min_size);
  FIELD(bart_check_options, num_sign_flips);
  FIELD(bart_check_options, coverage_level);
  printf("of %d %d %d %d %d\n", BART_OF_MODEL, BART_OF_EXTENDED, BART_OF_MULTICLASS, BART_OF_WRAPPER, BART_OF_BCF);
  printf("extended %d %d %d %d %d %d %d %d %d %d %d\n", BART_KIND_LINEAR_PART, BART_KIND_RANDOM_INTERCEPTS, BART_KIND_ORDINAL, BART_KIND_HETEROSKEDASTIC,
         BART_KIND_BCF, BART_KIND_CENSORED, BART_KIND_LOG_RESPONSE, BART_KIND_QUANTILE, BART_KIND_NONPARAMETRIC_ERRORS, BART_TRANSFORM_NONE, BART_TRANSFORM_LOG);
  printf("tests %d %d %d %d %d %d %d %d %d %d %d %d\n", BART_TEST_BREUSCH_PAGAN, BART_TEST_WHITE, BART_TEST_BART, BART_TEST_LJUNG_BOX,
         BART_TEST_DURBIN_WATSON, BART_TEST_BART_ORDER, BART_TEST_GROUPS, BART_TEST_BART_GROUPS, BART_TEST_MORANS_I, BART_TEST_BART_COORDINATES,
         BART_TEST_SHAPIRO_WILK, BART_TEST_T_TEST_MEAN_ZERO);
  printf("multiclass %d %d %d %d %d %d %d %d\n", BART_KIND_MULTICLASS_SEQUENTIAL, BART_KIND_MULTICLASS_PROBIT_INDEPENDENT, BART_KIND_MULTICLASS_PROBIT,
         BART_MULTICLASS_SEQUENTIAL, BART_MULTICLASS_PROBIT_INDEPENDENT, BART_MULTICLASS_PROBIT,
         BART_KIND_MULTICLASS_LOGIT, BART_MULTICLASS_LOGIT);
  printf("kinds %d %d %d %d %d %d %d %d %d %d %d\n", BART_KIND_REGRESSION, BART_KIND_CLASSIFICATION, BART_KIND_CAUSAL, BART_KIND_SURVIVAL,
         BART_KIND_COMPETING_RISKS, BART_KIND_RECURRENT, BART_KIND_HURDLE, BART_PROPENSITY_NONE, BART_PROPENSITY_ESTIMATED, BART_PROPENSITY_GIVEN,
         BART_KIND_COUNT);
  printf("codes %d %d %d %d %d %d %d\n", BART_OK, BART_INVALID, BART_FAILED, BART_INTERRUPTED, BART_OLS, BART_VARIANCE, BART_OLS_DF);
  return 0;
}
