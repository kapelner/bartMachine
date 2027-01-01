# Reference

## Models

```@docs
BartMachine
BartModel
bart_machine
fit
default_options
predict
predict_class
summary
num_rows
replicates
bart_machine_arr
predict_bart_machine_arr
bart_machine_get_posterior
bart_predict_for_test_data
calc_credible_intervals
calc_prediction_intervals
pd_plot
```

## What is in a model

```@docs
is_classification
class_names
set_classes!
num_trees
num_samples
num_features
feature_names
training_columns
get_sigsqs
get_var_counts_over_chain
get_var_props_over_chain
split_probabilities
split_concentrations
interaction_counts
convergence
bart_machine_convergence_diagnostics
ConvergenceDiagnostics
tree_shapes
num_iterations
num_chains
num_burn_in
sigsq_record
acceptance_record
bytes
engine_version
```

## Models built on the fits

```@docs
BartWrapperModel
bart_machine_causal
bart_machine_survival
bart_machine_competing_risks
bart_machine_recurrent
bart_machine_hurdle
bart_machine_count
default_wrapper_options
fit_results
bart_machine_hazard_ratio
roles
use_missing_data
event_level
kind
kind_of
bart_machine_save
bart_machine_load
```

## Models whose sampler does more than the trees

```@docs
BartExtendedModel
bart_machine_extended
bart_machine_ordinal
BartMachineBuild
bart_machine_progress
bart_machine_watch
bart_machine_stop
bart_machine_wait
extended_predictions
bart_machine_get_sd_posterior
class_probabilities
get_linear_part
get_cutpoints
get_error_density
bart_machine_aft_survival
tree_model
linear_covariates
random_intercepts
is_censored
is_heteroskedastic
is_log_response
model_quantile
has_nonparametric_errors
```

## Bayesian causal forests

```@docs
BartBcfModel
bart_machine_bcf
bcf_effects
default_bcf_options
num_effect_trees
estimated_propensity
```

## Three or more classes

```@docs
BartMulticlassModel
bart_machine_multiclass
default_multiclass_options
multiclass_method
class_order
reference_class
classification_errors
covariances
```

## The assumptions about the noise

```@docs
check_assumption_homoskedasticity
check_assumption_independence
check_assumption_error_normality
```

## The checks of a fitted model

```@docs
BartCheck
check_calibration
log_predictive_density
check_posterior_predictive
check_survival_predictions
check_causal_assumptions
check_systematic_error_regions
check_extrapolation
summary(::BartCheck)
```

## The numbers of R's `summary()`, and the generics of broom

```@docs
summary_values
tidy
glance
augment
bart_machine_build_info
set_bart_machine_gpu
bart_machine_gpu_status
bart_machine_gpu_devices
```

## The nodes of the trees

```@docs
extract_raw_node_data
leaves
node_prediction_training_data_indices
get_projection_weights
dummify_data
```

## Sums and means as R computes them

```@docs
engine_sum
engine_mean
regression_errors
```

## Many models

```@docs
k_fold_cv
bart_machine_cv
cov_importance_test
permutation_stop_after
linearity_test
ols_residuals
var_selection_by_permute
var_selection_by_permute_cv
investigate_var_importance
interaction_investigator
rmse_by_num_trees
```

## Stopping

```@docs
StopFlag
request!
reset!
```

## Plots

```@docs
Figure
png_bytes
pixels
description
shapiro_wilk
plot_check_assumption_error_normality
plot_check_assumption_homoskedasticity
plot_y_vs_yhat
plot_convergence_diagnostics
plot_sigsqs_histogram
plot_investigate_var_importance
plot_interaction_investigator
plot_rmse_by_num_trees
plot_cov_importance_test
plot_var_selection_by_permute
plot_check_calibration
plot_check_posterior_predictive
plot_check_survival_predictions
plot_check_causal_assumptions
plot_check_systematic_error_regions
plot_check_extrapolation
```
