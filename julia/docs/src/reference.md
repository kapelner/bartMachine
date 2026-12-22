# Reference

## Models

```@docs
BartMachine
BartModel
fit
default_options
predict
predict_classes
summary_text
num_rows
replicates
fit_array
average_prediction
posterior
credible_intervals
prediction_intervals
partial_dependence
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
sigsqs
split_counts
inclusion_proportions
split_probabilities
split_concentrations
interaction_counts
convergence
convergence_diagnostics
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
fit_causal
fit_survival
fit_competing_risks
fit_recurrent
fit_hurdle
default_wrapper_options
model_summary
fit_results
causal_effects
event_curves
hazard_ratio
recurrent_events
hurdle_predictions
roles
use_missing_data
event_level
kind
kind_of
load_model
```

## Models whose sampler does more than the trees

```@docs
BartExtendedModel
fit_extended
fit_ordinal
extended_predictions
linear_part
cutpoints
aft_survival
tree_model
linear_covariates
random_intercepts
is_censored
is_heteroskedastic
```

## Bayesian causal forests

```@docs
BartBcfModel
fit_bcf
default_bcf_options
num_effect_trees
estimated_propensity
```

## Three or more classes

```@docs
BartMulticlassModel
var_importance
default_multiclass_options
multiclass_method
class_order
reference_class
class_probabilities
classification_errors
covariances
```

## The assumptions about the noise

```@docs
check_assumption_homoskedasticity
check_assumption_independence
check_assumption_error_normality
```

## The numbers of R's `summary()`, and the generics of broom

```@docs
summary_values
tidy
glance
augment
build_info
```

## The nodes of the trees

```@docs
node_table
leaves
same_leaf
projection_weights
model_matrix
```

## Sums and means as R computes them

```@docs
engine_sum
engine_mean
regression_errors
```

## Many models

```@docs
cross_validate
fit_cv
permutation_test
permutation_stop_after
linearity_test
ols_residuals
select_variables
select_variables_cv
replicate_inclusion
replicate_interactions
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
plot_residuals_qq
plot_residuals
plot_y_vs_yhat
plot_sigsqs
plot_acceptance
plot_tree_num_nodes
plot_tree_depths
plot_sigsq_histogram
plot_var_importance
plot_interactions
plot_partial_dependence
plot_rmse_by_num_trees
plot_permutation_test
plot_variable_selection
```
