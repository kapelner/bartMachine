# The bartMachine export format, versions 1 to 3

`bart_machine_export(bart_machine, file)` (bartMachine 1.4.5 and later) writes a fitted model to a file that
`bart_machine_import(file)` (bartMachine >= 2.0) reads to predict and summarise without refitting. This is also how models move
from 1.x, whose engine was in Java, to the C++ engine of bartMachine >= 2.0. This file is the specification; `inst/export/reference_predictor.R` implements it in base R and the package's tests check that the
implementation reproduces the model's `predict()`, `bart_machine_get_posterior()` and `get_var_counts_over_chain()`.

## Container

An `.rds` file (`saveRDS()`, serialization version 3, gzip compressed) holding one named list made of plain R objects
only: atomic vectors (with the factor, matrix and data-frame classes of base R), lists and data frames; no
references, no S4 objects, no environments, no functions. Any R session can read it with `readRDS()`, without
bartMachine.

Why `.rds` and not JSON or similar: the reader is an R package, which reads `.rds` with one base-R call. The
doubles (split values, leaf values, sigma^2 draws) survive bit for bit, while JSON would need care with the
decimal representation of doubles and with `NA` / `NaN`. The file is compact (binary and compressed) and needs no
extra package (jsonlite, arrow, ...) either to write or to read. A reader outside R would need an rds parser, which is
an acceptable trade-off for a format meant to move models from one bartMachine version to the next.

## Versioning

`format_version` is an integer, `1L`, or `2L` for the models of "Version 2" below, or `3L` for quantile models ("Version 3"). A reader must refuse a version it does not know. The version is bumped for any
change that a version-1 reader would misread (a renamed or removed component, a changed meaning or encoding). New
components that a reader can ignore do not need a bump, so readers must ignore components they do not know.

## Conventions

- All indices (split attributes, child positions, tree starts) are **0-based**, as in the engine.
- The trees are on the **transformed scale** the engine fits them on (see "Response" below), not on the scale of `y`.
- `NA` marks a field that does not apply to a node (for example the split value of a leaf).

## Components

| Component | Type | Content |
|---|---|---|
| `format` | character(1) | Always `"bartMachine_export"` |
| `format_version` | integer(1) | `1L` |
| `written_by` | list | `package` (`"bartMachine"`), `version` (of bartMachine), `R_version`, `date` (UTC) |
| `model` | list | See "Model" |
| `response` | list | See "Response" |
| `features` | list | See "Features" |
| `missing_data` | list | See "Missing data" |
| `trees` | list | See "Trees" |
| `samples` | data frame | See "Samples" |
| `in_sample` | list or `NULL` | See "In-sample statistics" |
| `settings` | list | See "Settings" |
| `training_data` | list, absent by default | See "Training data" |

### Model

| Field | Type | Content |
|---|---|---|
| `pred_type` | character | `"regression"` or `"classification"` (binary); in version 2 also `"ordinal"` or `"multiclass"` |
| `n` | integer | Number of training rows |
| `p` | integer | Number of columns of the model matrix (the columns the trees split on) |
| `num_trees` | integer | Trees per posterior sample |
| `num_samples` | integer | Posterior samples kept after burn-in (normally `num_iterations_after_burn_in`) |
| `num_chains` | integer | Number of MCMC chains |
| `chains_follow_cores` | logical | `TRUE` if the number of chains was not set by the user (one chain per core) |
| `num_burn_in`, `num_iterations_after_burn_in` | integer | As given to `bartMachine()` |

### Response

| Field | Type | Content |
|---|---|---|
| `y_min`, `y_max` | double | Regression: the minimum and maximum of the training `y`, as the engine holds them (for models built by releases before 1.4.5, which sent the data to Java as text, they can differ from `min(y)` / `max(y)` in the last digits). `NA` for classification |
| `y_levels` | character or `NULL` | Classification: the two levels of `y`; the model predicts the probability of the first. `NULL` for regression. The engine's binary model file holds them under the same name and in the same order (`model_file_format.md`, "Classes") |
| `prob_rule_class` | double | Classification: a probability above it predicts the first level |

Regression trees are fitted to `y_trans = (y - y_min) / (y_max - y_min) - 0.5`; a sum of trees `s` maps back to
`(s + 0.5) * (y_max - y_min) + y_min`, computed in that order. Classification trees are fitted on the probit scale; a sum
of trees `s` is the probability `pnorm(s)`, kept within `[1e-14, 1 - 1e-14]`.

### Features

The trees split on the columns of a numeric **model matrix** made from the training data frame `X`: numeric columns as
they are, each factor or character column as one dummy per level, and optionally missingness dummies.

`features$model_matrix` is a data frame with one row per model-matrix column, **in model-matrix order** (the order that
`split_attribute` indexes):

| Column | Content |
|---|---|
| `name` | The column's name, e.g. `x1`, `colour_red`, `M_x1` |
| `kind` | `"numeric"`, `"dummy"`, `"order"` (below), `"missing_dummy"` or `"rf_imputation"` |
| `source` | The training column it is made from; for a `missing_dummy`, the model-matrix column whose missingness it indicates |
| `level` | For a `dummy`, the level it indicates; `NA` otherwise |

The order is: the training columns that are neither factors nor character (in the order of `X`), then the dummies of
each factor or character column (in the order of `X`, and within a column in the order of its levels), then the
`rf_imputation` columns, then the `missing_dummy` columns.

Models built with `factor_orders = K` (2.2.0 on) have, instead of the dummies of a factor `g` with more than two levels, K columns of kind `"order"`, named `g_order_1`, ..., with `level` the number of
the order. Their value is a number in (0, 1) for every level, given for the levels of the training data in `features$level_places$g`, a matrix with a row per level and a column per order.
For any other level it can be computed: with `h = 14695981039346656037`, for each UTF-8 byte `b` of the factor's name, then for 255, then for the bytes of the level's name and 255 again, `h = (h xor b) * 1099511628211`; then
`h = h + k * 0x9E3779B97F4A7C15` for order `k`, `h = (h xor h >> 30) * 0xBF58476D1CE4E5B9`, `h = (h xor h >> 27) * 0x94D049BB133111EB`, `h = h xor h >> 31`, all modulo 2^64; the value is `((h >> 12) + 0.5) / 2^52`. A
missing value stays missing.

`features$training_columns` is a data frame with one row per column of `X`: `name`, `class` (its first class),
`is_factor`, `is_character`. `features$factor_levels` is a named list with the levels of each factor or character
column (for a character column, its sorted distinct values).

Building the model matrix for new data `D` (a data frame), column by column, as bartMachine 1.x's `predict()` does:

- A training column absent from `D` gives zeros in every column made from it.
- `numeric`: `as.numeric(D[[source]])`, unless `D[[source]]` is a factor or character (then zeros).
- `dummy` of a training **factor**: `as.numeric(as.character(D[[source]]) == level)`, so `NA` where `D[[source]]` is
  missing and 0 for levels not seen in training.
- `dummy` of a training **character** column: as for a factor if `D[[source]]` is a factor or character column whose
  levels (`levels(as.factor(D[[source]]))`) include `level`; zeros otherwise.
- `missing_dummy`: `as.numeric(is.na(column source of the model matrix))`.
- `rf_imputation`: cannot be built from the file (see below).
- Columns of `D` that are not training columns are ignored.

Before that, if the model does not handle missing data (`use_missing_data` and `replace_missing_data_with_x_j_bar` both
`FALSE`), rows of `D` with any missing value are dropped. If `replace_missing_data_with_x_j_bar` is `TRUE`, missing
values of each training column are first replaced by `missing_data$x_j_bar[[column]]`.

### Missing data

| Field | Type | Content |
|---|---|---|
| `use_missing_data` | logical | Missing values are sent down the trees by each split's `missing_right` (Kapelner & Bleich 2015) |
| `use_missing_data_dummies_as_covars` | logical | The model matrix has `missing_dummy` columns |
| `replace_missing_data_with_x_j_bar` | logical | Missing values are replaced before prediction |
| `x_j_bar` | named list or `NULL` | By training column: the replacement (the mean, or the most frequent level of a factor) |
| `impute_missingness_with_rf_impute` | logical | The model was trained with `rfImpute` columns; new data are imputed with missForest together with the training data, which the file does not hold, so such a model cannot predict on new data from the file |
| `impute_missingness_with_x_j_bar_for_lm` | logical | Only used to fit the model (the prior on sigma^2) |

A missing value is `NA` or `NaN` in the model matrix, whatever the missing-data settings: the trees route it by
`missing_right`.

### Trees

The kept trees in flat arrays, the layout planned for the flat tree storage of the engine of bartMachine >= 2.0.

`trees$tree_start` is an integer vector of length `num_samples * num_trees + 1`. Tree `k = g * num_trees + m` (0-based),
tree `m` of kept sample `g`, has its nodes at 0-based positions `tree_start[k], ..., tree_start[k + 1] - 1` of the node
arrays (in R, rows `tree_start[k + 1] + 1` to `tree_start[k + 2]`). The last entry is the total number of nodes. The
samples are in the pooled chain order: the kept samples of chain 1, then those of chain 2, and so on.

`trees$nodes` is a data frame with one row per node:

| Column | Type | Content |
|---|---|---|
| `split_attribute` | integer | 0-based model-matrix column of the split; `-1` for a leaf |
| `split_value` | double | A value at most this goes to the left child; `NA` for a leaf |
| `missing_right` | logical | A missing value goes to the right child (else left); `NA` for a leaf |
| `left_child`, `right_child` | integer | 0-based position of the child counted from the tree's root; `-1` for a leaf |
| `leaf_value` | double | The leaf's value on the transformed scale; `NA` for a split node |

Within a tree the nodes are in breadth-first order: the root is at position 0, and the two children of a split node are
next to each other (left, then right). A reader should follow `left_child` / `right_child` rather than rely on the order.

`trees$leaf_y_avg` (optional, since 2.3.0; double, one per leaf in node order, tree after tree) holds the average response, on the
transformed scale, of the training records in each leaf, for models built with `keep_leaf_y_avg = TRUE` or by bartMachine 2.0 to 2.2.
It does not change predictions, so a reader may ignore it; `bart_machine_import()` restores it (`extract_raw_node_data()` then gives
`y_avg` and `posterior_mean`). It is part of `trees`, not one of the optional components of version 2, so a file of either version may
have it. The engine's binary model file (`model_file_format.md`) never holds it.

**Evaluating a tree** at a row `x` of the model matrix: start at the root; at a split node, let `v = x[split_attribute]`
(0-based); if `v` is missing (`NA` / `NaN`), go to the right child if `missing_right` and to the left child otherwise; else
go left if `v <= split_value` and right otherwise; stop at a leaf and return its `leaf_value`.

**Posterior draw** of sample `g` at `x`: add the values of trees `m = 0, ..., num_trees - 1` of sample `g`, in that order,
starting from 0, then map the sum to the response scale (see "Response"). The posterior mean (`predict()`) averages the
draws; bartMachine 1.x adds them in chunks (`num_chains` chunks if the number of chains was set, else one per core), and from 2.2.0 on
regression models average the leaf values of equal trees first, so means agree with a plain average to within rounding.

### Samples

`samples` is a data frame with one row per kept sample, in tree order:

| Column | Type | Content |
|---|---|---|
| `chain` | integer | The chain (1-based) the sample comes from |
| `sigsq` | double | Regression: the draw of sigma^2 of the same Gibbs iteration as the sample's trees, on the scale of `y` (`get_sigsqs()`); `NA` for classification |

### In-sample statistics

`NULL` if the model was built with `run_in_sample = FALSE`. Otherwise, for regression, `y_hat_train`, `residuals` (both
of length `n`), `L1_err_train`, `L2_err_train`, `PseudoRsq`, `rmse_train`; for classification `p_hat_train`, `y_hat_train`
(a factor), `confusion_matrix` (a data frame) and `misclassification_error`. These are the values `summary()` prints.

### Settings

A named list of the model's other settings, as given to `bartMachine()` or estimated: `alpha`, `beta`, `k`, `q`, `nu`,
`mh_prob_steps`, `s_sq_y`, `sig_sq_est` (on the scale of `y`), `sig_sq_est_given`, `cov_prior_vec`,
`interaction_constraints` (0-based model-matrix columns), `seed`, `use_xoshiro`, `dispersed_starts`, `thin` (the
thinning of the chains: the kept samples are the last of every `thin` Gibbs sweeps after burn-in), `num_cuts` (the
number of cuts of the uniform split point grid, `NULL` if the split values were the nodes' distinct values; it changes
how the trees were sampled, not how they predict),
`sample_k` (whether `k` was sampled; it was then only the start of the chains), `num_warm_start`, `sparse`, `factor_orders`, `mem_cache_for_speed`, `flush_indices_to_save_RAM`, `serialize`, `run_in_sample`, `debug_log`, `verbose`, `num_cores`,
`time_to_build_secs`. Fields a model did not have (models built by older releases) are absent.

### Training data

Only in a file written with `bart_machine_export(..., include_training_data = TRUE)` (2.3.1), and only for regression and binary classification models of version 1. It lets
`bart_machine_update()` take new records into the imported model. **Such a file holds the raw data of every training row.** Readers that do not know the component can ignore it:
it changes no prediction, so the format version stays 1. Without the option the component is absent and the file is as before.

| Field | Type | Content |
|---|---|---|
| `X` | data frame | The training predictors, as the model holds them (`n` rows) |
| `y` | double or factor | The training response (a factor with the levels `response$y_levels` for classification) |
| `s_sq_y` | character | As given to `bartMachine()` (`settings$s_sq_y` is `"var"` instead if there were too few rows for the regression) |
| `cov_prior_vec` | double or `NULL` | The prior weights by model-matrix column if the user gave any |
| `interaction_constraints` | list or `NULL` | By name of the columns of `X` |
| `factor_orders` | integer | As given to `bartMachine()` |
| `keep_leaf_y_avg` | logical | As given to `bartMachine()` |
| `num_burn_in` | integer | The burn-in of a fit from scratch (`model$num_burn_in` is that of the last update if the model was updated) |
| `chain_ends` | list | `k` and `concentration` (of the sparse prior), each with one number per chain, at its last iteration; `NULL` if not sampled |

## Version 2: version 1 with one optional component (2.3.0)

Version 2 has every component of version 1 and exactly one more, which says what kind of model it is: `additions` (a model with
additions to the sampler) or `multiclass` (a multiclass model). A reader dispatches on which of the two is present, and refuses a file
that has both or neither (and any component it needs but does not know). Regression and binary models without additions are still
written as version 1, with the same bytes as before.

### Component `additions`: models with additions to the sampler

A model built with `linear_covariates`, `random_intercepts`, `censored` / `y_upper`, `heteroskedastic = TRUE`, `nonparametric_errors = TRUE` or an ordered factor
with three or more levels (an ordinal model, `model$pred_type == "ordinal"`) is written with `format_version` `2L`; every other
model is still written as version 1, with the same bytes as before. A version-1 reader refuses version 2, as it would predict such a
model wrongly. Version 2 has every component of version 1 and one more, `additions`:

| Field | Type | Content |
|---|---|---|
| `description` | list | `ordinal`, `heteroskedastic`, `censored` (logical; `censored` since 2.3.0, absent in older files), `num_variance_trees`, `linear$names` (the training columns of the linear part, numeric, also columns of the model matrix), `group$name` and `group$levels` (the column of the random intercepts, which is not a column of the model matrix, and its levels in the order of the codes), `nonparametric_errors` = `TRUE` for a model with nonparametric errors (absent otherwise; see below), and `response_transform` = `"log"` for a model of `log(y)` (absent otherwise; see below) |
| `fit` | list | The engine's `bart::AugmentedFit` (`src/bart_augment.h`): `num_samples`, `num_linear`, `linear_center`, `linear_scale`, `num_groups`, `num_levels`, `heteroskedastic`, `variance_base`, `has_effect_forest`, `draws`, `kept_sigsqs`, and `ordinal_link` = 1 for an ordinal model with the cloglog link (absent for the probit link); for a model with nonparametric errors also `errors` (below) |
| `second_trees` | list or absent | The variance forest: `num_trees`, `tree_start` and `nodes` as in "Trees" |

`fit$draws` holds, for each kept sample in tree order, `draws_per_sample = num_linear + (num_groups > 0 ? num_groups + 1 : 0) + (num_levels > 0 ? num_levels - 1 : 0)` numbers, on the
transformed (or, for ordinal models, the probit) scale: the coefficients beta of the standardized linear covariates, then the random
intercepts of the groups and their variance tau^2, then the cutpoints c_1 = 0, ..., c_(K-1).

**Posterior draw** of sample `g` at a row with linear covariates `x_lin` and group code `h` (0-based in `group$levels`; -1 for a level
not in them): `eta = sum of the trees + sum_j (x_lin[j] - linear_center[j]) / linear_scale[j] * beta[j] + (h >= 0 ? b[h] : 0)`; a
regression maps `eta` as in "Response"; an ordinal model gives the class probabilities `Phi(c_k - eta) - Phi(c_(k-1) - eta)` with
`c_0 = -Inf`, `c_K = Inf` (the levels are `response$y_levels`, in their order); with `ordinal_link` = 1 (cloglog) the sum of the trees
`eta` is the logarithm of a rate and the class probabilities are `exp(-exp(c_(k-1) + eta)) - exp(-exp(c_k + eta))`, so
`P(y <= level k) = 1 - exp(-exp(c_k + eta))` (the description's `ordinal_link` is then `"cloglog"`). The **noise variance** of a draw on the scale of `y`
is `kept_sigsqs[g]`, or with `heteroskedastic` `variance_base * exp(sum of the variance trees of sample g) * (y_max - y_min)^2`, plus
`tau^2 (y_max - y_min)^2` for a new group. Censoring changes only how the model was fit (`bart_machine_aft_survival()` reads
`censored`).

**Nonparametric errors** (`nonparametric_errors = TRUE`, engine `src/bart_dpm.h`): `fit$errors` holds the Dirichlet-process mixture of every kept sample on the scale of the
trees, the response transformed to [-1/2, 1/2]:

| Field | Content |
|---|---|
| `error_base` | `nu`, `lambda`, `kappa` of the base measure and the number `n` of training records |
| `error_concentration` | `alpha` of every sample |
| `error_num_clusters` | `K_g`, the number of clusters of every sample |
| `error_clusters` | for sample 1, 2, ... in turn its `K_g` clusters, each as its size `c_j`, mean `mu_j` and variance `v_j`: `3 sum(K_g)` numbers; the sizes of a sample add up to `n` |

An error of sample `g` is from `N(mu_j, v_j)` with probability `c_j / (n + alpha)`, and with probability `alpha / (n + alpha)` it is `sqrt(lambda (kappa + 1) / kappa)` times
a t variable with `nu` degrees of freedom. Its mean `m_g = sum_j c_j mu_j / (n + alpha)` belongs to the regression function: add `m_g` to `eta` above for the draw of `E(y | x)`,
and the error around that draw is the one described here less `m_g`. Prediction intervals are the quantiles of the equal mixture over the samples of the draw plus that error, times
`y_max - y_min`. `kept_sigsqs` and `samples$sigsq` hold the variance of the errors of each sample. A reader that does not know `errors` must refuse the file.

**A model of `log(y)`** (`response_transform = "log"`, 2.3.0) is written this way too, also if it has none of the additions. Everything in the file is on the scale of `log(y)`. A draw of
`E(y | x)` is `exp(f + v / 2)`, where `f` is the draw of the regression and `v` its noise variance as above; the ends of a prediction interval are `exp()` of those of `log(y)`.

**Bayesian causal forests** (`bart_machine_bcf`, 2.3.0) are version 2 with `additions` too: the model (`trees`, `samples`,
`features`) is the mu forest, a regression whose last model-matrix column is `propensity` (a numeric training column); `additions` has
`description` (`bcf = TRUE`, `num_effect_trees`, `num_units`, `num_treated`), `fit` (with `has_effect_forest = TRUE`), `second_trees` (the
effect forest), `ate_draws` (the draws of the mean effect over the training rows) and `propensity_model` (the export, version 1, of the
probit model of the treatment, absent if the propensities were given). The **treatment effect** of sample `g` at a row (with its
propensity) is the sum of the effect trees of sample `g` times `y_max - y_min`.

The engine implements this as `bart::augmented_posterior` and `bart::treatment_effects`; `inst/export/reference_predictor.R` implements
the posterior draws (`bart_export_posterior`), the class probabilities of ordinal models (`bart_export_ordinal_probs`) and the treatment
effects of Bayesian causal forests (`bart_export_bcf_effects`).

### Version 3: quantile models

A model built with `quantile` is written as version 2 with `additions`, whether or not it has a linear part or random intercepts, but with `format_version` `3L`:
a reader of version 2 that does not know quantiles would take its predictions for means and its `kept_sigsqs` for the noise of `y`. `additions$description$quantile`
and `additions$fit$quantile` are both the probability of the quantile, strictly between 0 and 1. A posterior draw is computed as in version 2 and is a draw of
the **quantile of `y`** given the row. `response$y_min` and `response$y_max` are only the ends of the scale of the trees here: the range of the training `y`,
shifted by the same number so that a sum of trees of 0 is the sample quantile. `samples$sigsq` is the variance of the asymmetric Laplace errors,
`s^2 (1 - 2p + 2p^2) / (p (1 - p))^2` for their scale `s`; there are no prediction intervals. `in_sample` has `check_loss_train`, `PseudoR1` and
`share_below_train` instead of the statistics of squared errors.

`settings$k` is the `k` the model was built with, as for every model; its default is 5 for quantile models and 2 for all others.

### Component `multiclass`: multiclass models

A model of an unordered factor response with more than two levels (`?bartMachine_multiclass`, engine `src/bart_multiclass.h`) has
`model$pred_type == "multiclass"`, `response$y_levels` the K class labels in their order, and:

| Field | Type | Content |
|---|---|---|
| `method` | character | `"sequential"`, `"probit_independent"`, `"probit"` or `"logit"` |
| `class_labels` | character | the K class labels, in their order (as `response$y_levels`) |
| `forest_class` | character | the label of the class of each forest, in the order of `forests` |
| `last_class` | character or absent | sequential: the class left to the end; probit: the reference class (utility 0); absent for probit_independent and logit |
| `class_order` | character or absent | sequential: all K labels in the order of the binary models |
| `reference_class` | character or absent | probit: the reference class |
| `probit_num_mc` | integer | the number of normal vectors with which bartMachine simulates the probabilities of the probit |
| `forests` | list | one element per forest, each with the `tree_start` and `nodes` of "Trees" |
| `covariances` | array or absent | probit: (K - 1) x (K - 1) x `num_samples`, the covariance of the utilities of every kept sample, in the order of `forests` (its [1, 1] is 1) |

The components of version 1 (`features`, `missing_data`, `samples` with `sigsq` `NA`, `settings`) describe the one model matrix that
all forests split on; `trees` holds the first forest again, so that the components of version 1 stay complete. `in_sample` holds
`p_hat_train` (n x K, a column per label), `y_hat_train`, `confusion_matrix` ((K + 1) x (K + 1)) and `misclassification_error`.

**Sequential** (K - 1 forests): forest k is a binary probit model; its draw g at a row is q_k = pnorm(sum of its trees), the
probability of class `forest_class[k]` among the classes not yet split off. The draw of the class probabilities combines draw g of
every forest: P(forest_class[k]) = q_k prod_{j < k} (1 - q_j), and P(last_class) = prod_{j < K} (1 - q_j).

**Multinomial probit**: forest d is the utility of class `forest_class[d]`; its draw at a row is the sum of its trees, on no other scale.

- `"probit_independent"` (K forests): independent utilities W_k ~ N(G_k(x), 1); P(class k) is the integral over u of
  dnorm(u - G_k) prod_{j != k} pnorm(u - G_j). bartMachine integrates it with the trapezoid rule (step 0.2 on
  [max G - 9, max G + 9]) and divides the K results by their sum.
- `"probit"` (K - 1 forests): W = G(x) + e, e ~ N(0, covariance of the sample), and the utility of `last_class` is 0. P(class k) is
  the probability that the largest utility is that of k. bartMachine simulates it with `probit_num_mc` normal vectors (antithetic
  pairs) that are fixed for each posterior sample (drawn from a seed derived from the sample's number), so draws computed elsewhere
  agree with its own to within that simulation error.

**Multinomial logistic** (`"logit"`, K forests): forest d is the log weight g_d of class `forest_class[d]`, the sum of its trees; P(class k) = exp(g_k) / sum_l exp(g_l).

The posterior means are the means of these draws. `inst/export/reference_predictor.R` implements all four
(`bart_export_multiclass_posterior`). The engine's binary model file holds multiclass models as kinds 20-23 (`model_file_format.md`).

## What the file does not hold

- The training data (`X`, `y`), unless asked for ("Training data"), and the training rows in each node. So `node_prediction_training_data_indices()`,
  `get_projection_weights()` and the number of training rows per node of `extract_raw_node_data()` cannot be computed
  from the file, nor anything that refits the model or plots against the training data (`k_fold_cv()`,
  `bartMachineCV()`, `var_selection_by_permute()`, `cov_importance_test()`, `investigate_var_importance()`,
  `rmse_by_num_trees()`, `bartMachineArr()`, `pd_plot()`, `plot_y_vs_yhat()`, `check_assumption_error_normality()`, `check_assumption_homoskedasticity()`, `check_assumption_independence()`).
- The burn-in draws, the draws of the last chain beyond the kept samples, and the Metropolis-Hastings acceptances
  (`plot_convergence_diagnostics()`, `get_sigsqs(after_burn_in = FALSE)`).
- The state of the random number generators, so the random draws of `calc_prediction_intervals()` cannot be repeated
  exactly (the intervals can be computed from the draws and `samples$sigsq`).
