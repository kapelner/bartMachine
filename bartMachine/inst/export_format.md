# The bartMachine export format, version 1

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

`format_version` is an integer, now `1L`. A reader must refuse a version it does not know. The version is bumped for any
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

### Model

| Field | Type | Content |
|---|---|---|
| `pred_type` | character | `"regression"` or `"classification"` (binary) |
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
| `y_levels` | character or `NULL` | Classification: the two levels of `y`; the model predicts the probability of the first. `NULL` for regression |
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

## What the file does not hold

- The training data (`X`, `y`) and the training rows in each node. So `node_prediction_training_data_indices()`,
  `get_projection_weights()` and the number of training rows per node of `extract_raw_node_data()` cannot be computed
  from the file, nor anything that refits the model or plots against the training data (`k_fold_cv()`,
  `bartMachineCV()`, `var_selection_by_permute()`, `cov_importance_test()`, `investigate_var_importance()`,
  `rmse_by_num_trees()`, `bartMachineArr()`, `pd_plot()`, `plot_y_vs_yhat()`, `check_bart_error_assumptions()`).
- The burn-in draws, the draws of the last chain beyond the kept samples, and the Metropolis-Hastings acceptances
  (`plot_convergence_diagnostics()`, `get_sigsqs(after_burn_in = FALSE)`).
- The state of the random number generators, so the random draws of `calc_prediction_intervals()` cannot be repeated
  exactly (the intervals can be computed from the draws and `samples$sigsq`).
