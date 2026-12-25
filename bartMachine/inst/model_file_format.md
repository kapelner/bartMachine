# The bartMachine model file

The binary file in which every language that uses the engine saves a model and reads it back: R (`bart_machine_save()` /
`bart_machine_load()`), the C interface and the other bindings. The engine writes and reads it (`bartMachine/src/bart_model_file.h`:
`serialize_model()`, `deserialize_model()`), so every language writes the same bytes for the same model, on every platform. (The
`.rds` export of `bart_machine_export()`, specified in `export_format.md`, is a different file, for R alone.)

## Encoding

Everything is little-endian, whatever the machine.

| Item | Encoding |
|---|---|
| integer | 8 bytes, two's complement (a flag is the integer 0 or 1) |
| number | the 8 bytes of the IEEE 754 double, as an integer of the same bits |
| text | its length in bytes (integer), then its bytes (UTF-8, no terminator) |
| texts | their number (integer), then each text |
| integers of width w | their number (integer), then each in w bytes (w = 4: two's complement; w = 1: one byte) |
| numbers | their number (integer), then each number |

The file starts with the 8 bytes `BARTMOD\n` (42 41 52 54 4D 4F 44 0A) and the version (integer). A reader refuses a file without
them and a version it does not know ("written by a later version of bartMachine").

## Columns of the training data

`columns`: their number (integer, at least 1), then for each: name (text), is_factor (flag), the number of its levels (integer) and the
levels (each a text; none for a numeric column). New data are matched to them by name; the levels of a factor make its indicator
columns.

## A forest (one BART model)

The trees of all kept samples of all chains, as `ForestArrays` (`bart_forest.h`): the nodes of each tree in breadth-first order, the
two children of a node next to each other.

| Field | Encoding | Meaning |
|---|---|---|
| tree_start | integers, width 4 | where each tree's nodes start (samples x trees + 1 entries, the last the number of nodes) |
| split_attribute | integers, width 4 | the column of the split, -1 for a leaf |
| left_child | integers, width 4 | the position of the left child counted from the tree's root, -1 for a leaf |
| missing_right | integers, width 1 | 1 if a missing value goes right |
| value | numbers | the split value (at most it goes left) or the leaf's value |
| kept_sigsqs | numbers | regression: the sigma^2 draw of each kept sample; classification: none |

Every reader validates the arrays (`ForestView::validate`) before using them. No version holds the leaves' average responses (`ForestArrays::leaf_y_avg`, kept by fits with
`keep_leaf_y_avg`), so that the bytes of a model are the same in every language whether it was fitted with the option or not; the
`.rds` export of R keeps them (`export_format.md`).

## Version 1: one regression or classification model

Byte for byte as the bindings of version 2.2 wrote it (their reference files `bindings/reference/*/model.bart` are version 1). Written
on request (`serialize_model(model, 1)`, `write_model_file(model, 1)`), read forever.

```
"BARTMOD\n"  version = 1
classification (flag)  num_trees  num_samples  num_chains  has_seed (flag)  seed      (integers)
use_missing_data (flag)  missing_indicators (flag)
y_min  y_max                                                                          (numbers; the range the response was scaled from)
columns
features (texts: the columns of the model matrix, in order)
tree_start  split_attribute  left_child  missing_right  value  kept_sigsqs
```

It has no labels of the classes: a classification model predicts the probability of the class coded 1 (see "Classes" below). A model that has
labels loses them when it is written in this version.

## Version 2: one regression or classification model, trees compact

The default for regression, and for classification without labels of the classes, since 2.3.0 (a classification with labels is kind 2 of
version 3): the header of version 1 (with version = 2), then the trees in the compact
encoding below instead of the five arrays, then kept_sigsqs. The encoding comes from the work that shrank saved models in 2.3.0; R also
keeps the trees of a fitted model in memory in it (`fit$forest$bytes`).

### The compact encoding of the trees (versions 2 and 3)

Every tree of every kept sample in turn (sample after sample, tree after tree). A tree whose splits are, bit for bit, those of the same
tree in the sample before (most trees, since a Metropolis-Hastings step changes few) is the varint 0 followed by the values of its leaves
(numbers, in node order). Any other tree is its number of nodes (varint) followed, for each node in breadth-first order, by a varint
(0: a leaf; 1 + 2 x column + missing_right: a split) and its value (number). The children of the splits follow from the order and are not
written. A varint has 7 bits per byte, the lowest first, the high bit set if another byte follows. The form is unique: a reader refuses
a varint that is not in its shortest form and a tree written whole that could have been copied, so reading and writing again gives the
same bytes.

## Version 3: any kind of model

```
"BARTMOD\n"  version = 3
kind (integer, below)
use_missing_data (flag)  missing_indicators (flag)
columns
the number of forests (integer, at least 1), then for each:
    role (text, unique)
    classification (flag)  num_trees  num_samples  num_chains  has_seed (flag)  seed      (integers)
    y_min  y_max                                                                          (numbers)
    features (texts: the columns of this forest's model matrix)
    the trees, compact
    kept_sigsqs (numbers)
the number of named number arrays (integer), then for each, sorted by name (bytes): name (text), numbers
the number of named text arrays (integer), then for each, sorted by name (bytes): name (text), texts
```

Nothing may follow. The entries a kind needs are checked when it is written and read.

### Kinds

| Code | Kind | Version | Forests (roles) | Numbers | Texts |
|---|---|---|---|---|---|
| 1 | regression | 1 or 2 | the one forest | | |
| 2 | classification | 1 or 2 without labels of the classes, 3 with them | the one forest; in version 3 `model` (classification of y) | | in version 3 `y_levels` (required: the two labels, the first that of the class coded 1) |
| 10 | causal effects | 3 | `outcome` (features: covariates, `treatment`, then `propensity_score` if any), `propensity` if estimated | `binary`, `propensity_mode` (0 none, 1 estimated, 2 given), `overlap_rule` (0 sd, 1 chisq), `overlap_cut`, `exclude_flagged`, `conf_level`, `ate_draws`, `att_draws`, `atc_draws`, `estimates` (ATE, ATT, ATC by mean, sd, lower, upper), `num_averaged`, `num_flagged`, `num_units`, `num_treated` | `features` (of the covariates), `event_level` (a binary response's level, or none) |
| 11 | discrete-time survival | 3 | `event_1` (features: covariates, `time`) | `times` (the grid), `conf_level`, `num_subjects`, `num_records`, `num_censored`, `event_counts` | `features` |
| 12 | competing risks | 3 | `event_1`, ..., `event_C`, in order | as survival | `features` |
| 13 | recurrent events | 3 | `intensity` (features: covariates, `time`, `num_previous`, `time_since`) | `times`, `conf_level`, `num_subjects`, `num_records`, `num_events` | `features` |
| 14 | two-part (hurdle) | 3 | `zero` (classification of y > 0), `positive` (regression of log y or y) | `log_transform` (0 or 1), `conf_level`, `num_rows`, `num_zeros`, `seed` (of the predictive draws, if any) | `features` |
| 15 | counts (Poisson or negative binomial, log-linear) | 3 | `intensity` (log f(x): the sum of the trees itself, `y_min` -0.5, `y_max` 0.5, `kept_sigsqs` 1) | `ln_base_rate` (log mu_0), `dispersion` (negative binomial: kappa of every kept sample; Poisson: none), `prior_sd`, `dispersion_prior` (2), `conf_level`, `num_rows` | `features` |
| 20 | multiclass, sequential binary models | 3 | `forest_1`, ..., `forest_<K-1>` (binary probit models, `classification` set), in order | `forest_class` (the class, 0-based in `class_labels`, each forest splits off), `last_class` (the class left to the end), `num_mc` | `class_labels` (the K labels in the order of the class codes) |
| 21 | multiclass, multinomial probit with independent utilities | 3 | `forest_1`, ..., `forest_<K>` (utilities: the sum of the trees itself, `y_min` -0.5, `y_max` 0.5, `kept_sigsqs` 1) | `forest_class` (the class of each utility), `last_class` (-1), `num_mc` | `class_labels` |
| 22 | multiclass, multinomial probit with correlated utilities | 3 | `forest_1`, ..., `forest_<K-1>` (utilities as for 21) | `forest_class`, `last_class` (the reference class, whose utility is 0), `num_mc` (the normal vectors per sample of the simulated probabilities), `covariances` ((K-1) x (K-1) x num_samples, column-major, in the order of the forests) | `class_labels` |
| 23 | multiclass, multinomial logistic (log-linear) | 3 | `forest_1`, ..., `forest_<K>` (log class weights: the sum of the trees itself, as for 21) | `forest_class` (the class of each forest), `last_class` (-1), `num_mc` (not used) | `class_labels` |
| 24-29 | reserved: multiclass | | | | |
| 30 | linear part (and possibly censoring) | 3 | `model` (the mean forest) | the `AugmentedFit` of `bart_augment.h` (`num_samples`, `num_linear`, `linear_center`, `linear_scale`, `num_groups`, `num_levels`, `heteroskedastic`, `variance_base`, `has_effect_forest`, `draws`: per kept sample beta, then the intercepts and tau^2, then the cutpoints; `kept_sigsqs`), `num_variance_trees`, `prob_rule_class`, `censored` | `pred_type` (`regression`, `classification` or `ordinal`), `y_levels` (classification and ordinal: the labels in order, the first the class coded 1), `linear_names` (the training columns of the linear part), `group_name`, `group_levels` (in code order) |
| 31 | random intercepts (and possibly a linear part) | 3 | as 30 | as 30 | as 30 |
| 32 | ordinal (cumulative probit, K >= 3 levels; any of the parts above) | 3 | as 30 (on the probit scale) | as 30 | as 30; `y_levels` required |
| 33 | heteroskedastic (any of the parts above) | 3 | `model`, `variance` (the variance forest: `y_min` -0.5, `y_max` 0.5, no sigma^2 draws, samples aligned with `model`'s) | as 30 | as 30 |
| 34 | Bayesian causal forest | 3 | `mu` (regression; its last feature `propensity`), `effect` (the effect forest, as `variance` above; effect = sum x (y_max - y_min) of `mu`), `propensity` (the probit model of the treatment on the covariates, if the propensities were estimated) | the `AugmentedFit` (`has_effect_forest` 1), `num_units`, `num_treated`, `ate_draws`, `num_effect_trees` | `features` (of `mu`) |
| 35 | censored regression (AFT or interval censoring) without the other parts | 3 | `model` | as 30, `censored` 1 | as 30 |
| 36 | regression of log(y) that predicts on the scale of y (`response_transform = "log"`), with any of the parts of 30, 31 and 33 or none | 3 | `model`, and `variance` if heteroskedastic | as 30, `censored` 0 | as 30 |
| 37 | regression of a quantile (`quantile` in R), with any of the parts of 30 and 31 or none | 3 | `model` | as 30, `censored` 0, and `quantile`, strictly between 0 and 1 (no other kind has it), and `k`, the `k` of its prior (for display; optional) | as 30 |
| 38 | regression with nonparametric errors (`nonparametric_errors = TRUE`), with a linear part or without | 3 | `model` | as 30 (`kept_sigsqs`: the variances of the errors), and `error_base` (4), `error_concentration` (one per sample), `error_num_clusters` (one per sample) and `error_clusters` (size, mean and variance of every cluster, sample after sample), as in `export_format.md` ("Nonparametric errors") | as 30 | |
| 39 | reserved: additions to the sampler | | | | |

The code of a model with additions names its most specific part, in the order 37, 36, 34, 32, 38, 33, 31, 30, 35 (`bart::augmented_kind`); kinds
30-33 and 35-37 store the same entries (37 also `quantile`), so any combination of parts is held. The training columns of these kinds include the column of the
random intercepts, which is not a feature of the trees. A forest of version 3 may have no sigma^2 draws (the variance and effect
forests). The engine converts an `AugmentedFit` to these numbers and back with `store_augmented_fit()` / `augmented_fit_of()`.

Required for reading: causal `outcome` and `binary`; survival and competing risks `event_1` and `times`; recurrent `intensity` and
`times`; hurdle `zero`, `positive` and `log_transform`; counts `intensity`, `ln_base_rate` and `dispersion`; multiclass (20-23) `class_labels` (at least 3), `forest_class` (one per forest), `last_class`,
the forests `forest_1`, ... in order (K - 1, or K for kinds 21 and 23; binary probit forests for 20 only) and, for 22, `covariances`. The
sequential order of the classes is `forest_class` followed by `last_class`; the class probabilities are computed as in `export_format.md`
("Component `multiclass`"), by `bart::multiclass_probabilities` (`src/bart_multiclass.h`, with `stored_multiclass()` and
`multiclass_of_stored()` to convert). The other entries are for display and for `print()`.

**Kind 15.** A draw of the mean count at a row with the exposure `e` is `e exp(ln_base_rate + f)`, `f` the draw's sum of trees; the count is Poisson, or negative binomial
with the variance mean + mean^2 / kappa, kappa the draw's `dispersion`.

Versions before 2.3.0 refuse kinds 15 and 23 as unknown, and so far only R reads them (the packages of the other languages refuse them by name).

**Kind 38.** The numbers of the error distributions have a variable length: a reader checks that every count is an integer from 1 to the number of records, that `error_clusters` holds
exactly three numbers for each of the clusters that `error_num_clusters` counts, and that the sizes of a sample's clusters add up to the number of records (`bart::error_draws_of`).
Only this kind has these numbers; a file of another kind with them is refused.

**Kind 36.** Every number of the file (`y_min`, `y_max`, the trees, `kept_sigsqs`, `draws`) belongs to the model of log(y). With `f` a draw of the regression and `v` the variance of
its noise at the row, a draw of `E(y | x)` is `exp(f + v / 2)`: predictions are the mean of these draws and credible intervals their quantiles. The ends of a prediction interval of `y` are
`exp()` of those of `log(y)`.

**Kind 37.** A draw of the regression is a draw of the quantile of `y`; there are no prediction intervals. `y_min` and `y_max` of the forest are the range of the
training `y` shifted by one number, so that a sum of trees of 0 is the sample quantile: they convert the trees as in every regression but are not the smallest and
largest `y`. `kept_sigsqs` are the variances of the asymmetric Laplace errors of the working model, `s^2 (1 - 2p + 2p^2) / (p (1 - p))^2`.

## Classes

A classification model predicts the probability of the class coded 1 in the response that the engine was fitted to. R codes the first
level of the response 1 (`y_levels[1]`); the other languages code 1 the class that their user names, by default the second label in
sorted order. The file names the classes in `y_levels`, as those of the kinds with additions to the sampler do: two texts, first the label
of the class coded 1, whose probability is predicted, then the other. So a model that is loaded in any language has its labels, and none can
swap the classes. The labels are texts, whatever the response was: numbers, logicals and factors come back as their texts (`"1"` for 1
and 1.0; the texts of true and false are those of the language that wrote them), and no language turns them back into numbers.

A writer and a reader refuse labels that are not two, that are equal (byte for byte), that are not valid UTF-8 or that have a null
character. A label may be empty and of any length.

**Files without labels.** Versions 1 and 2 hold a classification without its labels: files of 2.2 and of the development versions of 2.3.0, models that were
fitted to 0/1 codes through the C or C++ interface and never given labels, and files written in these versions on request. They are read forever. The user gives
their labels when loading, in the order that the language's function documents; without them R names the classes `"1"` and `"0"`, and the other
languages predict probabilities but no labels. Such a model is written without labels again, with the same bytes, until it is given some.

**Labels given for a file that has some** must be the file's, in the same order; any others, also the same two in the other order, are an
error in every language, as the classes would be swapped or renamed unnoticed.

**An older reader** refuses a file with labels and says why: a reader of version 1 (2.2) by the version number ("written by a later version of bartMachine"), one of a
development version of 2.3.0 that reads version 3 by the kind ("holds a kind of model that this version of bartMachine does not know (2)"). For such readers write version 1 or 2, which have no
labels, and give the labels when loading.

**Why version 3** and not an optional field at the end of version 2: version 3 is made for named entries, so nothing about the layout is new; the field has the name
and the order that it has in the other kinds; and versions 1 and 2 keep their one form, whose readers refuse anything after the last array as damage. A regression, and a
classification without labels, are not changed by a byte.

## Rules for extending the file

- A new kind of model takes a new kind code (in its reserved range) and stores its parts in version 3: its forests by role (several
  forests, e.g. one per class or a variance forest, are several roles), and everything else as named number arrays (matrices
  column-major with their dimensions as another array, e.g. `sigma` and `sigma_dim`) and named text arrays (labels of classes, names of
  levels). It documents its roles and names in the table above and adds its checks to `check_stored_kind()` in `bart_model_file.cpp`.
- A reader refuses a kind code it does not know, with a message that names the code. So older versions of the engine refuse newer
  kinds cleanly, and a reader of an older version refuses every later file by its version number.
- Adding entries to an existing kind is allowed when readers that do not know them can ignore them (they must not change the meaning
  of what is there). Anything that a reader must understand to use the model correctly, or a change of the encoding, needs a new
  version number; readers keep reading every older version.
- Versions 1 to 3 never change; version 1 is what the bindings' reference files `bindings/reference/*/model_v1.bart` are, version 2 what `regression/model.bart` and `classification/model_v2.bart` (without
  labels) are, and version 3 what `classification/model.bart` (with labels) is (all checked by SHA-256).
