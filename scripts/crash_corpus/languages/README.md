# The crash corpus of the other languages

The same seed gives the same numbers in every language, and a saved model the same bytes (`bindings/reference/README.md`). So R's results are the
expected ones: `make_corpus.R` writes awkward data sets, every kind of model with varied options, and what R makes of each case; a small program in every language
(`python/run.py` is the template) runs the cases and writes down what its package makes of them; `compare.py` compares, bit for bit. The workflow is `.github/workflows/crash-corpus-languages.yml`.

```
Rscript make_corpus.R CORPUS                                  # with the R package in R_LIBS; --datasets, --models, --seed, --cores
python drive.py CORPUS python.txt -- python python/run.py         # starts the runner again after a crash or a hang
python compare.py CORPUS report.md python=python.txt ruby=ruby.txt ...
```

A runner has no opinion: it does not compare, skip or repair anything. What a language cannot do, `compare.py` knows (`KNOWN`). It takes three arguments: the corpus, the results file, to
which it **appends**, and the first case to run (cases with a smaller number are skipped).

## What a runner reads

UTF-8 text, lines ended by `\n`, fields separated by tabs, without quotes; names and levels may hold spaces, quotes, `;` or be empty. Numbers have 17 significant digits and must be read exactly;
`NaN` is a missing value, `Inf` and `-Inf` are infinite.

`data/<data set>.txt`: `table <rows>`, then a line per column, then `end`:

- `number <name> <value>...`
- `factor <name> <number of levels> <level>... <code>...`: codes from 0, -1 is a missing value; the levels are sorted by their bytes and all occur

`cases.txt`, for each case: `case <id> <data set> <model> <function>`, then the arguments of the function, one per line, by R's names, which every language has in its own case style:

- `real`, `integer`, `flag` (0 or 1), `text`: `<kind> <name> <value>`; `reals`, `integers`, `flags`, `texts`: a vector. A vector may also come under the singular name if it has more than one value, and an argument that is always a vector comes under the plural one even with a single value
- `classes <name> <number of levels> <level>... <code>...`: a response of classes, its codes from 0. In `bart_machine` the probability of the **first** level is predicted (`positive_class`)
- `events event_times <subjects>`, then for each subject `of <time>...` (possibly `of` alone)
- `groups interaction_constraints <groups>`, then for each group `of <column name>...`

then `rows <number>...` (recurrent events only: the subjects, from 0, whose histories belong to the rows to predict), the tables `training <rows>` (rows of the training data) and `odd <rows>` (numbers far
outside, a level that the training data did not have, missing values) with their columns, and `end`. Among the arguments, `nu_cvs` and `q_cvs` of `bart_machine_cv` are the one pair of its
`nu_q_cvs`, and it has 2 folds (`k_folds`), given as `folds_vec` from 0.

A runner passes on **every** argument of a case, whatever it is: besides those of the models, all options of `bart_options` (`alpha`, `beta`, `k`, `q`, `nu`, `mh_prob_steps`, `thin`, `num_cuts`,
`sparse`, `sample_k`, `num_warm_start`, `factor_orders`, `cov_prior_vec`, `sig_sq_est`, ...; `cov_prior_vec` has a weight per column of the data), `conf_level` and `num_time_points` of the models
that have them, and `impute`, `effect_alpha`, `effect_beta`, `effect_k` of `bart_machine_bcf`. An argument that the runner does not know is an `error` of the step `fit`, never ignored.

## What a runner writes

For each case, flushed after every line, so that a crash loses nothing. A step that fails writes `<step> refused <message>`, or `<step> error <message>` if the error is not one that the
package made for its user (no such method, a null pointer, an index).

| Line | What |
|---|---|
| `case <id> <data set> <model>` | before anything else of the case |
| `fit ok` | fitted on 2 threads. If refused, nothing else follows but `end` |
| `training <result> <number>...` | predictions of the table `training`, a line per result (below) |
| `odd <result> <number>...` | of the table `odd` |
| `saved sha256 <hex>` | of the file that the model's save function writes; only without `factor_orders` among the arguments, as the next two |
| `loaded <result> <number>...` | the predictions of `training` by the model read from that file |
| `threads sha256 <hex>` | of the saved file of the same fit on 1 thread |
| `lacking ok`, `lacking refused <message>` | predicting `training` without its first column (which must be refused); only if there are at least two columns |
| `text ok` | the model's summary as text could be made |
| `end` | |

and `finished` after the last case. A runner that knows the analysis functions (below) writes after `threads` and before `lacking` a line `fn:<analysis> <result> <number>...` per result. Numbers must be read back exactly (17 digits, or the shortest form that does).

## The results, by function

All numbers of the first row first, then those of the second, and so on.

| Function | Results |
|---|---|
| `bart_machine`, `bart_machine_cv` (its model) | `mean`; `lower`, `upper` (credible interval, 0.95); regression: `prediction_lower`, `prediction_upper` |
| `bart_machine_extended` | `mean`, `lower`, `upper`, and `prediction_lower`, `prediction_upper` if the model has them |
| `bart_machine_multiclass` | `mean`: the probabilities of all classes, in the order of the levels |
| `bart_machine_ordinal` | `class_probs`: of all levels |
| `bart_machine_count` | `mean`, `lower`, `upper`, `pi_lower`, `pi_upper`, `prob_zero`, at the exposure 1 |
| `bart_machine_hurdle` | `mean`, `lower`, `upper`, `pi_lower`, `pi_upper` |
| `bart_machine_survival` | `survival_mean`, `survival_lower`, `survival_upper`: for each row, all times |
| `bart_machine_competing_risks` | `survival_mean`; `incidence_mean`: for the first event, for each row, all times; then for the second event |
| `bart_machine_recurrent` | `expected_mean`, with the histories of the subjects in `rows` |
| `bart_machine_causal` | `cate_mean`, `mu_0`, `mu_1` |
| `bart_machine_bcf` (`bcf_effects`) | `cate_mean`, `cate_lower`, `cate_upper` |

## The analysis functions

`analyses.txt` has lines `<case> <analysis> [<column> [<value>...]]`: four of the functions below, by R's names, for each case of `bart_machine` with an ordinary number of rows. A runner calls its own function of each
with the model of the case, or for those that fit models of their own (marked *) with its data and all its options (except `num_trees`, if the table gives another), **on one thread**, as R did: a refit of a classification
has a chain per thread. All others keep their defaults. A matrix is written column by column; features are in the order of the model. What a language does not have is left out of its `fn:` lines and listed in
`compare.py`. Until a runner writes any, `compare.py` does not expect them. Settings: `num_permutations = 3`, `num_trees = 5`, `num_replicates = 2`, `k_folds = 2`, `seed = 1` where the function has them, and

| Analysis | Further arguments | Results |
|---|---|---|
| `get_var_counts_over_chain`, `get_var_props_over_chain` | | `splits`, `trees`: of both types |
| `get_sigsqs` | | `sigsqs` |
| `bart_machine_convergence_diagnostics` | `num_rows = 5` | `rhat`, `ess_bulk`, `ess_tail`, `geweke_z_max`, `max_rhat` |
| `check_assumption_homoskedasticity` | | `statistic`, `p_value`, `residuals` |
| `check_assumption_independence` | the order n, ..., 1; `num_permutations = 9`, `bart_permutations = 3` | `statistic`, `p_value` |
| `check_assumption_error_normality` | | `statistic`, `p_value` (compared to 1e-9) |
| `check_calibration` | `num_bins = 5` | `statistic`, `p_value`, `folds` (from 1), `pit` or `p_hat` |
| `log_predictive_density` | | `log_density`, `se`, `mean`, `pointwise` |
| `check_posterior_predictive` | `mean`, `variance`, `min`, `max`; `num_draws = 20` | `observed`, `mean`, `lower`, `upper`, `p_value`, `replicated` |
| `check_systematic_error_regions` | `num_sign_flips = 9` | `n`, `mean_error`, `lower`, `upper`, `statistic`, `p_value`, `share_of_mse`, `errors` |
| `check_extrapolation` | the table `odd` | `dissimilarity`, `flagged`, `threshold` |
| `cov_importance_test`* (of `<column>`), `linearity_test`* | | `fit`, `permuted_fits`, `p_value` |
| `k_fold_cv`* | | `predictions`, `folds` (from 0), `rmse`, `L1_err` or `brier_score`, `log_loss` |
| `investigate_var_importance`*, `interaction_investigator`* | | `mean` |
| `var_selection_by_permute`* | | `inclusion` |
| `rmse_by_num_trees`* | 2 and 5 trees, one replicate | `rmses` |
| `pd_plot` | of `<column>` at the `<value>`s | `averages`: values x draws |
| `get_projection_weights` | the table `training` | `weights` |
| `tidy.bartMachine`, `glance.bartMachine` | | their columns of numbers |
| `bartMachineArr`* | 2 models | `mean`: the predictions of `training` |

## A language's folder

`<language>/ci.sh CORPUS RESULTS` copies the engine into the package (`bindings/vendor.py`), builds the package and the runner, and runs `drive.py`, from the root of the repository. The
toolchain is there already. The runner's sources lie beside it.
