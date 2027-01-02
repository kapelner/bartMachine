# bartmachine for Stata (beta)

**A beta.** It has been run in one Stata so far, StataNow 19.5 MP on Linux and Windows, where its test suite passes (the commands, the reference models
exactly, the help files, the example and the vignette do-file: `stata/tests/run_in_stata.py`); not yet in Stata 14 to 18 or on macOS
([TESTED.md](TESTED.md) says exactly what was and was not run). It is released as a beta from GitHub only. Please report what fails, and what
works, at https://github.com/kapelner/bartMachine/issues.

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation, partial dependence and the diagnostic graphs. The computations are those of the R package
[bartMachine](https://github.com/kapelner/bartMachine), by the same C++ engine: the same data, options and seed give the same model, bit for bit,
as in R, Python and the other languages, and a model saved in one is read by all.

```stata
sysuse auto
bart_machine price mpg weight length i.foreign, seed(1) num_chains(4)
predict yhat
predict lo hi, credible level(90)
predict plo phi, prediction
plot_convergence_diagnostics
var_selection_by_permute
bart_machine_save using mymodel
```

(Runs in StataNow 19.5 MP on Linux; see [TESTED.md](TESTED.md).)

## Installing

Stata 14.1 or later, on Windows or Linux (64-bit x86-64) or macOS (Apple Silicon or Intel). Nothing else: the engine is compiled into a plugin,
so neither Python nor R is needed. In Stata:

```stata
net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/") replace
net get bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-net/")
bart_machine_build_info
```

`net install` takes the plugin of your computer. `net get` copies the example do-files into the working directory; it is optional.
`bart_machine_build_info` checks that the plugin loads and that a tiny fit works; it returns `r(ok)` (1 or 0), `r(bartmachine_version)` and
`r(engine_version)`. Then `help bartmachine`.

**After an update, restart Stata.** A plugin that was used stays in memory until Stata exits, so that models outlive `clear all` and `discard`; the
commands stop with a message if the plugin in memory is not of their version.

On Linux the plugin uses `libgomp.so.1`, GCC's OpenMP library, which most systems have (else: `apt install libgomp1` or `dnf install libgomp`). On
macOS it is built without OpenMP and uses one thread; the results are the same.

### From a checkout

```
cmake -S stata/plugin -B build/stata && cmake --build build/stata --target plugin --parallel 4
```

makes `build/stata/bartmachine.plugin` (it needs the headers that [cpp_tests/README.md](../cpp_tests/README.md) names, but no Stata; the first time
it downloads StataCorp's `stplugin.h` and `stplugin.c`). Put it, as
`bartmachine.plugin`, and the ado and help files of this folder where Stata finds them (`adopath`).

## The commands

The commands have the names of R's functions, without a prefix; the one that fits a model is `bart_machine`. Three names are too long for Stata (32 characters):
`check_assumption` with the name of the check, `bart_machine_convergence` and `node_prediction_training_data`. Commands that R has no function for begin with
`bartmachine_`. The options have the names of R's arguments, but `level(#)`, Stata's own, in percent.

| Command | What it does |
|---|---|
| `bart_machine depvar predictors [if] [in] [, options]` | fits a model; `i.var` and string variables are factors; `classification` for a response with two values; its output ends with R's `summary()` of the model |
| `bart_machine [, prob_rule_class(#)]` | the output of the last model again (replay), with R's `summary()`; `prob_rule_class()` for its confusion matrix |
| `predict` | posterior means or probabilities, classes, credible and prediction intervals, posterior draws, after every kind of model |
| `get_var_props_over_chain`, `investigate_var_importance` | inclusion proportions of the features: in the model, and over several models |
| `interaction_investigator` | interaction counts, of the model or over several models |
| `pd_plot` | partial dependence on a feature, with its plot (`noplot`: without) |
| `bart_machine_arr #` | more models of the same data and options (R's `bartMachineArr()`): `r(arr)`, which `predict, average()` averages |
| `var_selection_by_permute`, `var_selection_by_permute_cv` | variable selection by permutation; with the rule chosen by cross-validation (R's `var_selection_by_permute_cv()`) |
| `cov_importance_test` | permutation test of predictors (`stop_alpha()`: R's early stop) |
| `linearity_test` | whether the response is linear in the predictors (R's `linearity_test()`) |
| `bart_machine_convergence` | R's `bart_machine_convergence_diagnostics()`, printed as R prints it |
| `check_assumption error_normality\|homoskedasticity\|independence` | R's `check_assumption_*()`: tests of the assumptions about the noise; the first two draw R's plot of the residuals (`noplot`: they do not) |
| `check_calibration`, `log_predictive_density`, `check_posterior_predictive`, `check_survival_predictions`, `check_causal_assumptions`, `check_systematic_error_regions`, `check_extrapolation` | R's checks of a fitted model, with its numbers, text and plots (`noplot`: without); `check_calibration y if !train` checks new data. All are in `help check_calibration` |
| `bartmachine_summary` | the numbers of R's `summary()` and `glance()` in `r()`, and `r(tidy)`, R's `tidy()` |
| `extract_raw_node_data`, `node_prediction_training_data`, `get_projection_weights` | the nodes of the trees of a posterior sample, the leaves that observations reach and share, the projection weights of the training observations |
| `dummify_data predictors, generate(stub)` | the model matrix that the trees split on (R's `dummify_data()`) |
| `k_fold_cv` | cross-validation over a grid of hyperparameters (R's `k_fold_cv()` at every point) |
| `bart_machine_cv depvar predictors` | the model with the best hyperparameters, over a grid or by a search (R's `bartMachineCV()`), also with `sample_k_cvs()`, `sparse_cvs()` and `heteroskedastic_cvs()`: `e(cv_stats)`, `e(cv_trials)` |
| `rmse_by_num_trees` | RMSE by number of trees |
| `bart_predict_for_test_data` | predictions of test data and their errors as R computes them, or the errors of given predictions (L1, L2, RMSE, pseudo R²; misclassification, Brier score, log loss) |
| `plot_convergence_diagnostics`, `plot_y_vs_yhat` | how the sampler went; fitted against actual values |
| `bartmachine_graph kind` | the other graphs of the R package: `sigsqs`, and the results of the commands above, by the name of the command: `investigate_var_importance`, `interaction_investigator`, `rmse_by_num_trees`, `cov_importance_test`, `var_selection_by_permute` |
| `get_error_density` | the density of the errors of a model with `nonparametric_errors` |
| `get_sigsqs`, `get_var_counts_over_chain`, `get_linear_part`, `get_cutpoints` | the posterior draws of sigma^2, of the counts of splits or of trees, of the linear part and the random intercepts, and of the cutpoints, as a CSV file |
| `bartmachine_draws` | the draws of the concentration of the sparse prior, or of average effects, as a CSV file |
| `bart_machine_build_info` | whether the installation works, and how the engine was compiled |
| `set_bart_machine_gpu`, `bart_machine_gpu_status`, `bart_machine_gpu_devices` | prediction on a GPU: `auto`, `off` or a vendor; what is used, or why it is the CPU; the GPUs of this computer |
| `bart_machine_save`, `bart_machine_load` | models in files that every language of bartMachine reads |
| `bartmachine_drop` | frees models |
| the option `nowait` of every command that builds a model, `bart_machine_progress`, `bart_machine_watch`, `bart_machine_stop`, `bart_machine_wait` | a model built in the background (R's `wait = FALSE`): how far it is, a graph of its draws that is renewed until it is done, its early end with the draws that there are, and the wait for it, which makes it the current model |
| `bart_machine depvar predictors, classification` with three or more values | a model of three or more classes (`multiclass_method()`, `class_order()`, `reference_class()`); `predict p1 p2 p3, pr` and `predict c, class` |
| `bart_machine_causal depvar treatvar covariates` | causal effects of a binary treatment (R's `bart_machine_causal()`): `e(estimates)`; `predict`: `cate`, `credible`, `mu0`, `mu1` |
| `bart_machine_survival timevar eventvar covariates` | discrete-time survival (R's `bart_machine_survival()`): `e(times)`; `predict`: `rmst`, `credible`, `median`, `survival(#)` |
| `bart_machine_competing_risks timevar eventvar covariates` | competing risks (R's `bart_machine_competing_risks()`), with the predictions of survival and `incidence(#)` with `cause(#)`, the cumulative incidence |
| `bart_machine_hurdle depvar covariates` | a two-part model of a response with zeros (R's `bart_machine_hurdle()`); `predict`: `mean`, `credible`, `prediction`, `probzero`, `positive` |
| `bart_machine_count depvar covariates, exposure() family()` | Poisson and negative binomial counts (R's `bart_machine_count()`); `predict`: `mean`, `credible`, `prediction`, `probzero`, `draws`, with `exposure()` |
| `bart_machine_recurrent timevar eventvar covariates, id()` | recurrent events (R's `bart_machine_recurrent()`), an observation per event and one at the end of the follow-up; `predict`: `expected`, `credible`; `bartmachine_records` writes the intensities by subject and time |
| `bart_machine_bcf depvar treatvar covariates` | Bayesian causal forests (R's `bart_machine_bcf()`), which impute missing covariates (not with `noimpute`): `e(estimates)`; `predict` as after `bart_machine_causal` |
| `bart_machine depvar predictors, linear_covariates() random_intercepts() censored() y_upper() heteroskedastic ordinal` | a linear part, random intercepts, censored and ordinal responses, unequal variances; `predict` also has `sd` and, for an ordinal response, a probability per category |
| `bart_machine depvar predictors, quantile(p) linear_covariates() random_intercepts()` | a regression of the `p` quantile of the response instead of its mean; `predict` and `credible` are of it, there are no prediction intervals, and `bart_predict_for_test_data` and `k_fold_cv` give the check loss |
| `bart_machine_cv depvar predictors, ordinal` | an ordinal model tuned by the ranked probability score; `k_fold_cv`, `cov_importance_test`, `pd_plot`, the importance and the selection commands work after it |
| `bartmachine_curves` | survival curves, cumulative incidences, median and restricted mean survival times, after `bart_machine_survival` and `bart_machine_competing_risks` |
| `bart_machine_aft_survival, times()` | survival curves of a censored model (R's `bart_machine_aft_survival()`) |
| `bart_machine_hazard_ratio, over(varname)` | the hazard ratio of two sets of observations after `bart_machine_survival` and `bart_machine_competing_risks` (R's `bart_machine_hazard_ratio()`) |

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverage_by_prediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

The guide is the help file, `help bartmachine` ([bartmachine.sthlp](bartmachine.sthlp)): the commands, a worked regression with
intervals and checks of convergence, classification, missing values, importance and selection, cross-validation, partial dependence, saving and
sharing models, and how to cite. Every command has its help, some a topic with others (the overview links them all): Stata installs at most 100 files of a package; that of `bart_machine` has the options of the models. [bartmachine_example.do](bartmachine_example.do) runs every
command on the automobile data. The vignette of R's package, with R's data, settings and seeds, is
`help bartmachine_vignette` ([bartmachine_vignette.sthlp](bartmachine_vignette.sthlp)) with [bartmachine_vignette.do](bartmachine_vignette.do);
its outputs come from the plugin run without Stata, and its theory is in [bartmachine_vignette_theory.md](bartmachine_vignette_theory.md).

## How it is built

The ado files are thin. Each parses what only Stata can parse (variables, `if`, `in`, `using`), puts its arguments into local macros, and hands them to
the plugin ([plugin/](plugin/)), C++ on the engine's C interface (`bindings/c/bart.h`), which is linked into it. All options after the comma are parsed
in the plugin, so that the parsing is tested; this is why options cannot be abbreviated.

A plugin of Stata can neither create variables or matrices nor read value labels. So the plugin says what it needs, and one helper,
[_bartmachine_run.ado](_bartmachine_run.ado), gives it the variables (value labels as strings), makes the matrices and variables of the result, and
lets the plugin fill them. [plugin/host.hpp](plugin/host.hpp) describes the calls.

| File | |
|---|---|
| `plugin/host.*` | Stata's side: macros, data, results, errors, the Break key |
| `plugin/commands.cpp` | the commands: options, data, the calls of the engine |
| `plugin/engine.*` | the engine's C interface with C++'s ownership |
| `plugin/graphs.cpp` | from the engine's figures to `twoway` commands |
| `plugin/json.*` | the file beside a saved model, and the figures |
| `plugin/stplugin.*` | StataCorp's plugin interface 3.0 (their copyright): not in the repository, CMake downloads it from https://www.stata.com/plugins/ |

- **Models** live in the plugin, by name (`name()`, default `bartmachine`); `e(model_name)` holds the name. They outlive `clear all` and
  `discard`, and are lost by `bartmachine_drop` and when Stata exits: `bart_machine_save` keeps them.
- **The Break key** ends every call of the engine within a fraction of a second, with return code 1.
- **Factors**: the levels are texts, the value labels of a variable where it has them, else its numbers without trailing zeros, else its strings.
  They are sorted by their bytes, as in every language of bartMachine.
- **Missing values**: `.`, `.a` to `.z` and the empty string. They are an error without `use_missing_data`; with it the trees split on them. `bart_machine_bcf` imputes them.
- **Model files** are the engine's. They hold the names of the classes. The values that value labels stand for and the roles of the Stata variables, which the format does
  not hold, are in a small JSON file beside the model, `<file>.json`. Other languages read the model file and ignore the JSON file;
  `bart_machine_load` reads a model of another language with `depvar()`, and with `classes()` if the names of its classes are not numbers.
- **Graphs** are translated from the engine's description of each figure (`bindings/plot/README.md`) into `twoway` commands, so they are Stata
  graphs that can be edited and exported.
- **Statistics**: the package computes none itself.
- **The trees drawn to files**: `print_tree_illustrations` of `bart_machine` and `bart_machine_cv` draws the trees of the new model to PNG files in the working
  directory, one per posterior draw.
- **Messages**: `verbose` shows what R's `verbose = TRUE` prints (`bart_machine`, `bart_machine_cv`) and R's warnings (`predict`: levels that the
  training data did not have; `var_selection_by_permute`, `var_selection_by_permute_cv`: too few permutations). It is off by default.
- **Threads**: `threads(#)`, else the environment variable `BARTMACHINE_THREADS`, else all processors. Results do not depend on the number.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Tests

```
python -m pytest stata/tests
```

with a Python that has `bartmachine` (from `python/`), `numpy` and `pytest`, which only the tests need, to compare. The tests run the compiled plugin
(`BARTMACHINE_PLUGIN`, else `build/stata/bartmachine.plugin`, which is built if it is not there) against a stand-in for Stata,
[tests/host.py](tests/host.py), that fills the table of functions that Stata gives a plugin. They need no Stata, and include the reference models of
`bindings/reference`, which must be reproduced exactly. Where Stata is installed, `tests/test_in_stata.py` also runs the test do-files in real
Stata, through

```
python stata/tests/run_in_stata.py [--python PYTHON] [--stata STATA] [TEST ...]
```

which finds Stata (`STATA`, else `stata-mp`, `stata-se` or `stata` on the PATH, else `~/stata/`), installs the package with `net install` into a
scratch folder (its own `PLUS` and `PERSONAL`), and runs `tests/stata_*.do` in batch mode: the commands, the reference models (bytes, predictions and
R's summary, exactly), the models built on the fits, what only a plugin has to show, every help file through `translate`,
`bartmachine_example.do`, and `bartmachine_vignette.do` with its numbers compared with R's. See [TESTED.md](TESTED.md).

## Releasing

A release is a tag `stata-v<version>` (this one: `stata-v2.4.0-beta`). It starts `.github/workflows/release-stata.yml`, which builds the plugin for the
four platforms, tests each, and puts the folder that `net install` reads on the branch `stata-net` and on the GitHub release. See
[foreign_language_releases/stata.md](../foreign_language_releases/stata.md). Before the tag: `scripts/sync_version.py` writes the version, and the date in
`bartmachine.pkg` and `CHANGELOG.md` are set by hand.

## Citing

Kapelner, A., and J. Bleich. 2016. bartMachine: Machine learning with Bayesian additive regression trees. *Journal of Statistical Software* 70(4):
1-40. doi:[10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04).

## License

MIT, as the R package: [LICENSE](LICENSE).
