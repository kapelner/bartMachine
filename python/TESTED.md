# What was tested

Nothing here is called tested that was not run. Last run: 2026-12-30.

## Run

**The checks of fitted models (2026-12-30).** `scripts/dev/run test-lang python` (a copy of the tree of branch `diagnostics-python`, CPython 3.14, g++ 15 with OpenMP): **ok**, 573 passed, 5 skipped, and the program of `recipes_python.md` ran to its end.
`python/tests/test_model_checks.py` compares every number, text and region of the seven checks with `bindings/reference/diagnostics` (what R gives) with `==`: for each check a model of every kind
that it takes, out of fold and with new data, folds given, leave-one-out, the printed texts also with 5 digits. Also functions of the user as statistics, loaded models, labels, the refusals in R's
words, a progress function that stops and one that raises, one thread against more, the defaults against the engine's, copies and pickles. The 11 figures were drawn with matplotlib and looked at
beside those of the engine. `mypy` 2.5.0 in strict mode: the 9 errors that it had before the change (3 of them for matplotlib, not installed there), none new. `docs/guide.ipynb` was run again: all
cells without error. `sphinx-build`: the API pages were built; its 5 warnings are of the inventories of other projects, which could not be reached, and of `vignette.src.md`, which is in no table of contents.

**Many ordinal models (2026-12-24).** `scripts/dev/run test-lang python` (a copy of the tree of branch `integration-230`, CPython 3.14, g++ 15 with OpenMP): **ok**, 433 passed, 5 skipped, and the program of `skills/bartmachine/references/recipes_python.md` ran to its end. `python/tests/test_ordinal.py` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==`. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

**The trees drawn to files** (`print_tree_illustrations`, 2026-12-23), `scripts/dev/run test-lang python` (all tests passed): `test_plots.py` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

On Linux x86-64 (Ubuntu 26.04 under WSL2), CPython 3.14.4, NumPy 2.5.5, pandas 3.1.2, scikit-learn 1.10.0, matplotlib 3.11.2, pybind11 3.1.0,
scikit-build-core 1.2.0, g++ 15 with OpenMP, engine 2.2.0:

- `pip install ./python`, then `pytest python/tests` (pytest 9.2.0, with `-W error::UserWarning`): **252 passed, 4 skipped**.
  The 4 skipped are scikit-learn's own checks of array-API input, which skip themselves unless `SCIPY_ARRAY_API` is set.
  - `test_reference.py`: both reference models of `bindings/reference` fitted with 1 and with 4 threads and compared exactly (`==` on the floats:
    predictions, credible and prediction intervals, the posterior draws of the first row, the draws of sigma^2, the split counts); the bytes of the fit
    equal `model.bart`, also from a pandas DataFrame with a categorical in another order of categories and a nullable float column; `model.bart` loaded
    predicts the same and serializes to the same bytes.
  - `test_model.py`: every function once; that every option changes the model and that giving the defaults does not; missing values and unseen levels
    in new data; the kinds of columns (booleans, unsigned integers, masked arrays, pandas object, category, string and nullable columns); classes; pickle
    and copy; cross-validation, the permutation test, variable selection; errors (a bad option, wrong columns, missing values without
    `use_missing_data`, a damaged file); a progress function that reports, stops and raises; Ctrl+C (`SIGINT`) during a fit and during predictions; a
    model used by 8 threads at once; that importing the package imports neither pandas nor scikit-learn.
  - `test_plots.py`: every figure described, rendered by the engine and drawn by matplotlib (Agg); a decoded PNG file equals the pixels; the numbers
    behind the plots.
  - `test_sklearn.py`: scikit-learn's `parametrize_with_checks` for `BartRegressor` and `BartClassifier`, each also with `use_missing_data=True`
    (214 checks, of which the 4 above skip themselves); the estimators give the reference models' bytes and predictions; pipelines, `GridSearchCV`, `cross_val_score`; `n_jobs` does not
    change the model.
- `mypy` 2.5.0 in strict mode on `src/bartmachine`: no issues.
- `python -m build --sdist` and `twine check`: passed. The source distribution was then installed into an empty folder, which compiles it from the
  engine copy inside it, and the first prediction of the reference regression came out exactly from that install.
- `jupyter nbconvert --execute` on `docs/guide.ipynb`: all cells ran without error; the outputs in the file are from that run.
- `sphinx-build -W` (Sphinx 9.2.0, furo, myst-nb): built without warnings.
- **The vignette** (`docs/vignette.ipynb`, the counterpart of R's vignette): `python docs/check_vignette.py` on 2026-12-18 made the notebook
  (`docs/make_vignette.py`, which copies the theory from `bindings/vignette/theory.md`), ran it in place with `jupyter nbconvert --execute` on 1 thread
  (about 10 minutes; no block takes long enough to be stored instead of run), and compared its 75 numbers with `bindings/vignette/r_outputs.txt` (R's
  vignette run with the engine of this tree), to R's printed digits: **every number equals R's** (in-sample statistics and tests of the summaries,
  cross-validation and the chosen hyperparameters, intervals and coverages, convergence statistics of sigma^2, importance, the permutation p values,
  variable selection, the RMSEs of every section, the saved and loaded model, the classification tables, Brier score and log loss). Three of them are
  compared with R's text, as R's code does not print them: the prices of the partial dependence (to tens of dollars) and the nine new features with
  missing data. The vignette uses SciPy 1.18.1 for the Shapiro-Wilk and t tests and pandas 3.1.2, matplotlib 3.11.2. `sphinx-build -W` with the vignette
  (with `myst_enable_extensions = ["dollarmath", "amsmath"]`) built without warnings and renders its math. Not in the vignette, as the package lacks
  them: R's convergence diagnostics beyond sigma^2, `var_selection_by_permute_cv`, `bartMachineArr`, the split probabilities of the sparse prior, the
  searches of `bartMachineCV` other than a grid, `stop_alpha`. R's figure of the RMSE by number of trees (200 replicates up to 5,000 trees, an hour in
  R) is replaced by the package's defaults; no number of it is compared.
- `k_fold_cv` with a list of points (new, tested in `tests/test_model.py::test_cross_validation`): the whole of `pytest python/tests` again,
  **252 passed, 4 skipped**, and `mypy --strict`: no issues. This run and the vignette's used the earlier install with the changed `_model.py` copied
  into it (the compiled part did not change); `pip install ./python` was not repeated.

The tests ran with 1 thread for most fits (the machine was shared; `BARTMACHINE_THREADS`), and with 4 threads where 1 and 4 are compared.

## Multiclass, the models built on the fits, and version 2 of the model file (engine of the 2.3.0 tree)

On 2026-12-18, the same machine and versions, the engine re-vendored from the current tree (`python3 bindings/vendor.py python/engine`, with
`bart_model_file.*`, `bart_multiclass*` and `cpp/bart_wrapper_models.*`) and the package rebuilt with
`uv pip install --no-build-isolation --no-deps --reinstall ./python` (one build thread), against the reference files regenerated with the
defaults of engine 2.3.0 (`sparse` on, `sample_k` -1):

- `pytest python/tests` (with `-W error::UserWarning`): **291 passed, 4 skipped** (the same 4 as above).
  - `test_wrappers.py` (25 tests): each of the five kinds of `bindings/reference/wrappers` fitted with `data.csv`, `event_times.csv` and
    `options.txt` gives the bytes of `<kind>.bart` (by `to_bytes` and by `bart_machine_save`), with 1, 2 and 4 threads; each file loaded with `bartmachine.bart_machine_load`
    gives every number of `<kind>_predictions.txt` with `==` (no tolerance; `inf` parsed), the names in the file's order; predictions with 1 and 4
    threads are equal; roles, numbers of trees and draws, columns, features, `summary()`, `fit_results()`, `estimates`, pickle; `bart_machine_load` returns
    the class of each kind and a `BartMachine` for a regression; refusals (a file of another kind given to a class, the engine refusing a call on
    the wrong kind, a missing value without `use_missing_data` in a fit and in a prediction, an unknown option, `factor_orders`, a `conf_level` beyond
    1, a bad `overlap_rule`, event codes for the other one of survival and competing risks, `added_weights` without `cov_prior_vec`, a response of
    the wrong length, propensity scores to a model that estimated its own, a missing column); wrapper options that change the model and the
    default given equal to it left out; progress reported and a fit stopped by it; `model_v1.bart` and `model.bart` of both plain references read
    back to the same bytes, and `to_bytes(version=1)` / `save(..., version=1)` give the bytes of `model_v1.bart`.
  - `test_multiclass.py` (14 tests): each of the three methods of `bindings/reference/multiclass` fitted with 1 and 4 threads gives the bytes of
    `<method>.bart` and the numbers of its `fit.` lines (in-sample probabilities, counts, misclassified, Brier score, log loss); loaded, the
    probabilities, their draws and their intervals at the first 10 rows equal the file's, with 1 and 4 threads; the classes come from the file;
    `bart_machine` with three classes gives the bytes of `probit_independent.bart`, and numbers with `classification=True` make a multiclass model;
    class order, reference class, covariances, `predict_class`, `errors`, pickle; refusals; progress and stopping.
  - `test_reference.py`: also loads `model_v1.bart` of both references and compares every prediction exactly, as for `model.bart` (now version 2).
  - Earlier the same day, before the references were regenerated, the fits differed from the files, which the C interface had made with the old
    defaults; a scratch run giving those defaults explicitly reproduced all ten reference files. That was reported and fixed in the shared layer.
- `mypy` in strict mode: no issues.
- The guide: `jupyter nbconvert --execute --inplace docs/guide.ipynb` ran every cell without error after the last rebuild, the new sections
  included (version 1 and 2 of the file; more than two classes; causal effects, survival, competing risks, recurrent events, hurdle, saving and
  loading one); the outputs in the file are from that run. `sphinx-build -W` built without warnings, with the API pages of the new functions and
  classes.
- **The vignette** against R's outputs of the 2.3.0 tree (`bindings/vignette/r_outputs.txt`, 177 blocks): `python docs/check_vignette.py` made the
  notebook (now with R's section "Models built on the fits": causal effects and the tidy table, survival on `lung` with curves, medians, RMST to 365
  and the hazard ratio, competing risks, recurrent events, the hurdle model, and prior weights with constraints naming the added columns and missing
  values), ran it on 1 thread and compared **90 numbers: 89 equal R's, 1 differs**. The one is a number of R's *text*, not of its outputs: the
  prices of the partial dependence on horsepower, which R's vignette still states as $9,570 and $11,320 while the model of this tree gives 9,394
  and 11,577 (R's prose was not regenerated). Not compared, and said so in the text: R's example of saving a model (it fits the data of R's
  subsection on Bayesian causal forests, which R draws and the repository does not hold), R's iris example of more than two classes (a sample
  that R draws), and R's subsections on the additions to the sampler, which the bindings do not wrap yet. The guide's generator is now
  `docs/make_guide_notebook.py` (it was a script outside the repository).
- Not repeated in this round: the source distribution and `twine check`.

## Final R outputs of 2.3.0, the engine's reductions and errors, and arrays of models (2026-12-18)

- Suites after the engine's reductions (`bart_reduce`), errors (`bart_regression_errors`, `bart_classification_errors`), `predict_bart_machine_arr` and
  `bart_machine_arr` (`bart_replicates`) were added: `pytest python/tests` (with `-W error::UserWarning`): **297 passed, 4 skipped**; `mypy --strict`: no
  issues. Among them: `bart_machine_arr` of the reference fit with 2 more models, averaged by `predict_bart_machine_arr`, equals
  `bindings/reference/{regression,classification}/array_predictions.csv` (R's `predict_bartMachineArr`) exactly.
- **The vignette** against the final `bindings/vignette/r_outputs.txt` of 2.3.0 (97 blocks, lines 505-3621): `python docs/check_vignette.py` made and ran
  the notebook and compared **95 numbers in 56 blocks: every number equals R's**. New since the last run: R's "Averaging Several Models" (`bart_machine_arr`
  and `predict_bart_machine_arr`, line 2285), the saved model of "Model persistence" (its four predictions, line 2319; the size of the file and that the
  loaded model predicts as the fitted one, line 2396) and "Interoperability with Other Languages" (the four rows read back from a CSV file written
  with 15 significant digits, as R's `write.csv`, line 3373); the prices of the partial dependence on horsepower now equal R's text ($9,390 and
  $11,580). `docs/guide.ipynb` was made again and ran in place. `sphinx-build` built the documentation; with `-W` it stops only because the sandbox
  cannot reach the intersphinx inventories.

## R's summary() through the engine's bart_summary (2026-12-19)

- `BartMachine.summary(labels=None, prob_rule_class=0.5)`, `print(model)` (`__str__`; `repr` stays one line): `pytest python/tests` (with
  `-W error::UserWarning`): **299 passed, 4 skipped**; `mypy --strict`: no issues. `test_reference.py::test_the_summary_is_rs`: the summary of the
  reference fit (1 thread; classification with labels "1" and "0", and with `prob_rule_class=0.7`) and of `model.bart` loaded equal
  `bindings/reference/*/summary_*.txt` (R's `print`), the build time masked.
- The vignette prints R's summaries with `model.summary()` (no hand-built text any more): `python docs/check_vignette.py` compared the whole text of
  the 4 blocks (599, 1562, 2544, 2609; the fits with 4 threads, chains following them, as R's) with R's, the build time masked, and **every number
  and text equals R's** (73 numbers and 4 summaries in 56 blocks). `docs/guide.ipynb` shows `print(model)`.

## Argument names of R's 2.1.0 scheme (2026-12-19)

After the renames (`conf_level`, `num_draws_per_row`, `num_replicates` in `var_selection_by_permute`, `tree_counts`, `prob_rule_class` in `predict_class`), the
engine re-vendored (the C struct field is now `conf_level`) and the package installed into a fresh venv:

- `pytest python/tests` (with `-W error::UserWarning`): **299 passed, 4 skipped** (the same 4 as above), the reference tests included.
- `python docs/check_vignette.py` (`BARTMACHINE_THREADS=4`): **every number equals R's**; `docs/guide.ipynb` made again and run in place without
  error. (The checker also ran Sphinx, whose intersphinx inventories could not be fetched in the sandbox.)

## Convergence diagnostics, the linearity test, the early stop and the nodes (2026-12-22)

The engine re-vendored with the functions added to the C++ interface, the package installed into a fresh venv:

- `pytest python/tests` (with `-W error::UserWarning`): **318 passed, 5 skipped** (the 4 above, and the early stop of `test_diagnostics.py`
  for classification, whose reference has none). `test_diagnostics.py` fits the reference models of `bindings/reference` and compares with `==`
  (NaN equal to NaN): `bart_machine_convergence_diagnostics` of the fit, of `model.bart` loaded, of 5 given rows with other thresholds and of a fit with 3
  thinned chains from dispersed starts against `convergence_*_values.txt`, and its text against `convergence_*.txt`; `ols_residuals`,
  `dummify_data`, `get_projection_weights` (1 and 3 threads), `node_prediction_training_data_indices` (summed over the training rows, and samples 1 and 2), `extract_raw_node_data` of
  samples 1 and 40 against `nodes/regression.txt` and `nodes/classification.txt`, also of the loaded model; `leaves` agrees with `node_prediction_training_data_indices`;
  `cov_importance_test(..., stop_alpha=0.2)` of x2 (1 and 3 threads) and `linearity_test` of `nodes/linearity.txt` (1 and 4 threads); refusals.
- `docs/guide.ipynb` made again and run in place, with the new cells (the diagnostics' text, the node table and projection weights, the
  linearity test with an early stop).

## Messages, cross-validation, the searches, tree counts and split probabilities (2026-12-22)

CPython 3.14.4, NumPy 2.5.5, g++ 15.2.0, on Linux x86-64 (WSL2), by `scripts/dev/run test-lang python`:

- `pytest python/tests`: **353 passed, 5 skipped** (the 5 above). The new `test_studies.py` compares every result of `bindings/reference/studies` with
  `==`, but the scaled projection weights to a relative 1e-10, and the texts line for line: `k_fold_cv` (1 and 3 threads, and without `num_chains`), `bart_machine_cv` over
  the grid, with more settings, and by the random, halving and Bayesian search, `var_selection_by_permute_cv`, `get_var_counts_over_chain` and `get_var_props_over_chain` by trees,
  `split_probabilities`, `split_concentrations`, `get_projection_weights(regression_kludge=True)`, the diagnostics of the three multiclass methods, and `bart_machine_cv` of
  three classes. Also: `verbose` on and off, that a warning points to the caller, refusals, and stopping `bart_machine_cv` and `var_selection_by_permute_cv` by the progress function.
- The recipes of the Agent Skill (`skills/bartmachine/references/recipes_python.md`), as one program.
- `mypy` 2.5.0 in strict mode on `src/bartmachine`: no issues.
- `sphinx-build` of a copy of `docs` (without running the notebooks): the new functions are in the reference; the only warnings are that
  `vignette.src.md` is in no table of contents and that the inventories of other projects could not be fetched in the sandbox.
- Not run again: `docs/guide.ipynb` and the vignette.

## R's names, the checks of the noise and the multiclass functions (2026-12-23)

CPython 3.14.4, g++ 15.2.0, on Linux x86-64 (WSL2), by `scripts/dev/run test-lang python`, after the functions and arguments took R's names:

- `pytest python/tests`: **399 passed, 5 skipped** (the 5 above). New: `bart_predict_for_test_data` (the reference's predictions, and the errors that the engine gives of
  them), `bart_machine_get_sd_posterior`, `pd_plot` with and without its figure and without matplotlib; partial dependence, importance and the permutation test of three
  or more classes, and the checks of the noise, against `bindings/reference/checks`; the plot of `check_assumption_homoskedasticity` shows the residuals that were
  tested, in sample and out of fold; the old names are gone.
- The recipes of the Agent Skill (`skills/bartmachine/references/recipes_python.md`), as one program; `mypy` in strict mode on `src/bartmachine`: no issues.
- `docs/guide.ipynb` made again and run in place without error.
- Not run again: the vignette, whose source still has the names of before, and `sphinx-build`.

## Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang python`: 413 passed, 5 skipped, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

## Not run

- macOS and Windows; CPython 3.11 to 3.13; free-threaded builds; clang and MSVC; a build without OpenMP.
- Wheels: none was built with cibuildwheel, so the `[tool.cibuildwheel]` settings of `pyproject.toml` are untried, and so is bundling an OpenMP library
  on macOS.
- pandas 2 and NumPy 1.26, the oldest versions that the metadata allows.
- polars and other data frames: not supported directly (a dict of columns is), and not tested.
- Uploading to PyPI or TestPyPI: nothing was published.

A model that is closed: Python frees models with the garbage collector, and the package has no `close`, so there is no such test.
