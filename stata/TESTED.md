# What was tested, and what was not

**Run in real Stata since 2026-12-19:** StataNow 19.5 MP (single-user 4-core licence) on Linux (WSL2, kernel 6.6), in batch mode, with Python
3.14.4 (a virtual environment with the package `bartmachine` of this tree, given to Stata with `python set exec` for the session) and the engine of
the 2.3.0 tree. `python stata/tests/run_in_stata.py` installs the package with `net install bartmachine, from(stata/)` into a scratch folder
(its own `PLUS` and `PERSONAL`), with `set varabbrev off` (as SSC requires), and runs the do-files `tests/stata_*.do`, each in its own session:

| test | what it does | result |
|---|---|---|
| `commands` | every command's main path on `auto`: fit, replay with R's summary, `e()`, every kind of `predict`, `bartmachine_errors` (equal to the engine's), importance, interactions, pd, permtest, select, cv (best loss equal to the engine's RMSE), rmse, draws, every graph exported with `graph export` to a PNG, save/drop/use, an array of models with `predict, average()`, classification (value labels in the summary, `probrule()`), three classes, missing values | passed |
| `reference` | `bindings/reference/{regression,classification}`: the fit (`threads(1)`) saves the bytes of `model.bart` and prints `summary_fit.txt` (and `summary_fit_prob_rule_0.7.txt`); `bartmachine_use` of `model.bart` and of `model_v1.bart` predicts `predictions.csv` exactly (mean, credible and prediction intervals), prints `summary_loaded.txt`, and saves the same bytes again | passed |
| `wrappers` | causal, survival, competing risks and hurdle models of `bindings/reference/wrappers`: the bytes of each `.bart`, and `predict` at the first 10 rows equal to its `_predictions.txt`; saved and used again | passed |
| `help` | every `.sthlp` translated to text with `translate`, with no SMCL left that Stata did not understand | passed (20 files) |
| `example` | `bartmachine_example.do` from start to end | passed |
| `setup` | `bartmachine, setup` with the Python of the package: six checks pass, `r(ok)` is 1, with `r(python)` and `r(bartmachine_version)` | passed |
| `setup_missing` | `bartmachine, setup` with the system Python (`/usr/bin/python3`, no `bartmachine`): `r(ok)` is 0, and the message names `"<that python>" -m pip install "bartmachine==2.3.*"`, a virtual environment and `python set exec` | passed |
| `vignette` | `bartmachine_vignette.do` from start to end, its numbers kept by `tests/vignette_hook.py` and compared with R's by `vignette_run.py --compare-dump` (the rules of `vignette_run.py`) | passed: 68 numbers and 4 summaries in 53 blocks equal R's |

`pytest stata/tests` runs them too (`tests/test_in_stata.py`, skipped where there is no Stata). The bugs that the first run showed, all fixed:
`bartmachine_vignette.do` imported its data as floats (Stata's default storage type; it now sets `set type double`, so the data and the models
are R's), and dropped `ph_karno` and used `ph_ecog` of `lung.csv`, which `import delimited` names `phkarno` and `phecog` (it drops the dot; the
stand-in of `vignette_run.py` now does the same). Every ado file, help file and the Python module worked in Stata as written: the `sfi` calls,
the local macros between ado programs and Python, `findfile` and the import of `bartmachine_stata.py` where `net install` put it, `ereturn` and
`return`, the graph commands (every option was accepted and the PNG files look like the plots of R), `predict` through `e(predict)`, and value
labels.

## What was run

**Round of 2026-12-18 (multiclass and the models built on the fits, engine of the 2.3.0 tree):** `python -m pytest stata/tests` with the Python
package rebuilt from the current tree: **151 tests passed**, none failed or skipped. New in `tests/test_wrappers.py` (10 tests): each of
`bartmachine_causal`, `bartmachine_survival`, `bartmachine_competing_risks` and `bartmachine_hurdle`, fitted from a dataset of the fake Stata with the data
and settings of `bindings/reference/wrappers`, saves the bytes of `<kind>.bart`, and `predict` at the first 10 observations gives the numbers of
`<kind>_predictions.txt` exactly (the CATE, the RMST, the median, the probability of a zero, and the lower ends of the intervals; observations out of
`if` get missing values); `e(estimates)` and `e(times)`; errors (event codes of the other command, `propensity()` with `nopropensity`, an option of
another command, a bad `overlaprule()`, the commands of the plain models refusing these models, the wrong number of new variables); save and use.
Each of the three multiclass methods, fitted by `bartmachine ..., classification method()` from the reference's data with the classes as value
labels of a numeric response (and `classorder()`/`referenceclass()` given as values), saves the bytes of `<method>.bart`, and `predict p1 p2 p3, pr`
gives every mean probability of `<method>_predictions.txt`; `bartmachine_use` loads it. The static checks of the ado and help files cover the four
new commands. Not checked: as before, nothing ran in Stata.

**The vignette, against R's outputs of the 2.3.0 tree** (`bindings/vignette/r_outputs.txt`, 177 blocks): `python stata/tests/vignette_run.py`
(1 thread) ran `bartmachine_vignette.do` without Stata, with the new section "Models built on the fits" (`bartmachine_causal` with its estimates and
R's tidy table, `bartmachine_survival` on `lung` with the survival curves at six grid times, the medians and the RMST to 365 with its interval,
`bartmachine_competing_risks` with its grid, `bartmachine_hurdle` with all seven of R's columns, and a causal model with missing values and
constraints naming the added columns), and compared **85 numbers: 84 equal R's, 1 differs**: a number of R's *text*, the prices of the partial
dependence on horsepower, which R's vignette still states as $9,570 and $11,320 while the model of this tree gives 9,394 and 11,577. Not compared,
as the package does not offer them: R's hazard ratio, the cumulative incidence of competing risks, the standard deviation of the RMST and the
interval of the median, and recurrent events (the text says so). Not compared either: R's example of saving a model (it fits the data of R's
subsection on Bayesian causal forests, which R draws), R's iris example of more than two classes, and R's subsections on the additions to the
sampler. The 10-fold cross-validation of Pima now restores the model of the default settings first, as R's `k_fold_cv` uses them (the winner of the
grid has 200 trees since 2.3.0).

The round before:

`python -m pytest stata/tests` on 2026-12-18: **125 tests passed**, none failed or skipped, in about 1 second (with the tests of `nuqgrid()` and `loss()` of `bartmachine_cv`, and of the vignette's do-file and help file).

| | |
|---|---|
| Machine | Linux 6.6 (WSL2), x86_64 |
| Python | 3.14.4 |
| numpy | 2.5.5 |
| pytest | 9.2.0 |
| Python package `bartmachine` | of the tree at the time |
| Engine (`bartmachine.engine_version()`) | 2.2.0 |
| Stata | none |

The tests run `bartmachine_stata.py`, the Python module that does all the work, against a stand-in for Stata's module `sfi`
(`tests/fake_sfi/sfi.py`): a dataset held as columns with Stata's missing values, value labels, local macros, scalars, matrices, and a toolkit
that records what it is asked to display. The stand-in was written from memory of Stata's documentation, as was the module. The tests prove that
the module is right if `sfi` behaves as the stand-in does. They cannot prove that it does.

What the tests cover:

- **The reference models** of `bindings/reference` (a regression, and a classification with missing values), fitted through the function that
  `bartmachine.ado` calls, from a dataset of the fake Stata, with `group` as a string variable and again as a numeric variable with value labels.
  The saved file has the bytes of `model.bart`; the variables that `predict` makes equal `predictions.csv` and `posterior_row1.csv`; the draws of
  sigma^2 and the split counts equal `sigsqs.csv` and `split_counts.csv`. Every comparison is `==`, with no tolerance. `model.bart` loaded with the
  function of `bartmachine_use` predicts the same and is saved to the same bytes. 1 and 4 threads give the same.
- **Every function** that an ado file calls, at least once, with small models (10 trees, 70 observations): fit (regression, classification,
  `positive()`, `usemissing`, `if`), predict (all six kinds), importance, interactions, partial dependence, selection, permutation test,
  cross-validation, RMSE by number of trees, save, use, draws, drop, and the ten kinds of graph.
- **Errors**: unknown and malformed options, a value that the engine refuses, a variable that is missing at predict time, missing values without
  `usemissing`, a model that was dropped, a file that is not a model.
- **Graphs**: every figure is translated to `twoway` commands, which are checked as text: every variable that a command names exists in the data
  that go with it, all columns have the same length, colors are valid, parentheses and quotes are balanced, there is one `twoway` per panel
  and a `graph combine` exactly when there are several. No graph was drawn.
- **Static checks of the files that could not be run**: every file of `bartmachine.pkg` exists and every ado, help, Python and do-file is listed;
  every ado file has its `*!` line and matching `program define` and `end`; every local macro that an ado file sets for Python is read by its
  Python function, and every macro that the function sets is used by the ado file; braces in the help files are balanced and only known SMCL
  directives are used; every option and stored result is documented; the do-file uses every command with options that exist.

## The vignette (`bartmachine_vignette.do`, `help bartmachine_vignette`)

**The vignette through the stand-in** (it ran in real Stata later: see the top). `python stata/tests/vignette_run.py` (2026-12-18, the Python, NumPy and engine above, SciPy 1.18.1, one
thread except the two fits of the reproducibility block, which use 4 and 1) reads the do-file and plays Stata's part:

- every command of the package in it runs through the function of `bartmachine_stata.py` that its ado file calls, with the local macros that the
  ado file sets, against the stand-in `sfi`; what the ado files display and return after the call (the header of a model, `r()`, `e()`) is done
  by the script as the ado files say;
- Stata's own commands of the do-file (`import delimited`, `egen rowmiss()`, `drop`, `ds`, `generate`, `replace`, `summarize`, `display`,
  `encode`, `regress`, `predict, residuals`, `estimates store/restore`, `preserve/restore`, `matrix`, `list`, `count`, `tabulate`, `label values`,
  `tempfile`, `foreach`, `swilk`, `ttest`) are computed by the script in Python, for the forms the do-file uses only; `swilk` and `ttest` with SciPy,
  which follows R's `shapiro.test` (Stata's `swilk` may differ from it in the last digits). The `python:` block that downloads `Pima.te` ran as
  written. The graphs were computed (their `twoway` commands made) but not drawn.

It then writes the outputs into `bartmachine_vignette.sthlp` (from `tests/vignette_help.smcl`), copies `bindings/vignette/theory.md` to
`bartmachine_vignette_theory.md`, and compares every number the vignette shows with `bindings/vignette/r_outputs.txt` by the rules (SPEC) of
`python/docs/check_vignette.py`: **all 74 compared entries (numbers, vectors and lists of names) equal R's** to R's printed digits, among them the cross-validated choices and
errors of `bartMachineCV` (with `nuqgrid()`), every permutation p-value, the variable selection, the intervals, the confusion matrices, the Brier
score and the log loss. One number of R's is left out, with its reason: the least-squares estimate of sigma^2 of the model with missing values
(R's engine replaces a missing value by the mean of its column; `regress` leaves the observation out). Left out of the vignette, as not in the
package: R's convergence diagnostics beyond sigma^2 (number of leaves, f(x), Geweke), `var_selection_by_permute_cv`, `bartMachineArr`, the weights
of the sparse prior, `stop_alpha`, the searches of `bartMachineCV`. Block 681 (`rmse_by_num_trees`) runs the package's defaults, not R's 200
replicates up to 5,000 trees, and no number of it is compared. The run takes about 10 minutes on one thread.

So the vignette shows that the Python layer gives R's numbers for these commands and options. Whether Stata parses the do-file, and what its own
commands print, is as unverified as everything below.

## Final R outputs of 2.3.0, the engine's reductions and errors, and arrays of models (2026-12-18)

- `python -m pytest stata/tests` after the engine's reductions and errors (`e(sigsq_mean)`, `bartmachine_errors`, the losses of
  `bartmachine_cv`), `predict, average()` and `array(#)` were added: **165 tests passed**. Among them: `array(3)` of the reference fit and
  `predict, average()` give `bindings/reference/{regression,classification}/array_predictions.csv` exactly.
- **The vignette** against the final `bindings/vignette/r_outputs.txt` of 2.3.0 (97 blocks): `python stata/tests/vignette_run.py` ran the do-file
  without Stata, wrote `bartmachine_vignette.sthlp` again and compared **89 numbers in 53 blocks: every number equals R's**, with R's "Averaging
  Several Models" (`array(10)` and `predict, average()`, line 2285) and the saved model of "Model persistence" (lines 2319 and 2396) new. Not
  compared: the hazard ratio of competing risks (3050) and recurrent events (3109), which the package lacks, and "Interoperability with Other
  Languages" (3373), whose rows R writes with `write.csv` (15 significant digits), which `export delimited` does not reproduce.

## R's summary() through the engine's bart_summary (2026-12-19)

- The output of `bartmachine` (a fit, its replay `bartmachine [, probrule(#)]` and `bartmachine_use`) ends with R's `summary()` from the engine:
  `python -m pytest stata/tests`: **167 tests passed**; `test_reference.py::test_the_summary_is_rs`: the reference fit (`threads(1)`; probrule 0.5
  and 0.7) and `model.bart` loaded print `bindings/reference/*/summary_*.txt`, the build time masked.
- The vignette shows R's summaries by `bartmachine` (replay) and the output of the fits: `python stata/tests/vignette_run.py`: the whole text of
  blocks 599, 1562, 2544 and 2609 equals R's, and **every number equals R's** (68 numbers and 4 summaries in 53 blocks). A fit whose chains followed
  its threads is refitted (cross-validation, importance, ...) with as many chains as it has.

## Option names of R's 2.1.0 scheme (2026-12-19)

`predict ..., class probrule(#)` (was `threshold(#)`) and `bartmachine_rmse, treecounts(numlist)` with `r(treecounts)` (was `sizes()`,
`r(sizes)`); `level(#)` stays. The Python layer now calls the Python package with its new names (`conf_level`, `prob_rule`, `tree_counts`). With
`BARTMACHINE_PYTHON` set to a fresh venv holding the current `bartmachine` (built from `python/`, engine re-vendored):

- `python -m pytest stata/tests` (real StataNow 19.5 MP included): **178 passed**.
- `python stata/tests/vignette_run.py` (`BARTMACHINE_THREADS=4`): **every number that the vignette shows equals R's**; the help file rewritten.

## What was not run, and is therefore unverified

The run in Stata above covers the `sfi` calls, Python inside Stata, the syntax of every ado file, the graph commands and the help files as
`translate` renders them. Still unverified:

- **Other Stata versions and platforms:** Stata 16 to 18 (the oldest claimed is 16), Stata/BE and SE, Windows and macOS. The Python of those
  installations loading the compiled engine (OpenMP) was not tried.
- **The Break key during a fit.** If Stata delivers it to Python as `KeyboardInterrupt`, the commands exit with code 1 (tested by raising it in
  the stand-in); batch mode cannot press it.
- **The Viewer:** the help files were rendered by `translate`, not shown in the Viewer of a desktop Stata; the dots of the progress were seen only
  in a batch log.
- **Stata's limits:** `predict stub, draws` makes one variable per posterior draw (1000 by default), which exceeds the 2,048 variables of Stata/BE
  together with larger datasets; matrices of more than 800 rows (`r(permuted)` of `bartmachine_permtest`) are not returned.
- `net install` from `raw.githubusercontent.com`, and SSC's name checks (`which bartmachine.class`, `ssc type bartmachine.ado`), which need the
  network.

## When someone runs it

Please open an issue at https://github.com/kapelner/bartMachine/issues with the Stata version and edition, the operating system, the output of
`python query`, and what `bartmachine_example.do` (or `python stata/tests/run_in_stata.py`, from a checkout) did. A report that it works is as useful as one that it fails: this file is then updated, and
the package can leave beta.
