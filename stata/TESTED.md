# What was tested, and what was not

The package is native since 2026-12-22: a plugin with the engine, no Python. Everything below is about that version. (Before, the commands ran on the
Python package through Stata's Python integration; the same tests, with the same reference numbers, passed then.)

**Models of the logarithm of the response (2026-12-23).** `stata/tests` with the plugin of branch `log-response`, against the stand-in for Stata and in StataNow 19.5: `extended` has the
files, numbers and texts of `of_log` and `of_log_mixed`. The cross-validation of `of_log_cv.txt` (`k_fold_cv` and `bart_machine_cv`), the check of the residuals and the refusals ran against the stand-in only.

**Many ordinal models (2026-12-24).** `scripts/dev/run test-lang stata` (a copy of the tree of branch `integration-230`, the plugin against the stand-in for Stata, not in real Stata): **ok**, 407 passed, 0 failed. `stata/tests/test_ordinal.py` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==` but the means that the commands compute, to 1e-12. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

**The checks of models (2026-12-30).** `check_calibration`, `log_predictive_density`, `check_posterior_predictive`, `check_survival_predictions`, `check_causal_assumptions`,
`check_systematic_error_regions` and `check_extrapolation`, with the engine of 2.4.0. Against the stand-in, `test_model_checks.py` compares every number and text of `bindings/reference/diagnostics`
that Stata can reach, with `==` (not: soft splits, the probit method with another number of simulated vectors, and statistics that are functions), the refusals, loaded models, Break, and one thread with two. In StataNow 19.5 on Linux `model_checks`, `example`, `recipes` and `help`
passed, and the ten graphs were looked at. Not run on Windows or macOS.

## Run in real Stata

**The trees drawn to files** (`print_tree_illustrations`, 2026-12-23), `scripts/dev/run test-lang stata` (the plugin against the stand-in for Stata; all tests passed): `test_studies.py` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages. In StataNow 19.5 MP, a model of the automobile data with three trees and four draws wrote the four files, the first with the same bytes as in the other 12 languages.

StataNow 19.5 MP (single-user 4-core licence) on Linux (WSL2, kernel 6.6), in batch mode, with the engine of the 2.3.0 tree.
`python stata/tests/run_in_stata.py` installs the package with `net install` from a folder like the one users install from into a scratch folder (its own
`PLUS` and `PERSONAL`), with `set varabbrev off` (as SSC requires), and runs the do-files `tests/stata_*.do`, each in its own session. Python runs in
these sessions only for the tests, to compare numbers.

| test | what it does |
|---|---|
| `commands` | every command's main path on `auto`: fit, replay with R's summary, `e()`, every kind of `predict`, `bart_predict_for_test_data` (equal to the engine's), importance, interactions, pd, permtest, select, cv (best loss equal to the engine's), rmse, draws, the ten graphs exported to PNG, save, drop and use, an array of models, classification, three classes, missing values |
| `background` | the option `nowait` of every command that builds a model (19 fits: regression, two and three classes, heteroskedastic, ordinal, causal, BCF, survival, competing risks, recurrent, hurdle, counts, six cross-validations): `bart_machine_wait` posts the same `e()` and shows the same text as the command that waits, and the model file has the same bytes; `r()` of `bart_machine_progress`; stops, also too early; refusals (2026-12-31, engine of 2.4.0, Linux only) |
| `reference` | `bindings/reference/{regression,classification}`: the fit saves the bytes of `model.bart` and prints R's summary; `bart_machine_load` of `model.bart` and of the version 1 file predicts `predictions.csv` exactly; saving the loaded model gives its bytes again |
| `wrappers` | causal, survival, competing risks and hurdle models of `bindings/reference/wrappers`: the bytes of each `.bart`, and `predict` equal to its `_predictions.txt`; saved and used again |
| `diagnostics` | convergence diagnostics, the early stop of the permutation test, the linearity test, the nodes and the projection weights, equal to `bindings/reference/nodes` and R's `print()` |
| `model_checks` | the seven checks of models: numbers and printed text equal to `bindings/reference/diagnostics` for a regression, three classes, counts, survival and causal effects, out of fold and at new data; what `generate()` keeps; data in another order; a loaded model; and their ten graphs exported to PNG |
| `studies` | `bart_machine_cv` over the grid and by each search, `k_fold_cv`, `var_selection_by_permute_cv`, the shares of trees and the split probabilities, the scaled projection weights (to 1e-10), `node_prediction_training_data`, `dummify_data`, and the diagnostics and cross-validation of three classes, equal to `bindings/reference/studies` and `nodes`; the texts of `verbose` |
| `extended` | the models with more than trees and causal forests of `bindings/reference/extended`, recurrent events and the curves of `wrappers`, and `bart_machine_hazard_ratio` |
| `recipes` | the recipes of the Agent Skill (`skills/bartmachine/references/recipes_stata.md`) from start to end. On GitHub they run without Stata: `tests/recipes_run.py` interprets them and the ado files, with the plugin and the stand-in, but does not draw the graphs |
| `native` | what a plugin has to show: models outlive `clear all`, `discard` and `program drop _all`; value labels, strings, strLs and `.a` to `.z`; `if` and `in`; no variable is left behind; 1,200 new variables and a 200 x 200 matrix; the return codes of errors |
| `setup`, `setup_missing` | `bart_machine_build_info` with the plugin, and what the commands say without it (r(601)) |
| `help` | every `.sthlp` translated to text with `translate`, with no SMCL left that Stata did not understand |
| `example` | `bartmachine_example.do` from start to end |
| `vignette` | `bartmachine_vignette.do` from start to end, its numbers compared with R's by `vignette_run.py --compare-dump` |

All pass in Stata MP, last run on 2026-12-23, with the commands and options under R's names. The vignette runs to its end, and all 72 compared numbers equal R's. It
downloads a data set. `scripts/dev/run test-lang stata` runs all of them, on a machine with Stata. `check_assumption`, `bartmachine_summary` and `generate()` of `bart_machine_causal` are
compared with `bindings/reference/checks` without Stata (`test_checks.py`); in Stata the first two run in `example` and `recipes`.

Before the commands got these names (2026-12-22), the tests also passed in the editions SE and BE; they have not run there since. They also passed then (but for
`vignette`, not run so) with the ado files told that they run in Stata 14.1, in StataNow 19.5: what they do differently before
Stata 15 (no colors with opacity) and before Stata 16 (`set matsize` is raised for large results) worked there. That is not a run in Stata 14.

## Run in Stata for Windows

StataNow/MP 19.5 for Windows (revision of 9 December 2026, single-user 4-core licence), 2026-12-26, with the plugin that `release-stata.yml` built from 67c906a2 (run 51989456676; MinGW-w64,
GCC 16.2.0, with OpenMP). All 13 tests ran to their ends, and every session of Stata ended with exit code 0. They passed the same way with the plugin of 7af21220, which had no OpenMP.

There was no Python on that Windows, so this was not `run_in_stata.py`: the do-files `tests/stata_*.do` ran in batch mode (`/e do`), each in its own session, after `net install` into scratch
folders. Each `python:` line was replaced by one that saves the data, `r()`, `e()` and the files that the check reads, and the checks (`tests/stata_helpers.py`) then ran on these in WSL.

- `setup`, `setup_missing`, `help`, `reference`, `wrappers`, `diagnostics`, `commands`, `studies`, `extended`: 329 of 329 checks passed, as in the control, the same procedure in StataNow 19.5 on
  Linux. A number changed in its last bit was found.
- `native`, `example`, `recipes`, `vignette`: no line stopped with an error, and the logs are those of Linux but for paths, times, numbers of cores, progress dots and what the setup check says of the
  computer (the vignette: 1,655 lines). `vignette_run.py --compare-dump`, which compares the vignette's numbers with R's, was not run there.

## `run_in_stata.py` on Windows

The runner itself has not run in Windows yet: its part for Windows is written from Stata's manuals and tested without Stata (`tests/test_run_in_stata.py`). It runs in a
Python for Windows, not in WSL, because the tests call Python inside Stata, which must be a Windows one with the package `bartmachine`.

1. Install Stata 19 or StataNow 19 (any edition) in its default folder, start it once and enter the licence.
2. Install Python 3.11 to 3.14, 64-bit, from python.org. Stata does not take the one from the Microsoft Store.
3. In PowerShell, clone the repository to a drive of Windows (not a `\\wsl.localhost` folder):

   ```powershell
   git clone -b v2.3.0 https://github.com/kapelner/bartMachine "$HOME\bartMachine"
   ```

4. Get the plugin and the Python package, which GitHub Actions builds. With `gh` (in PowerShell or, with the same folders under `/mnt/c`, in WSL), from
   that folder; `gh run list -w release-stata.yml -b v2.3.0 -s success` and the same with `release-python.yml` list the runs:

   ```powershell
   cd "$HOME\bartMachine"
   gh run download RUN_OF_RELEASE_STATA -n stata-plugin-windows-x86_64 -D build/stata
   gh run download RUN_OF_RELEASE_PYTHON -n cibw-wheels-windows-x86_64 -D build/wheels
   py -3.13 -m pip install --only-binary :all: --find-links build/wheels bartmachine==2.3.0
   ```

   Without `gh`, download the two artifacts from the pages of the runs and unzip them into `build\stata` and `build\wheels`. The plugin has to be of the
   commit that is tested. The wheel may be older: the tests take only `regression_errors()` from it.
5. Run the tests:

   ```powershell
   py -3.13 stata\tests\run_in_stata.py --keep
   ```

   It finds Stata in `C:\Program Files\StataNow19` or `Stata19`; `--stata "D:\...\StataMP-64.exe"` names another. The last line says how many tests
   passed, and `scratch:` where the logs are. If a test never ends, look for a dialog of Stata; a click on its icon in the taskbar offers to stop it.

## Run without Stata

`python -m pytest stata/tests`: the compiled plugin against a stand-in for Stata, `tests/host.py`, which fills the table of functions that Stata gives a
plugin (`ST_plugin` of `stplugin.h`) and plays the part of `_bartmachine_run.ado`. So the plugin that is shipped is tested, but not Stata's side:
that is what the runs above are for. 378 tests on 2026-12-23, with those of the do-files above: the options and their errors, every command, the reference models exactly (every kind, with factors as
strings and as value labels, with 1 and 4 threads), every result of `bindings/reference/studies` (`test_studies.py`), the graph commands of every figure, the Break key (the flag that Stata raises ends a long fit with
return code 1), and static checks of the ado files, help files and package files.

## Not tested

- **Other Stata versions and platforms:** Stata 14 to 18 (the oldest claimed is 14.1, the first with version 3.0 of the plugin interface) and
  macOS; on Windows, Stata SE and BE. `.github/workflows/release-stata.yml` builds the plugins for Windows and macOS (Apple Silicon and Intel); all tests without Stata passed
  with them there before the commands got their present names, and have not run there since.
- **Stata 14 before its update of March 2016** changes [j,i] too when a plugin stores [i,j] of a symmetric matrix (`help whatsnew14`).
  `_bartmachine_run.ado` avoids it: it never lets the plugin fill a square matrix. The fix was run in StataNow 19.5 only, which does not have the bug.
- **macOS's Gatekeeper** with a plugin that `net install` wrote.
- **The Viewer:** the help files were rendered by `translate`, not shown in the Viewer of a desktop Stata.
- **Stata's limits:** `predict stub, draws` makes a variable per posterior draw (1,000 or 1,500 by default), which can exceed the 2,048 variables of
  Stata/BE; matrices of more than 800 rows (`r(permuted)` of `cov_importance_test`) are not returned.
- **The Break key pressed by a person** in Stata's window. The plugin polls Stata for it as the interface describes, about every 0.1 seconds.
- **`net install` over the network** from the branch `stata-net`, which the first release makes.

To report a run: the version, edition and operating system of Stata (`about`), the output of `bart_machine_build_info`, and what `bartmachine_example.do` (or
`python stata/tests/run_in_stata.py`, from a checkout) did, at https://github.com/kapelner/bartMachine/issues. A report that it works is as useful as one
that it fails.
