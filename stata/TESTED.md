# What was tested, and what was not

The package is native since 2026-12-22: a plugin with the engine, no Python. Everything below is about that version. (Before, the commands ran on the
Python package through Stata's Python integration; the same tests, with the same reference numbers, passed then.)

## Run in real Stata

StataNow 19.5 MP (single-user 4-core licence) on Linux (WSL2, kernel 6.6), in batch mode, with the engine of the 2.3.0 tree.
`python stata/tests/run_in_stata.py` installs the package with `net install` from a folder like the one users install from into a scratch folder (its own
`PLUS` and `PERSONAL`), with `set varabbrev off` (as SSC requires), and runs the do-files `tests/stata_*.do`, each in its own session. Python runs in
these sessions only for the tests, to compare numbers.

| test | what it does |
|---|---|
| `commands` | every command's main path on `auto`: fit, replay with R's summary, `e()`, every kind of `predict`, `bart_predict_for_test_data` (equal to the engine's), importance, interactions, pd, permtest, select, cv (best loss equal to the engine's), rmse, draws, the ten graphs exported to PNG, save, drop and use, an array of models, classification, three classes, missing values |
| `reference` | `bindings/reference/{regression,classification}`: the fit saves the bytes of `model.bart` and prints R's summary; `bart_machine_load` of `model.bart` and of the version 1 file predicts `predictions.csv` exactly; saving the loaded model gives its bytes again |
| `wrappers` | causal, survival, competing risks and hurdle models of `bindings/reference/wrappers`: the bytes of each `.bart`, and `predict` equal to its `_predictions.txt`; saved and used again |
| `diagnostics` | convergence diagnostics, the early stop of the permutation test, the linearity test, the nodes and the projection weights, equal to `bindings/reference/nodes` and R's `print()` |
| `studies` | `bart_machine_cv` over the grid and by each search, `k_fold_cv`, `var_selection_by_permute_cv`, the shares of trees and the split probabilities, the scaled projection weights (to 1e-10), `node_prediction_training_data`, `dummify_data`, and the diagnostics and cross-validation of three classes, equal to `bindings/reference/studies` and `nodes`; the texts of `verbose` |
| `extended` | the models with more than trees and causal forests of `bindings/reference/extended`, recurrent events and the curves of `wrappers`, and `bart_machine_hazard_ratio` |
| `recipes` | the recipes of the Agent Skill (`skills/bartmachine/references/recipes_stata.md`) from start to end |
| `native` | what a plugin has to show: models outlive `clear all`, `discard` and `program drop _all`; value labels, strings, strLs and `.a` to `.z`; `if` and `in`; no variable is left behind; 1,200 new variables and a 200 x 200 matrix; the return codes of errors |
| `setup`, `setup_missing` | `bart_machine_build_info` with the plugin, and what the commands say without it (r(601)) |
| `help` | every `.sthlp` translated to text with `translate`, with no SMCL left that Stata did not understand |
| `example` | `bartmachine_example.do` from start to end |
| `vignette` | `bartmachine_vignette.do` from start to end, its numbers compared with R's by `vignette_run.py --compare-dump` |

All pass, last run on 2026-12-22. The vignette runs to its end, and all 72 of its compared numbers equal R's (`bindings/vignette/r_outputs.txt`). It downloads a data
set. `scripts/dev/run test-lang stata` runs all of them, on a machine with Stata. `check_assumption`, `bartmachine_summary` and `generate()` of `bart_machine_causal` are
compared with `bindings/reference/checks` without Stata (`test_checks.py`); in Stata the first two run in `example` and `recipes`.

## Run without Stata

`python -m pytest stata/tests`: the compiled plugin against a stand-in for Stata, `tests/host.py`, which fills the table of functions that Stata gives a
plugin (`ST_plugin` of `stplugin.h`) and plays the part of `_bartmachine_run.ado`. So the plugin that is shipped is tested, but not Stata's side:
that is what the runs above are for. 255 tests, with those of the do-files above: the options and their errors, every command, the reference models exactly (every kind, with factors as
strings and as value labels, with 1 and 4 threads), every result of `bindings/reference/studies` (`test_studies.py`), the graph commands of every figure, the Break key (the flag that Stata raises ends a long fit with
return code 1), and static checks of the ado files, help files and package files.

## Not tested

- **Other Stata versions and platforms:** Stata 14 to 18 (the oldest claimed is 14.1, the first with version 3.0 of the plugin interface), Stata/BE and
  SE, Windows and macOS. `.github/workflows/release-stata.yml` builds the plugins for Windows and macOS and runs the tests without Stata there; it
  has not run yet. Colors with opacity are left out before Stata 15, and `set matsize` is raised for large results before Stata 16: both are untried.
- **macOS's Gatekeeper** with a plugin that `net install` wrote.
- **The Viewer:** the help files were rendered by `translate`, not shown in the Viewer of a desktop Stata.
- **Stata's limits:** `predict stub, draws` makes a variable per posterior draw (1,000 or 1,500 by default), which can exceed the 2,048 variables of
  Stata/BE; matrices of more than 800 rows (`r(permuted)` of `cov_importance_test`) are not returned.
- **The Break key pressed by a person** in Stata's window. The plugin polls Stata for it as the interface describes, about every 0.1 seconds.
- **`net install` over the network** from the branch `stata-net`, which the first release makes.

To report a run: the version, edition and operating system of Stata (`about`), the output of `bart_machine_build_info`, and what `bartmachine_example.do` (or
`python stata/tests/run_in_stata.py`, from a checkout) did, at https://github.com/kapelner/bartMachine/issues. A report that it works is as useful as one
that it fails.
