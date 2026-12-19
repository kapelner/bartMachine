# What was tested, and what was not

**No ado file, no help file and no do-file of this package was ever run in Stata.** There was no Stata on the machine on which the package was
written, and the maintainer has no licence. The package is therefore a beta. What follows says what was run instead, and lists what a first
session in a real Stata has to confirm.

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
| Python package `bartmachine` | 0.1.0 |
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

**The vignette was not run in Stata either.** `python stata/tests/vignette_run.py` (2026-12-18, the Python, NumPy and engine above, SciPy 1.18.1, one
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

## What was not run, and is therefore unverified

Everything below was written from Stata's documentation as remembered. Each item is a place where the first run in Stata may fail.

**The `sfi` calls**

- Whether `Data.get(var=<one variable>, selectvar=..., missingval=...)` returns a flat list or a list with one list per observation. The module
  accepts both, and a test runs both.
- Whether `missingval=float("nan")` is honored. If it is not, Stata's missing values arrive as doubles of at least 8.988e307, which the module
  also treats as missing (tested with the stand-in).
- That `selectvar` takes the name of the temporary variable of `marksample`, in `Data.get` and in `Data.store`; that `Data.store(var, None,
  values, selectvar)` fills exactly the selected observations in order; that a string variable comes back as `str` with `""` for missing.
- `Data.addVarDouble`, `Data.getVarCount`, `Data.getVarName`, `Data.getObsTotal`, and `Data.setObsTotal` on an empty dataset (for the graphs).
- `Missing.getValue()` as the value to store for a missing number (the module never stores NaN).
- `ValueLabel.getVarValueLabel(var)` returning `""` without a label, and `ValueLabel.getValueLabels(name)` returning a dict from value to text.
- `Matrix.create`, `Matrix.store`, `Matrix.setRowNames`, `Matrix.setColNames`; that a matrix made in Python under a name from `tempname` can be
  given to `ereturn matrix` and `return matrix`; which names Stata accepts for rows and columns (the module replaces everything but letters,
  digits and `_`).
- That `Macro.getLocal` and `Macro.setLocal`, called from a function of an imported module, read and set the local macros of the ado program
  that ran `python:`. The whole design rests on this.
- `SFIToolkit.displayln`, `display`, `errprintln`, `pollnow`; whether the dots of the progress appear while the fit runs.

**Python inside Stata**

- That `findfile bartmachine_stata.py` finds the module where `net install` put it, that the `F` line of `bartmachine.pkg` installs a `.py`
  file there, and that putting its folder on `sys.path` and `import bartmachine_stata` then work, from one-line `python:` statements in an
  ado file.
- That an exception or a failing import in a `python:` line stops the ado file. If it does not, the ado file still exits with code 198, because
  `bm_rc` is set to 198 before each call.
- **The Break key during a fit.** If Stata delivers it to Python as `KeyboardInterrupt`, the commands exit with code 1 (tested by raising it).
  Whether Stata does so was not checked; a long fit may not be interruptible.
- That relative file names of `bartmachine_save`, `bartmachine_use` and `bartmachine_draws` are relative to Stata's working directory (Python's
  working directory is assumed to be the same).
- The Python package needs Python 3.11 or later; whether the Python of a given Stata installation loads its compiled engine (OpenMP) was not
  tried on any platform.

**The ado files**

- Their syntax as a whole. In particular: `syntax anything(name= id=) [if] [in] [, *]`; `marksample touse, novarlist` after it; `replay()`;
  `ereturn post, esample() obs()` without a coefficient vector; `ereturn clear` followed by `ereturn scalar` in `bartmachine_use`; that `predict`
  passes two new variables and its options to the program of `e(predict)` unchanged; `matrix list <tempname>, noheader format()`.
- The parsing of the predictors in `bartmachine.ado` (`gettoken`, `unab`, `confirm string variable`).
- In `bartmachine_graph`: `preserve`, `drop _all`, Python filling the dataset, running each command from a local macro (`` `bm_cmd1' ``, ...),
  `restore`.

**The graph commands**

- The spelling and placement of every option: `msymbol(O)`, `msymbol(Oh)`, `msymbol(X)`, `msymbol(+)`; colors as `"R G B"` and opacity as
  `"R G B%50"`; `msize()` and `lwidth()` keywords; `lpattern(dash)`; `cmissing(n)` to break a line at a missing value; `function y = ...,
  range()` as a plot of `twoway`; the order of the variables of `pcspike`, `rcap` and `rarea`; `barwidth()`; suboptions of `yline()` and
  `xline()`; `title(..., position(11) size())`; several quoted strings for a title of several lines; `legend(order() title() position()
  cols())`; plots of missing values only as keys of the legend; `xlabel(1 "a" 2 "b", angle(90))`; `xscale(range())` with one number;
  `plotregion(fcolor())`; `nodraw` with `graph combine`.
- Macro and command length: a `twoway` command is a few hundred to a few thousand characters (interaction plots with many labels are the
  longest). Whether every edition of Stata takes them from a local macro was not checked.
- How the graphs look. The translation keeps content, titles and colors; sizes are mapped to Stata's keywords, and the panel has no grid.

**Stata's limits**

- `predict stub, draws` makes one variable per posterior draw (1000 by default), which exceeds the 2,048 variables of Stata/BE together with
  larger datasets.
- Matrices of more than 800 rows are not returned (`r(permuted)` of `bartmachine_permtest`); the limit of the edition in use was not looked up.

**The help files and the do-file**

- The help files were checked only for balanced braces and known directives; how the Viewer renders them was not seen.
- `bartmachine_example.do` was never run. It has no output because none exists.
- `net install` from `raw.githubusercontent.com` was not tried.

## When someone runs it

Please open an issue at https://github.com/kapelner/bartMachine/issues with the Stata version and edition, the operating system, the output of
`python query`, and what `bartmachine_example.do` did. A report that it works is as useful as one that it fails: this file is then updated, and
the package can leave beta.
