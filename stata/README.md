# bartmachine for Stata (beta)

**A beta.** It has been run in one Stata so far, StataNow 19.5 MP on Linux, where its test suite passes (the commands, the reference models
exactly, the help files, the example and the vignette do-file: `stata/tests/run_in_stata.py`); not yet in Stata 16 to 18, on Windows or macOS
([TESTED.md](TESTED.md) says exactly what was and was not run). It is released as a beta from GitHub only. Please report what fails, and what
works, at https://github.com/kapelner/bartMachine/issues.

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation, partial dependence and the diagnostic graphs. The computations are those of the R package
[bartMachine](https://github.com/kapelner/bartMachine), by the same C++ engine: the same data, options and seed give the same model, bit for bit,
as in R, Python and the other languages, and a model saved in one is read by all.

```stata
sysuse auto
bartmachine price mpg weight length i.foreign, seed(1) chains(4)
predict yhat
predict lo hi, credible level(90)
predict plo phi, prediction
bartmachine_graph convergence
bartmachine_select
bartmachine_save using mymodel
```

(Runs in StataNow 19.5 MP on Linux; see [TESTED.md](TESTED.md).)

## Installing

1. **Stata 16 or later**, with its Python integration (`help python`).

2. **Python 3.11 or later** that Stata can use. `python query` in Stata shows the Python it uses; `python search` lists the Pythons it can
   find; `python set exec "/full/path/to/python", permanently` chooses one (restart Stata after it: a session keeps the Python it started). If
   there is none, install Python from python.org or with the system's package manager.

3. **The Python package `bartmachine`, into that Python**, in a terminal (not in Stata), with the path that `python query` showed:

   ```
   "/full/path/to/python" -m pip install "bartmachine==2.3.*"
   ```

   The package's major.minor must be this package's (2.3: the engine of bartMachine 2.3). On Linux and macOS the system Python is often
   "externally managed" (Debian, Ubuntu, Fedora, Homebrew), and pip refuses to install into it. Then make a virtual environment and give its
   Python to Stata:

   ```
   python3 -m venv ~/bartmachine-venv
   ~/bartmachine-venv/bin/python -m pip install "bartmachine==2.3.*"
   ```

   ```stata
   python set exec "/home/you/bartmachine-venv/bin/python", permanently
   ```

   On Windows (not tried): `py -m venv %USERPROFILE%\bartmachine-venv`, then `%USERPROFILE%\bartmachine-venv\Scripts\python.exe -m pip install
   "bartmachine==2.3.*"`, and that `python.exe` in `python set exec`. (Until the package is on PyPI, install it from a checkout of the
   repository, as [python/README.md](../python/README.md) explains.)

4. **The Stata package**, from the tag of a release:

   ```stata
   net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v2.3.0-beta/stata/") replace
   net get bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v2.3.0-beta/stata/")
   ```

   `net get` copies the example do-files into the working directory. It is optional.

5. **Check it** in Stata:

   ```stata
   bartmachine, setup
   ```

   It checks, one line each, that Stata is 16 or later, which Python Stata uses, that it starts, that `bartmachine` imports in it with a version
   that goes with this package, and that a tiny fit works; for a failure it prints the exact command that fixes it on this machine (it installs
   nothing). It returns `r(ok)` (1 or 0), `r(python)` and `r(bartmachine_version)`. Then `help bartmachine`.

## The commands

| Command | What it does |
|---|---|
| `bartmachine depvar predictors [if] [in] [, options]` | fits a model; `i.var` and string variables are factors; `classification` for a response with two values; its output ends with R's `summary()` of the model |
| `bartmachine [, probrule(#)]` | the output of the last model again (replay), with R's `summary()`; `probrule()` for its confusion matrix |
| `predict` | posterior means or probabilities, classes, credible and prediction intervals, posterior draws |
| `bartmachine_importance`, `bartmachine_interactions` | inclusion proportions and interaction counts, of the model or over several models |
| `bartmachine_pd` | partial dependence on a feature |
| `bartmachine_select` | variable selection by permutation |
| `bartmachine_permtest` | permutation test of predictors |
| `bartmachine_cv` | cross-validation over a grid of hyperparameters |
| `bartmachine_rmse` | RMSE by number of trees |
| `bartmachine_errors` | the errors of predictions as R computes them (L1, L2, RMSE, pseudo R²; misclassification, Brier score, log loss) |
| `bartmachine_graph kind` | the graphs of the R package: `convergence`, `errors`, `yvsyhat`, `sigsq`, `pd`, `importance`, `interactions`, `rmse`, `permtest`, `select` |
| `bartmachine_draws` | the posterior draws of sigma^2 or of the split counts, as a CSV file |
| `bartmachine_save`, `bartmachine_use` | models in files that every language of bartMachine reads |
| `bartmachine_drop` | frees models |
| `bartmachine depvar predictors, classification` with three or more values | a model of three or more classes (`method()`, `classorder()`, `referenceclass()`); `predict p1 p2 p3, pr` and `predict c, class` |
| `bartmachine_causal depvar treatvar covariates` | causal effects of a binary treatment (R's `bart_machine_causal()`): `e(estimates)`; `predict`: `cate`, `credible`, `mu0`, `mu1` |
| `bartmachine_survival timevar eventvar covariates` | discrete-time survival (R's `bart_machine_survival()`): `e(times)`; `predict`: `rmst`, `credible`, `median`, `survival(#)` |
| `bartmachine_competing_risks timevar eventvar covariates` | competing risks (R's `bart_machine_competing_risks()`), with the predictions of survival |
| `bartmachine_hurdle depvar covariates` | a two-part model of a response with zeros (R's `bart_machine_hurdle()`); `predict`: `mean`, `credible`, `prediction`, `probzero`, `positive` |

R's recurrent-event model (`bart_machine_recurrent()`) is not offered: it takes a history of event times per subject, which does not fit a
dataset with one observation per subject without a reshaping that this package does not do. The cumulative incidence of competing risks is not
offered by `predict` either. The Python package `bartmachine` has both.

The guide is the help file, `help bartmachine` ([bartmachine.sthlp](bartmachine.sthlp)): what BART is, the options, a worked regression with
intervals and checks of convergence, classification, missing values, importance and selection, cross-validation, partial dependence, saving and
sharing models, threads, and how to cite. Each other command has a short help file. [bartmachine_example.do](bartmachine_example.do) runs every
command on the automobile data. The vignette of R's package, with R's data, settings and seeds, is
`help bartmachine_vignette` ([bartmachine_vignette.sthlp](bartmachine_vignette.sthlp)) with [bartmachine_vignette.do](bartmachine_vignette.do);
its outputs come from the Python layer, not from Stata, and its theory is in [bartmachine_vignette_theory.md](bartmachine_vignette_theory.md).

## How it is built

The ado files are thin. Each parses what only Stata can parse (variables, `if`, `in`, `using`), puts its arguments into local macros, and calls one
function of [bartmachine_stata.py](bartmachine_stata.py) through Stata's Python integration (`sfi`). That function reads the data, calls the Python
package, and gives results back as macros, matrices and new variables, which the ado file posts to `e()` or `r()`. All options after the comma are
parsed in Python, so that the parsing is tested; this is why options cannot be abbreviated.

- **Models** live in Stata's Python session, by name (`name()`, default `bartmachine`); `e(model_name)` holds the name. They are lost by
  `python clear` and when Stata exits: `bartmachine_save` keeps them.
- **Factors**: the levels are texts, the value labels of a variable where it has them, else its numbers without trailing zeros, else its strings.
  They are sorted by their bytes, as in every language of bartMachine.
- **Missing values**: `.`, `.a` to `.z` and the empty string. They are an error without `usemissing`; with it the trees split on them.
- **Model files** are the engine's. The two values of the response of a classification and the roles of the Stata variables, which the format does
  not hold, are in a small JSON file beside the model, `<file>.json`. Other languages read the model file and ignore the JSON file;
  `bartmachine_use` reads a model of another language with `classes()` and `depvar()`.
- **Graphs** are translated from the engine's description of each figure (`bindings/plot/README.md`) into `twoway` commands, so they are Stata
  graphs that can be edited and exported.
- **Statistics**: the package computes none itself, except the loss that `bartmachine_cv` shows (RMSE, or the share misclassified, of the engine's
  out-of-fold predictions).
- **Threads**: `threads(#)`, else the environment variable `BARTMACHINE_THREADS`, else all processors. Results do not depend on the number.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230); in Stata also recurrent events, the cumulative incidence of competing risks, and intervals and draws of multiclass models. Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Tests

```
python -m pytest stata/tests
```

with a Python that has `bartmachine`, `numpy` and `pytest`. Most tests replace Stata's module `sfi` by a stand-in
([tests/fake_sfi/sfi.py](tests/fake_sfi/sfi.py)) and include the two reference models of `bindings/reference`, which must be reproduced exactly.
Where Stata is installed, `tests/test_in_stata.py` also runs the test do-files in real Stata, through

```
python stata/tests/run_in_stata.py [--python PYTHON] [--stata STATA] [TEST ...]
```

which finds Stata (`STATA`, else `stata-mp`, `stata-se` or `stata` on the PATH, else `~/stata/`), installs the package with `net install` into a
scratch folder (its own `PLUS` and `PERSONAL`), sets `python set exec` to a Python with `bartmachine` for that session only, and runs
`tests/stata_*.do` in batch mode: the commands, the reference models (bytes, predictions and R's summary, exactly), the models built on the
fits, every help file through `translate`, `bartmachine_example.do`, and `bartmachine_vignette.do` with its numbers compared with R's. See
[TESTED.md](TESTED.md).

## Releasing

A release is a tag `stata-v<version>` (this one: `stata-v2.3.0-beta`), which the address of `net install` above names. Before the tag: the version
in `bartmachine.pkg`, `stata.toc`, the first line of every ado and help file and `VERSION` in `bartmachine_stata.py` (a test compares them), the
date in `bartmachine.pkg`, and `CHANGELOG.md`.

## Citing

Kapelner, A., and J. Bleich. 2016. bartMachine: Machine learning with Bayesian additive regression trees. *Journal of Statistical Software* 70(4):
1-40. doi:[10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04).

## License

MIT, as the R package: [LICENSE](LICENSE).
