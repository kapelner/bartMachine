# bartmachine for Stata (beta)

**This package has not yet been run in Stata.** The maintainer has no Stata licence: the Python module that does the work is tested without
Stata, and the ado files, help files and the example do-file were written with care but never executed ([TESTED.md](TESTED.md) says exactly what
was and was not run). It is released as a beta from GitHub only. Please report what fails, and what works, at
https://github.com/kapelner/bartMachine/issues.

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

(Not run in Stata, as everything here.)

## Installing

Stata 16 or later, with its Python integration, and the Python package `bartmachine`.

1. The Stata package, from the tag of a release:

   ```stata
   net install bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v0.1.0-beta/stata/") replace
   net get bartmachine, from("https://raw.githubusercontent.com/kapelner/bartMachine/stata-v0.1.0-beta/stata/")
   ```

   `net get` copies the example do-file, `bartmachine_example.do`, into the working directory. It is optional.

2. The Python package, into the Python that Stata uses. In Stata, `python query` shows which Python that is; `python set exec <path>, permanently`
   chooses another. Then, in a terminal, with that Python:

   ```
   pip install bartmachine
   ```

   (once the package is on PyPI; until then, from a checkout of the repository, as [python/README.md](../python/README.md) explains). Check from
   Stata:

   ```stata
   python: import bartmachine; print(bartmachine.__version__, bartmachine.engine_version())
   ```

3. `help bartmachine`.

## The commands

| Command | What it does |
|---|---|
| `bartmachine depvar predictors [if] [in] [, options]` | fits a model; `i.var` and string variables are factors; `classification` for a response with two values |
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

## Tests

```
python -m pytest stata/tests
```

with a Python that has `bartmachine`, `numpy` and `pytest`. The tests replace Stata's module `sfi` by a stand-in
([tests/fake_sfi/sfi.py](tests/fake_sfi/sfi.py)) and include the two reference models of `bindings/reference`, which must be reproduced exactly.
They do not run Stata: see [TESTED.md](TESTED.md).

## Releasing

A release is a tag `stata-v<version>` (this one: `stata-v0.1.0-beta`), which the address of `net install` above names. Before the tag: the version
in `bartmachine.pkg`, `stata.toc`, the first line of every ado and help file and `VERSION` in `bartmachine_stata.py` (a test compares them), the
date in `bartmachine.pkg`, and `CHANGELOG.md`.

## Citing

Kapelner, A., and J. Bleich. 2016. bartMachine: Machine learning with Bayesian additive regression trees. *Journal of Statistical Software* 70(4):
1-40. doi:[10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04).

## License

MIT, as the R package: [LICENSE](LICENSE).
