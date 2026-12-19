# Reference models

Every binding must reproduce these models exactly: with the same data, settings and seed the engine gives the same bits on every platform, for any
number of threads. Each of `regression/` and `classification/` (which has missing values) holds

| File | Content |
|---|---|
| `data.csv` | the predictors `x1`, `x2` (numbers) and `group` (a factor), and the response `y`; an empty field is a missing value |
| `options.txt` | the settings that differ from the defaults, `name=value`, named as in `bindings/c/bart.h` |
| `predictions.csv` | at the rows of `data.csv`: posterior mean, 95% credible interval and, for regression, the exact 95% prediction interval |
| `array_predictions.csv` | R's `bartMachineArr(model, R = 3)`: the model and `bart_replicates()` of 2 more, their predictions at the rows of `data.csv` averaged by `bart_average_prediction()`; checked against R (`predict_bartMachineArr`), identical |
| `posterior_row1.csv` | every posterior draw of f (a probability for classification) at the first row |
| `sigsqs.csv` | the draws of sigma^2 (regression) |
| `split_counts.csv` | the number of splits on each feature (columns, named) in each draw |
| `model.bart` | the model as `bart_save()` writes it: version 2 of the model file, the compact trees |
| `model_v1.bart` | the same model in version 1 (`bart_save_version(model, path, 1)`, the layout of 2.2), which every reader must read forever |

The levels of `group` are sorted by their bytes: blue, green, red. Numbers are written with 17 significant digits (`%.17g`), which every language reads back as the same double (the shortest form is not
enough: R misreads some of those by 1 ulp), so
the comparison is exact (`==`, bit for bit), in every language, with no tolerance: a language whose parser is not exact must read the numbers another
way, not loosen the test. SHA-256 of the saved models, which every binding's own save must reproduce:

```
c9d5d2ff46a3531a1c0a662c117628289b40a77c33aebf123724d7f6134aa4ff  regression/model.bart
cda77ed62ed6c301d621b0882f55aafa17f1461433ba0331532b2e1c55aa4108  classification/model.bart
671fd49bc56fe0d107796dc5341e6b20794afa84a6f910ab5274454e6f8a75e1  regression/model_v1.bart
f1f2a70a7ff952a45c11683a918531fb9c516952d6350ea98f08255bc3f0775a  classification/model_v1.bart
d52b40a7d7ee822d84b0c039c936efea0140d7b1d2ae2e1604fd52ecb8f93c18  wrappers/causal.bart
112e2f4cba268f0ca79deaf26d456638f369a25a1569ebce1733bf762bcc5902  wrappers/competing_risks.bart
e676b23871ee56341fa6a51bae12b723c1abd5161e974e9f438a6731f62d30c2  wrappers/hurdle.bart
10a6625296f388c1078c8254cece2090dbe3fb1f45bbc5a56aa2699fa780344a  wrappers/recurrent.bart
7c264c82cd7da6d3407201094a5ba0038302ff5be47083a0a3b3541d98e6896b  wrappers/survival.bart
a6307d0c672cb6143f601f4833f6d4d8123cb67ea2e6900ccf566958db9cd3e8  multiclass/probit.bart
1782878ed2c50c36a0c47295e0f634681932aa54b11cc5fddd1068c2177e2acf  multiclass/probit_independent.bart
05bcca8549d8cf087cb20a4dadc046d7ccb19f8db54a356b57acf2d6a20144ce  multiclass/sequential.bart
```

(also in `SHA256SUMS`; `sha256sum -c SHA256SUMS` in this folder checks the committed files) A test of a binding fits both models and compares everything, loads `model.bart` and compares its predictions, and
checks that saving its own fit gives the bytes of `model.bart`, so a model saved by one language works in every other. It also loads
`model_v1.bart` and compares its predictions, so files of 2.2 keep working. The format is specified in
`bartMachine/inst/model_file_format.md`; the version-2 files are also the bytes R's `bart_machine_save()` writes for the same fits
(`bartMachine/tests/testthat/fixtures/engine_v2/`).

`make_reference.py <library>` writes the files. Run it only when the engine's seeded results change on purpose.

## The models built on the existing fits (`wrappers/`)

The same rule for the models of 2.3.0 (`bindings/cpp/bart_wrapper_models.hpp`, the `bart_fit_causal()` ... `bart_wrapper_*()` functions of
`bart.h`). `wrappers/data.csv` holds 80 subjects: the covariates `x1`, `x2` (numbers) and `g` (a factor with the levels a, b, c), and the
responses of every kind: `treatment` and `y` (causal effects), `time`, `event` (survival) and `cause` (competing risks: 0 censored, 1 or 2),
`end_time` (recurrent events, whose event times are in `event_times.csv`, by subject from 1) and `y_hurdle` (hurdle). `options.txt` gives
the settings; survival and competing risks also take `num_time_points = 8`, recurrent events the default grid. For each kind,
`<kind>.bart` is the model as saved (version 3 of the model file) and `<kind>_predictions.txt` the results at the first 10 rows (the
hazard ratio: rows 1-10 against rows 11-20), one line per result, `<what>.<name>` and then its numbers, column-major, as the C interface
names and orders them (`inf` is infinity: a median survival time where the curve never reaches 1/2). Coverage 0.95, the RMST to the last
grid time, the hurdle model's predictive draws with the model's seed.

A test of a binding fits each kind with these data and settings and checks that saving gives the bytes of `<kind>.bart`, and loads each
file and checks every number of `<kind>_predictions.txt` with `==`. `check_wrappers_in_r.R` does the same in R (the files are what
`bart_machine_save()` writes for the same fits, and `predict()` gives the same numbers), and `make_wrapper_reference.py <library>` writes
the files.

## Multiclass classification (`multiclass/`)

`multiclass/data.csv` holds 90 rows: `x1`, `x2`, `g` (as above) and the class `y` with the labels hi, lo, mid (coded 0, 1, 2 in sorted order).
`options.txt` gives the settings. The three methods are `sequential.bart` (class order lo, mid, hi), `probit_independent.bart` and
`probit.bart` (reference class lo). Each `<method>_predictions.txt` holds `probabilities.mean` (10 x 3) and `probabilities.draws` (10 x 100
x 3, row fastest) at the first 10 rows, `credible_intervals` (10 x 2 x 3, coverage 0.95), and what fitting gives: `fit.p_hat_train` (90 x
3), `fit.counts`, `fit.misclassified`, `fit.brier`, `fit.log_loss`. A test fits each method and compares the bytes, then loads each file and
compares every number. `make_multiclass_reference.py <library>` writes the files and `check_multiclass_in_r.R` checks them against R,
labels included (the file stores them).

