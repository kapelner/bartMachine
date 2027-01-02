# Reference models

Every binding must reproduce these models exactly: with the same data, settings and seed the engine gives the same bits on every platform, for any
number of threads. Each of `regression/` and `classification/` (which has missing values) holds

| File | Content |
|---|---|
| `data.csv` | the predictors `x1`, `x2` (numbers) and `group` (a factor), and the response `y`; an empty field is a missing value |
| `options.txt` | the settings that differ from the defaults, `name=value`, named as in `bindings/c/bart.h` |
| `predictions.csv` | at the rows of `data.csv`: posterior mean, 95% credible interval and, for regression, the exact 95% prediction interval |
| `array_predictions.csv` | R's `bartMachineArr(model, R = 3)`: the model and `bart_replicates()` of 2 more, their predictions at the rows of `data.csv` averaged by `bart_average_prediction()`; checked against R (`predict_bartMachineArr`), identical |
| `summary_fit.txt`, `summary_loaded.txt` (classification also `summary_fit_prob_rule_0.7.txt`) | R's `print(model)` (`summary.bartMachine`) of the model R fits with `options.txt`, and of `model.bart` loaded, written by `make_summary_reference.R`; `bart_summary()` gives the same text (the classification levels named "1" and "0"), except the build time in "built in 0 secs", which tests leave out |
| `summary_held_out.txt` | the same of the fitted model with `new_data = X` and `new_y = rev(y)`: the held-out errors, of the training data with the response in reverse order in place of test data (`bart_held_out_errors()`, `bart_summary_with_held_out()`) |
| `convergence_fit.txt`, `convergence_fit_values.txt`, `convergence_loaded.txt`, `convergence_loaded_values.txt` (regression also `convergence_rows*.txt`, `convergence_uneven*.txt`) | R's `bart_machine_convergence_diagnostics()` and its `print()`, written by `make_convergence_reference.R`: of the model R fits with `options.txt` with R's defaults (50 evenly spaced rows), of `model.bart` loaded with `num_rows = 0`, and (regression) of the rows 5, 1, 60, 22, 37 with other thresholds and `max_rows_shown = 1`, and of the fit with 3 chains (the last one's draws cut short), `thin = 2` and `dispersed_starts = TRUE` at 7 rows. A values file has a line per result of `bart_convergence_diagnostics()`, its name and then its numbers (`nan`: NA); `bart_convergence_text()` gives the text, line for line. The numbers are R's bit for bit (classification's f(x) on the probit scale of the engine's `probit_scale()`, which R uses too) |
| `posterior_row1.csv` | every posterior draw of f (a probability for classification) at the first row |
| `sigsqs.csv` | the draws of sigma^2 (regression) |
| `split_counts.csv` | the number of splits on each feature (columns, named) in each draw |
| `model.bart` | the model as `bart_save()` writes it: version 2 of the model file, the compact trees; classification: version 3, with the labels of the classes, "1" (whose probability is predicted) and "0", as text |
| `model_v2.bart` (classification) | the same model without labels, in version 2: what `bart_save()` writes of a fit of 0/1 codes that was given none, and what the development versions of 2.3.0 wrote; every reader must read it forever, and take the labels from the user |
| `model_v1.bart` | the same model in version 1 (`bart_save_version(model, path, 1)`, the layout of 2.2), which every reader must read forever |

The levels of `group` are sorted by their bytes: blue, green, red. Numbers are written with 17 significant digits (`%.17g`), which every language reads back as the same double (the shortest form is not
enough: R misreads some of those by 1 ulp), so
the comparison is exact (`==`, bit for bit), in every language, with no tolerance: a language whose parser is not exact must read the numbers another
way, not loosen the test. SHA-256 of the saved models, which every binding's own save must reproduce:

```
c9d5d2ff46a3531a1c0a662c117628289b40a77c33aebf123724d7f6134aa4ff  regression/model.bart
1b7838855decc88e3310e845b9dca1f38bdeaa4d5802251d03e7d69d7e2b08b7  classification/model.bart
870bb9d8d0371fa3ef532e9fa915d6609d9115e5002972342143b573503d2d47  classification/model_v2.bart
671fd49bc56fe0d107796dc5341e6b20794afa84a6f910ab5274454e6f8a75e1  regression/model_v1.bart
ec1d3e84f3d4a7e7f8bb7f4d9fe6f481364171b42633606666167c81ab5e799f  classification/model_v1.bart
991dfa0e58e4fdcea2d2fbfa54ac044f7431e3156ab9647c6610cd02d0ff440a  wrappers/causal.bart
21f21beef3443dc8329794aba1e9398c470237aed9e27a8c07d121a135afd70b  wrappers/causal_sparse_x.bart
7c2e0dd67fdaadc643bbe900caf8535a943efcfd93ca14d31feab365c90efcc4  wrappers/competing_risks.bart
e75fb61d755ddb9920b712ed0234bf443a0b6899891b80796750e94c3ccae836  wrappers/hurdle.bart
a038c381251000103a47b61abd2effa1c7507adfbf7d42cd14bf9979059bd826  wrappers/recurrent.bart
ff8a38ce72540c919c555e0c3bd7a2833ef40319d044abcff6c57991ec979985  wrappers/survival.bart
a6307d0c672cb6143f601f4833f6d4d8123cb67ea2e6900ccf566958db9cd3e8  multiclass/probit.bart
1782878ed2c50c36a0c47295e0f634681932aa54b11cc5fddd1068c2177e2acf  multiclass/probit_independent.bart
05bcca8549d8cf087cb20a4dadc046d7ccb19f8db54a356b57acf2d6a20144ce  multiclass/sequential.bart
```

(also in `SHA256SUMS`; `sha256sum -c SHA256SUMS` in this folder checks the committed files) A test of a binding fits both models and compares everything, loads `model.bart` and compares its predictions, and
checks that saving its own fit gives the bytes of `model.bart`, so a model saved by one language works in every other. It also loads
`model_v1.bart` and compares its predictions, so files of 2.2 keep working, and (classification) `model_v2.bart`: neither has labels, so the test gives them, or uses the model without. The format is specified in
`R/inst/model_file_format.md`; the files are also the bytes R's `bart_machine_save()` writes for the same fits
(`R/tests/testthat/fixtures/engine_v2/`).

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
grid time, the hurdle model's predictive draws with the model's seed. `causal_sparse_x.*` (the sparse prior for x only) are the causal model with the option
`sparse_covariates_only` (since 2.4.0) as well.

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


## Printed summaries of the other kinds (`wrappers/summary_*.txt`, `multiclass/summary_*.txt`)

R's `print()` of each model of `wrappers/` (`summary_<kind>_fit.txt`: of the model R fits with `data.csv` and `options.txt`, bit for bit
`<kind>.bart`; `summary_<kind>_loaded.txt`: of `<kind>.bart` loaded) and of each multiclass model (`summary_<method>_fit.txt`,
`summary_<method>_loaded.txt`), written by `make_kind_summary_reference.R`. `bart_wrapper_summary_text()` and `bart_multiclass_summary()`
give the same text byte for byte, except the build time of a fitted multiclass model ("built in 0.06 secs"), which tests leave out
(`cpp_tests/test_c_wrappers.c`). A loaded multiclass model, as in R, prints "NA" for n, the build time and the burn-in.

## The linearity test, the early stop of permutation tests, the nodes and the model matrix (`nodes/`)

What R gives through the functions of `bart.h` added in 2.3.0 (`bart_ols_residuals()`, `bart_permutation_stop_after()`,
`bart_permutation_test_ex()`, `bart_model_matrix()`, `bart_leaves()`, `bart_same_leaf()`, `bart_projection_weights()`, `bart_node_table()`),
written by `make_nodes_reference.R` in the format of `wrappers/` (one line per result, its name and its numbers, column-major; `nan` for
R's `NA`). `nodes/regression.txt` and `nodes/classification.txt` are of the reference models of `regression/` and `classification/` fitted
with `options.txt` and `keep_leaf_y_avg = 1` (which changes no draw, so the trees are those of `model.bart`): `ols_residuals` (the response
on the model matrix, NaN for rows with missing values), `model_matrix` (`dummify_data()`, the default options), `projection_weights` at the
first 9 rows, `same_leaf_counts` (the sum over the training rows of `node_prediction_training_data_indices()` at the first 9 rows: 9 x 100
x 10) and `same_leaf_samples_1_2` (that array for samples 1 and 2; the first 9 rows have every level of `group`, since R codes a missing
level of new data as missing in the indicators of only those levels that the new data have, where the C interface takes all levels of the
training data), `nodes_1.<column>` and `nodes_40.<column>` (`extract_raw_node_data()`
of samples 1 and 40, a row per node in the order and with the names of `bart_node_table()`) and, for regression, `permutation.<what>` of
`cov_importance_test(covariates = "x2", num_permutations = 19, stop_alpha = 0.2)` (x2 matters, so no stop). `nodes/linearity.txt` is
`linearity_test()` of `end_time` of `wrappers/data.csv` on `x1`, `x2`, `g` (seed 11, 10 trees, 50 burn-in, 100 samples, 2 chains, 19
null draws, `stop_alpha = 0.2`; since 2.3.0 the null draws are sign flips of the residuals, `bart_linearity_test()`): `end_time` does not depend on
them, so the test stops after 6 draws. A test of a binding fits
these models, compares every number with `==` (`cpp_tests/test_c_nodes.c` does it in C), and gives the training table to the node
functions, since a model does not keep it. The SHA-256 of the three files are in `SHA256SUMS`.

## Messages, cross-validation, the search for hyperparameters and what else came with them (`studies/`)

Written by `make_studies_reference.R` (its header lists every result) in the format of `nodes/`: `regression.txt`, `classification.txt` and `multiclass.txt`
hold numbers, `messages.txt` the texts that R prints, each after a line `== <name>`. The models are those of `options.txt` of the three folders. Every number is
compared with `==`, but `scaled_weights` to 1e-10 (R's slope is from `lm()`). `cpp_tests/test_studies.py` does it through the C interface and shows the
arguments of every case. The multiclass cross-validation is with `sample_k = FALSE`: R's default draws k in the models of the folds and not in the model that
it then builds, and the engine's interface has the folds' models like the final one.

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise and causal forests (`extended/`)

Written by `make_extended_reference.R`, whose header lists the models and results: the model file of each (`<name>.bart`; of `bcf` only its MD5 sum, in
`messages.txt`), what R predicts with it at 10 rows (`<name>.txt`, in the format of `nodes/`; 9 rows for the causal forests), and in `messages.txt` what R prints of it fitted
and loaded (with 2 threads; the build time masked). `censored_response.txt` holds the response of `censored`, the logarithm of `time`, which a test reads and does not compute:
`log()` differs in the last bit between platforms and languages, and the model with it. A binding that fits the same model saves the same bytes and gives the same numbers, with `==`.
`cpp_tests/test_extended.py` does it through the C interface and shows the arguments of every model.

`extended/convergence.txt` and `extended/convergence_messages.txt`, written by `make_convergence_reference.R`, hold R's `bart_machine_convergence_diagnostics()` of these models and its
`print()`, for `bart_extended_convergence_diagnostics()`: f(x) is that of the whole model, with the linear part and the random intercepts. The header of the script lists the cases.

## Quantile models (`quantile/`)

Written by `make_quantile_reference.R`, whose header lists the models and results, in the format of `extended/`: `upper` (`quantile = 0.8` without a `k`, which is 5 then), `upper_k2` (the same
with `k = 2`) and `mixed` (`quantile = 0.3` with a linear covariate and random intercepts), each as model file (`<name>.bart`, kind 37) and numbers (`<name>.txt`); `cv.txt`, `k_fold_cv()` with
the settings of the first two; and `messages.txt`, what R prints of them fitted and loaded (the build time masked) and of their convergence diagnostics. Every number is compared with `==`.
`cpp_tests/test_quantile.py` does it through the C interface.

## Nonparametric errors (`dpm/`)

Written by `make_dpm_reference.R`, whose header lists the models and results, in the format of `nodes/`: four regressions with `nonparametric_errors = TRUE`, each with its model file
(`<name>.bart`, kind 38), the numbers that R gives of it (`<name>.txt`: predictions, the intervals of the mixture, `get_error_density()`, `summary()`, the held-out errors, the
convergence diagnostics) and in `messages.txt` what R prints of it fitted and loaded (with 2 threads; the build time masked). A binding that fits the same model saves the same bytes and
gives the same numbers, with `==`. `cpp_tests/test_nonparametric_errors.py` does it through the C interface and shows the arguments of every model.

## The trees drawn to files (`illustrations/`)

`layouts.txt`, written by `make_illustrations_reference.R` (its header has the format and the models): what R's `bartMachine(print_tree_illustrations = TRUE)` draws, a line
per node with its place and its label, and the size of every PNG file that R writes. `cpp_tests/test_illustrations.py` compares all of it with `==`; the tests of the packages
fit the model `small` and compare the names and sizes of their files.

## The plot of a build that is watched (`watch/`)

`plots.txt`, written by `make_watch_reference.R` (its header has the format): what R's `bart_machine_watch()` plots of six sets of draws, which are formulas that the test has too. The script needs
ggplot2 and no installed bartMachine. `cpp_tests/test_bindings.cpp` compares the figure of `bart_plot_build()` with it.

## What is done with many ordinal models (`ordinal/`)

Written by `make_ordinal_reference.R`, whose header lists every result, in the format of `nodes/`: `k_fold_cv()`, `bartMachineCV()` with its searches, `cov_importance_test()`, `pd_plot()`,
`investigate_var_importance()`, `interaction_investigator()`, `var_selection_by_permute()` and `var_selection_by_permute_cv()` of three models of the data of `wrappers/data.csv`: `plain.txt`,
`mixed.txt` (a linear covariate and random intercepts) and `cloglog.txt` (the other link); `messages.txt` what R prints of the settings tried. Every number is compared with `==`.
`cpp_tests/test_ordinal.py` does it through the C interface.

## The assumptions about the noise, the list of `summary()`, `tidy()` and `glance()` (`checks/`)

Written by `make_checks_reference.R`, whose header lists every result, in the format of `nodes/`: `regression.txt` (`check_assumption_homoskedasticity()` with residuals in
sample, out of fold and with missing values, `check_assumption_independence()`, `check_assumption_error_normality()`), and with `classification.txt` the numbers of
`summary()` of the fitted and of the loaded model, `tidy()` and `glance()`; `multiclass.txt` the numbers of `summary()`, the inclusion
proportions, `cov_importance_test()` and `pd_plot()` of the three multiclass methods; `extended.txt` `summary()` and the test of normality of the models with additions to the sampler; `causal.txt` `tidy()` of
`wrappers/causal.bart` at two levels, and of a causal forest that leaves flagged units out; the lines `errors...` of the first four the held-out errors of `summary(model, new_data = X, new_y = rev(y))`; `messages.txt` what R prints before it fits the models of `extended/`. The time to build is left out. Every number is compared with
`==`, but the Shapiro-Wilk and t-tests, which R computes with its own `shapiro.test()` and `t.test()`, to 1e-9. `cpp_tests/test_checks.py` does it through the C interface and
shows the arguments of every case.

## Counts and multinomial logistic classification (`log_linear/`)

Written by `make_log_linear_reference.R`, whose header lists the models and results, in the format of `nodes/`: the model files of three count models (Poisson and negative binomial with
exposures, Poisson with missing values, `poisson.bart`, `negative_binomial.bart`, `poisson_missing.bart`) and of `bartMachine(multiclass_method = "logit")` (`logit.bart`, of the data of
`multiclass/`), what R gives for each (`<name>.txt`: predictions with and without exposures, `summary()`, for logit also the importance, the covariate test, partial dependence, the held-out
errors, the convergence diagnostics and `bartMachineCV()`), and what R prints (`messages.txt`). `data.csv` holds the counts and the exposures. `cpp_tests/test_log_linear.py` compares them
through the C interface. Every number is compared with `==`, and every saved file byte for byte.

## The checks of models (`diagnostics/`)

Written by `make_diagnostics_reference.R`, whose header lists every model and result, in the format of `nodes/`: `calibration.txt` (`check_calibration()`), `density.txt`
(`log_predictive_density()`), `predictive.txt` (`check_posterior_predictive()`), `survival.txt` (`check_survival_predictions()`), `causal.txt` (`check_causal_assumptions()`), `regions.txt`
(`check_systematic_error_regions()`) and `extrapolation.txt` (`check_extrapolation()`), of every kind of model that they take, out of fold and with new data; `texts.txt` has the names of the
regions and of the predictors out of range. `more_<name>.txt` have the combinations that these leave out (parts of extended models together, missing values, exposures and new data of every kind, all multiclass
methods, `folds_vec`, leave-one-out, a user's statistics, Bayesian causal forests), and `printed.txt` what R prints of some of the results. `cpp_tests/test_model_checks.py` compares all of it with the C interface with `==`, but
the models with soft splits, which only R has. The SHA-256 of the files are in `SHA256SUMS`.

## The mean, the median or the mode as the prediction (`posterior_summary/`)

Written by `make_posterior_summary_reference.R`, whose header lists the cases, in the format of `nodes/`: `numbers.txt` has what R's `predict()`, `bart_predict_for_test_data()` and `k_fold_cv()` give with each
`summarize_posterior_via`, of model files of the other folders and of `unreliable.bart`, a model of log(y) with a noise so variable that a few draws rule some of its means; `warnings.txt` R's two warnings about it.
Every number is compared with `==`. `cpp_tests/test_posterior_summary.py` does it through the C interface.
