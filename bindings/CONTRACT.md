# What every binding does

The bindings are thin: they check and convert arguments and call the engine. They hold no statistics of their own.

## The rule: parity with R

Every function that R's bartMachine exports has a counterpart in every language, or a reason why it has none. The manifest `parity.csv` says which: a row per
export and per S3 method of `R/NAMESPACE`, a column per language with its name for the function, and a last column with the reason. What one name would hide has a row of its own, of
kind `option`: a kind of model or a main argument that R's function takes and a language's may not (`pd_plot (multiclass)`). A cell is

- one or more public names of the package, separated by `; `, written as the language writes them (`BartModel::predict`, `num_threads (option)`; `scripts/check_parity.py` lists the forms);
- `missing`: it should be there and is not yet; ROADMAP.md (or, until it is merged, an entry of `changes/`) then has an open item that names the function, the case and the language, with the version that will close it;
- `n/a`: the language has no use for it, and the last column says why, or the cell itself (`n/a: why`). This is for what belongs to R (`bart_machine_upgrade`), never for what is only not done.

### Names

Every function that R exports has R's name in all 13 languages, in the language's case style, and the same behavior and defaults. The names are copied, not improved: prefixes stay in methods too.

| | style | `bartMachine` | `bartMachineCV` | `k_fold_cv` | `calc_credible_intervals` |
|---|---|---|---|---|---|
| Python, Ruby, Julia, Rust, Erlang, Stata | words with `_` | `bart_machine` | `bart_machine_cv` | `k_fold_cv` | `calc_credible_intervals` |
| JavaScript, MATLAB, Java, PHP, Swift | a capital for each word after a `_`; R's own capitals stay | `bartMachine` | `bartMachineCV` | `kFoldCv` | `calcCredibleIntervals` |
| C#, Go | the same with a capital first, and no initialisms of Go's | `BartMachine` | `BartMachineCV` | `KFoldCv` | `CalcCredibleIntervals` |

What a language's rules or types forbid is the only reason to differ, and its documentation says so. The cases there are, each solved in one way:

- **The kinds of model** that R makes with arguments of `bartMachine()` have functions of their own: `bart_machine_multiclass`, `bart_machine_extended` (additions to the sampler), `bart_machine_ordinal`. Where the
  type of the model must be known when the program is compiled (Java, C#, Swift, Rust, Go), `bart_machine` gives a model of a regression or of two classes, and `bart_machine_classes` the one that the
  labels ask for. In Stata they are options of `bart_machine`, as in R.
- **`wait = FALSE`**, which returns a build instead of a model, is the option `wait` of the functions that fit. Where the type of the result must be known when the program is
  compiled (Java, C#, Swift, Rust, Go) it is a function of its own, `bart_machine_no_wait`, with `bart_machine_extended_no_wait` and likewise for every other function that builds a model (`bart_machine_cv_no_wait`, `bart_machine_causal_no_wait`, ...). In Stata it is the option `nowait`.
- **`predict`** is R's generic. For causal, survival, recurrent, hurdle and count models it is `predict` where the language finds the kind when it runs, and `predict_causal`, `predict_survival`, `predict_recurrent`,
  `predict_hurdle`, `predict_count` in Java, C#, PHP, Swift, Rust and Go. R's `predict(type = "class")` is `predict_class` in all.
- **`summary`** is the text that R prints and `summary_values` the numbers, for every kind of model. `tidy`, `augment` and `glance` keep their names.
- **Without overloads** (Rust, Go) the covariate test of three or more classes is `cov_importance_test_multiclass`.
- **MATLAB's class** is `BartModel`: a class BartMachine and a function bartMachine would be one file where the file system ignores case.
- **Stata** allows 32 characters: `check_assumption` with a subcommand, `bart_machine_convergence`, `node_prediction_training_data`. What Stata's users expect of `predict` are options of it (intervals, draws). Commands
  that have no function of R's behind them begin with `bartmachine_`.
- **Drawing helpers**, which draw a result or numbers that one has already, are named after the R function whose plot they draw: `Plots.covImportanceTest(result)`, `plot::cov_importance_test`,
  `plot_cov_importance_test` where functions stand alone, `bartmachine_graph cov_importance_test` in Stata. Python, JavaScript, Ruby, MATLAB and Go's results have a method for it (`result.plot()`).
- A language's own protocols stay beside R's names: scikit-learn's estimators, `StatsAPI.fit`, `MarshalBinary`, `to_bytes` / `from_bytes`. So do helpers that R does not have (`regression_errors`).
- Arguments and options have R's names too, wherever R's function has them (`k_folds`, `folds_vec`, `covariates`, `rmst_horizon`, `prob_rule_class`, `j` of `pd_plot`). Not: the data where a language has a convention of its
  own (`X`, `x`, `data`), threads, seeds and callbacks, the grid of `pd_plot` (`values`, as R's `levs` are quantiles), and `propensity_scores` beside `propensity` where one argument cannot have three types.
- A function has R's argument where R has one function: `type` (`"splits"` or `"trees"`), not a second function. The C and C++ interfaces have names of their own (`bart_fit()`).

A new export of R's comes with its counterparts, or with its row of `missing` and that item, in the same change. `scripts/check_parity.py` (part of `scripts/dev/run checks`) holds the
manifest against NAMESPACE, the packages' sources and ROADMAP.md, and generates the tables of `LANGUAGES.md` from it (`--write`). It reads the sources only: that the
functions give R's numbers is the work of each package's tests (below).

## Layout

Each language has a folder at the root of the repository, named after it in lowercase as `R/` holds the R package: `python/`, `javascript/`, `matlab/`, `julia/`,
`java/`, `ruby/`, `csharp/`, `rust/`, `go/`, `php/`, `stata/`, `erlang/`, `swift/`. Each is a complete package as its community
expects it, with `README.md`, `CHANGELOG.md`, `LICENSE`, the guide (below), tests and the manifest of its package manager. Every package starts at version
0.1.0, has its own version from then on, and reports that of the engine (`bart_version()`). The names of functions: "The rule", above.

## The engine

- `python3 bindings/vendor.py <dir>` copies the engine's sources with the few headers they need, for packages that compile on the user's machine or in CI. The
  copy goes to a git-ignored directory (`<language>/engine` or where the tool wants it) and is never committed or edited.
- Languages that load a C library at run time find it, in this order: the environment variable `BARTMACHINE_LIBRARY` (a path), the copy inside the
  package for this platform, the system's library path. Languages that link when they are built use it there or not at all: Rust reads it in
  `build.rs`; Go has a build tag (`bart_system`) and Swift a system-library target for a library of the system instead.
- PHP and Swift read a copy of `c/bart.h` (`php/resources/bart.h`, `swift/Sources/CBartSystem/bart.h`); copy it there whenever it changes: a test in
  each fails until then.

## Functions (named as the language names things)

1. Fit for regression and classification, with every option of `bart_options`, their defaults taken from the engine and not written down again
   (`sample_k` and `sparse` have a third state, -1 in C, the default of the kind of model: `sparse` is on, but off for `bart_fit_causal()`; the bindings pass it on and do not resolve it);
   `num_threads`; an optional progress function that can stop the fit.
2. Data: a numeric matrix and, where the language has them or a plain equivalent, columns with names and factors. Levels are sorted by their bytes. NaN and the language's own missing value
   are missing values. For classification, any two class labels: the second in sorted order is the one whose probability is predicted unless the user says otherwise.
3. `predict`, posterior draws, credible intervals, prediction intervals (regression), partial dependence. New data are matched to the training columns by name.
   A level that was not in the training data must behave as it does in the C interface; do not invent a rule.
4. sigma^2 draws, split counts and inclusion proportions, interaction counts, convergence, feature names, the numbers of trees and draws.
5. Save and load (file and bytes), in the engine's format only. The file of a classification holds the labels of its two classes, as text (version 3, `y_levels`; `bart_set_labels()`,
   `bart_num_labels()`, `bart_label()`), that of the class coded 1 first. Give a model its labels where it is made: those of the response after every fit (cross-validation
   and replicates too), so that they are saved, and those of the engine after loading, so that predicted classes, summaries and errors need none from the user. A label's
   text is what R prints of the level (`1` for 1.0), in UTF-8; after loading they are texts, as for multiclass models. Loading, or a function that names the classes of a loaded
   model, takes labels for files without them (versions 1 and 2: of 2.2, or written on request); for a file with labels these must be the same in the same order, which
   gives them their types back (numbers, booleans), and any others, also the same two in the other order, are the engine's error. A model without labels is saved without
   them, with the bytes of version 2. The version of the file that a user can ask for is by default the one that holds all of the model (0 in C). Write no files
   beside the model; every package does it the same way, so a model saved in one language means the same in every other. (Stata alone writes a small file beside it, with the
   values that value labels stand for and the roles of its variables.)
6. Cross-validation over a grid, the permutation test, variable selection.
7. The plots of the R package, by one function each: `pd_plot` gives the values and, unless its option `plot` is off, the figure; `plot_convergence_diagnostics` the four figures; `plot_y_vs_yhat`. Python, MATLAB, Julia and Stata draw them with the language's own graphics, with R's content, titles and colors. The other languages return an
   image in the language's native form, which users save with its image tools: the shared renderer (`bart_plot_*()` in `c/bart.h`, `cpp/bart_plot.hpp`) draws the pixels.
8. Errors as the language's own exceptions or error values, with the engine's message. Ctrl+C, a cancel token or a flag stops any long call where
   the language allows it. Models are freed by the garbage collector or a destructor and, where usual, by an explicit close.

9. The models built on the existing fits (2.3.0; counts 2.4.0; `cpp/bart_wrapper_models.hpp`, or `bart_fit_causal()`, `bart_fit_events()`, `bart_fit_recurrent()`,
   `bart_fit_hurdle()`, `bart_fit_count()` and `bart_wrapper_*()` in `c/bart.h`): causal effects, survival and competing risks (one fit, by the number of event codes; name
   both as R does: `causal`, `survival`, `competing_risks`, `recurrent`, `hurdle`, `count`), recurrent events, hurdle models, and counts (Poisson or negative
   binomial, with the exposures). Each takes the covariates as data
   (item 2), the response(s), every option of item 1 and those of `bart_wrapper_options` (`sparse_covariates_only` of causal effects: pass `sparse` on as given or not given, as the engine
   refuses it only with `sparse` off); each gives what R's `print()` / `$estimates` give
   (`bart_wrapper_summary()`), what only fitting gives (`bart_wrapper_fit_results()`), and its predictions (causal effects at new rows; survival
   curves, RMST and median survival, and the hazard ratio; recurrent events with new histories; hurdle predictions; expected counts with the intervals of new counts, `bart_wrapper_count()`, whose exposure is 1 when
   none is given). Results are named arrays: read
   them once, by name, into the language's own types (a data frame or table where the language has one, else a record of arrays), and keep R's names
   where R has them. Save and load as for item 5: version 3 of the file, which R also reads; loading any file first asks `bart_kind_of()`, so that one
   `bart_machine_load` of the package returns the right kind of model. The text of R's `print()` (`bart_wrapper_summary_text()`) is `summary`, and what printing the model shows;
   the numbers (`bart_wrapper_summary()`) are `summary_values`.

10. Multiclass classification (`bart::Multiclass`, `bart_fit_multiclass()` and `bart_multiclass_*()`): a response with more than two class labels makes a
    multiclass model, as in R, with the method (`sequential`, `probit_independent`, the default, `probit` or, since 2.4.0, `logit`), class order and reference class as options. It gives the class
    probabilities (means and draws), their credible intervals, the predicted class, the in-sample errors, and the text of R's `summary()` (`bart_multiclass_summary()`). Partial
    dependence, variable importance (by forest and their mean) and the permutation test of covariates by the Brier score, as R's (`bart_multiclass_partial_dependence()`,
    `bart_multiclass_inclusion()`, `bart_multiclass_permutation_test()`), with their plots. The file stores the class
    labels.

11. R's messages and warnings, behind an option `verbose` that is off by default, on fitting (every kind of model), `bart_machine_cv`, `predict` and its relatives
    for new data, and variable selection. The texts come from the engine and are not written again: `bart_fit_messages()`, `bart_multiclass_fit_messages()`,
    `bart_cv_messages()`, `bart_multiclass_cv_messages()` (messages, to standard output or what the language prints to), `bart_permutations_warning()` and
    `bart_*new_data_warning()` (warnings, by the language's own warnings where it has them, else to standard error; an empty text is no warning). For
    classification the target level is the label whose probability is predicted. Missing values that a model does not take stay an error (R drops the rows).
    `bart_machine_cv` prints the settings before they are tried, then the chosen one, then the fit messages of the model that is built with it (R's order). The models of items 14 and 15 have
    `bart_extended_fit_messages()` and `bart_bcf_fit_messages()`. The models built on the fits (item 9) print nothing when they are fitted, as in R, and take the option for
    the warnings about new data.

    Not behind `verbose`, always: `bart_wrapper_fit_warning()` and `bart_bcf_fit_warning()` after every fit of a causal, survival, competing risks or recurrent events model or a causal forest (in the
    background: when the model is there), not after loading. A covariate with the name of a column that the model adds is renamed in the trees by the engine; a binding does not check names itself,
    and matches new data by the name that the user gave. In interaction constraints that name is the covariate; the added column is then given by its number.

    Nor, in Python, Julia, MATLAB and Stata, whose users work interactively as R's do: `bart_unreliable_means_warning()` after `predict`, `k_fold_cv`, a summary with new data
    and the plot of y against its fit (if it takes the model) of a model of log(y) with the mean (item 14; `bart_predict_for_test_data` does not take these models there), by the language's own warning, once per call. It is an exception because such a mean can be wrong by many orders of magnitude. The other languages
    give the text with `verbose`, and always the count, `unreliable_means`, in what `predict` and the list of a summary with new data return. In-sample statistics, the checks with new data and
    `rmse_by_num_trees` are on the scale of log(y): no warning.
12. Cross-validation as in R, by `bart_k_fold_cv()` and `bart_fit_cv()`, not by `bart_cross_validate()`:
    - `k_fold_cv` gives for every point of the grid the out-of-fold predictions and R's errors under R's names in the
      language's casing (L1, L2, rmse, pseudo R^2; or the confusion matrix with the language's labels, the misclassification error, Brier score and log
      loss), the folds, `oos_error` by the chosen `loss_function`, and `best`, the point with the smallest (from 0 or 1 as the language counts).
    - `bart_machine_cv` is R's `bartMachineCV()`: it returns the model of all rows with the best setting, a model like any other, together with the table of the settings
      tried (`cv_stats`, best first), the folds and, of a search, its trials (`cv_trials`). Arguments as R's: `num_trees_cvs`, `k_cvs`, `nu_q_cvs`, `alpha_cvs`,
      `num_cuts_cvs`, `sample_k_cvs`, `sparse_cvs`, `heteroskedastic_cvs`, `k_folds`, `folds_vec`, `loss_function` (brier, log, misclassification; for regression rmse, log_density), `prob_rule_class`, `search` (grid, random, halving, bayesopt), `search_budget`,
      `cv_chain_share`, `share_models`; what is not given has the engine's default. A response of more than two classes goes to `bart_fit_multiclass_cv()`.
    - A regression with `heteroskedastic` (with `num_variance_trees` and `variance_prior_sd`) or with 1 in `heteroskedastic_cvs` goes to `bart_fit_regression_cv()`, whose model is a plain or an extended one,
      whichever kind was chosen, and `k_fold_cv` with `heteroskedastic` to `bart_regression_k_fold_cv()`. With the loss log_density `k_fold_cv` also gives `log_density` and
      `pointwise_log_density`.
    - `var_selection_by_permute_cv` (`bart_select_variables_cv()`): the best rule by name (local, global_max, global_se), the names of
      the features it selects, the errors by fold and rule, the folds.

13. The number of trees that use a feature beside the number of splits (`type = "trees"` of `get_var_counts_over_chain` and `get_var_props_over_chain`:
    `bart_inclusion_counts()`, `bart_inclusion_shares()`), the split probabilities of the sparse prior and the draws of their concentration
    (`bart_split_probabilities()`, `bart_split_concentrations()`; an error if the model has none), `get_projection_weights` with `regression_kludge` (it needs the
    response of the training data; `bart_scaled_projection_weights()`), and the convergence diagnostics of multiclass models with their printed text.

14. The models whose sampler does more than the trees (`bart_fit_extended()`, `bart_fit_ordinal()`, `bart_extended_*()` in `c/bart.h`; `bart::ExtendedModel` in
    `cpp/bart_extended_models.hpp`): options `linear_covariates` (names), `random_intercepts` (a name), `censored` (a flag per row: right censored) or `y_upper`,
    `heteroskedastic`, `num_variance_trees`, `variance_prior_sd` (an error if it is not its default, 1.5, and no model is heteroskedastic), and an ordinal response with `ordinal_link` (probit, cloglog) on the function that fits, or on one of its own
    (`bart_machine_extended`, `bart_machine_ordinal`) where the language's types ask for it. An ordinal response is the language's ordered factor where it has one, else the labels in
    order are given. The model gives predictions, credible and (regression) prediction intervals, the posterior of the noise's standard deviation (`bart_machine_get_sd_posterior`), the class
    probabilities and classes (ordinal), all with their draws on request; `get_linear_part`, `get_cutpoints`, `bart_machine_aft_survival`;
    `bart_machine_convergence_diagnostics` of the whole model (`bart_extended_convergence_diagnostics()`), whose f(x) has the linear part and the intercepts, not of its trees alone;
    its trees as a plain model; save and load (one `bart_machine_load` for every kind of file, by `bart_kind_of()`); R's `summary()` text; the warning of item 11.
    The common option `response_transform` ("none" or "log") makes a model of log(y) of this kind too, alone or with the other parts but censoring. Its predictions, their draws and intervals are on
    the scale of y and all else on that of log(y); an accessor says so (`bart_extended_is_log_response()`). `k_fold_cv` takes the option, and `bart_machine_cv` gives such a model
    (`bart_fit_extended_cv()`), by a function of its own (`bart_machine_extended_cv`) where the type of the model must be known when the program is compiled. Whatever else takes the options refuses it.
    **What the prediction is of the posterior draws**: `summarize_posterior_via` of `predict`, `bart_predict_for_test_data` and `k_fold_cv`, in every language: `mean` (the default), `median` or `mode`, for a regression of any kind
    (of a quantile, of the draws of the quantile; of a model of log(y), of those of E(y | x) on the scale of y). Classification, multiclass and ordinal models refuse the other two. The engine computes them: `bart_predict_via()`, `bart_extended_predict_via()`,
    whose `y_hat` is the prediction while `mean` stays the mean, and `bart_k_fold_cv_via()`, whose errors are those of the predictions; a binding only passes the name on. Java, Go and Rust have overloads or functions that end in `via` for it. For a model of log(y)
    with the mean the results have `unreliable_means`, the number of rows whose mean a few extreme draws rule (R counts the same and always warns), also those of `bart_extended_held_out_errors()`; the text of `bart_unreliable_means_warning()` is a
    warning, once per call: always in Python, Julia, MATLAB and Stata, with `verbose` in the other languages, whose `k_fold_cv` takes `verbose` for this alone (item 11). A test of a binding compares with `reference/posterior_summary/`.
    The common option `quantile` (a probability strictly between 0 and 1; NaN in C: none) makes a regression of that quantile of y, alone or with a linear part and random intercepts; the other
    parts, `response_transform = "log"` and `num_warm_start` are refused, with R's words. The default of `k` is then 5 instead of 2, and a `k` that the user gives always wins, also a `k` of 2:
    the engine cannot tell, so a binding must keep apart "not given" and "2" (`k` NaN in `bart_options`, which is its default; `bart::default_k()` in C++). The predictions, their draws and
    credible intervals are of the quantile; there are no prediction intervals and no standard deviation of the noise, and asking for them is an error that says how to get an interval from two
    models. The errors are the mean check loss, the pseudo R^1 and the share of the y at most their prediction (`check_loss`, `PseudoR1`, `share_below`: `bart_quantile_errors()`) in the
    place of L1, L2, rmse and pseudo R^2: of the fit, of `bart_predict_for_test_data`, of the lists of `summary` and `glance`, and of `k_fold_cv`, whose `oos_error` is the check loss.
    An accessor gives the quantile (`bart_extended_quantile()`). Whatever else takes the options refuses it. A test of a binding compares with `reference/quantile/` and tests the default of `k`.
    The common options `nonparametric_errors` and `error_prior` (R's parts by name; what is not given is the engine's) make a regression whose errors are a Dirichlet-process mixture of
    normals, with `linear_covariates` or without, of this kind too: its prediction intervals are those of the mixture, `get_error_density` (`bart_extended_error_density()`) gives the
    density, and the variance of the errors is where sigma^2 is otherwise. Whatever else takes the options refuses them.
    An ordinal model also has `pd_plot` (the probability of every level and the latent mean; also for a linear covariate), and `k_fold_cv`, `bart_machine_cv`, `cov_importance_test`,
    `investigate_var_importance`, `interaction_investigator`, `var_selection_by_permute` and `var_selection_by_permute_cv` take an ordinal response, given as for the fit
    (`bart_ordinal_*()` and `bart_fit_ordinal_cv()` in `c/bart.h`). Their default loss is the ranked probability score.

15. Bayesian causal forests (`bart_fit_bcf()`, `bart_bcf_*()`; `bart::BcfModel`), named `bcf` as in R's `bart_machine_bcf()`: the options of mu with the defaults of
    `bart_bcf_options_default()`, those of the effect forest, given or estimated propensity scores, the overlap options; the draws of the average effect, the
    estimates of ATE, ATT and ATC, the effects at the training rows and at new rows (`bcf_effects`), save and load, R's `print()` text. The option `impute` (default
    true): missing values of the covariates, also of new rows, are predicted from the other covariates by the engine; a binding hands them over as missing and refuses nothing itself.

16. The assumptions about the noise, as methods of the plain model with R's names: `check_assumption_homoskedasticity`, `check_assumption_independence` and
    `check_assumption_error_normality` (the last also of a regression with additions to the sampler; `bart_check_*()`). Each gives a table with a row per test under R's column names, and the residuals
    tested. They need a regression fitted in this process, and the first its training data. The check of normality draws R's QQ plot and that of constant variance the residuals that were
    tested against their fitted values or y (`hetero_plot`), the out-of-fold ones with `residuals = "out_of_fold"`, as R does with `plot = TRUE`: an option `plot`, on by default; where a figure is a value, it is `figure` of the result. The tests are the same with it on or off, and a missing drawing
    package is a warning, not an error.

17. The numbers of R's `summary()` as `summary_values` (`bart_summary_values()` and its relatives for the extended and multiclass models), `tidy` and `glance` as R's
    methods for the generics of broom (`bart.h` says how they are made of it), `tidy` and `augment` of a causal model and of a causal forest (whose ATE is that of `averaged_ate_draws`), and `bart_machine_build_info`. What R leaves out of the list, or gives as `NA`, is the
    language's missing value or not there. `rhat` is the largest split R-hat of f(x) at 50 training rows, for which a fitted model keeps those rows: the same number as the largest over f(x) of
    `bart_machine_convergence_diagnostics` with its defaults, with the linear part and the random intercepts if the model has them. It is NaN for a loaded model, and the text says why.
    `sampling_error` is that of the mean prediction from the same draws, as a share of the variance of the response; also NaN with one chain or a censored response. `summary` and `summary_values` take test data, `new_data` and `new_y` (one value of a
    type of its own where the language has no optional arguments), and then have R's held-out errors, by `bart_held_out_errors()` and its relatives and `bart_summary_with_held_out()`.

18. Models that are built in the background (2.4.0; `bart::ModelBuild` in `cpp/bart_build.hpp`; `bart_fit_start()` and the other functions of `c/bart.h` that end in `_start`, and `bart_build_*()`):
    every kind of model, and the cross-validation of `bart_machine_cv`, whose build gives what `bart_machine_cv` returns (`bart_build_stats()` has its statistics). One handle serves all; `bart_build_kind()` says
    which function gives the model. `wait` goes with every function that builds a model, but not with those that return errors or tests (`k_fold_cv`, `cov_importance_test`, ...). The handle has R's class name, `BartMachineBuild`, and `bart_machine_progress`, `bart_machine_stop` and
    `bart_machine_wait` as methods (functions in Julia, Erlang and Stata). The thread is the engine's and never calls the language: it takes no progress function, stop flag or cancel token, which are refused where the
    types allow them. The start gives wrong arguments as errors, and has a copy of the data. Progress is a record of what `bart_build_progress()` names (which may name more later: read by name). With several models that belong together `iterations` is chains x models, `num_iterations` has a number per model and `models` their names; a
    cross-validation has `cross_validated`. The option `convergence` of `bart_machine_progress`, on by default as in R, also gives the convergence of the draws so far and the sampling error of the mean
    prediction, by `bart_build_progress_convergence()`: only plain, extended and ordinal models have them. Printing the handle shows them too. It can take a second or two: a loop that polls turns it off. R's
    text of it (`bart_build_text()`) is what printing the handle shows. The option `verbose` of progress and stop, off by default, prints what R prints. That a build failed, which R's
    `bart_machine_progress()` warns of, is a field of the record, `failed`; `bart_machine_wait` gives the error. Waiting gives the same model every time, lets the language's other threads or tasks
    run, and can be ended as a fit can, which does not end the build. Dropping the handle gives the build up: `bart_build_free()` does not wait for the thread, so that a finalizer may call it. A library that
    is unloaded before the program ends calls `ModelBuild::end_all()` first. A stop keeps the draws, whereas the progress functions and flags of item 1 give a fit up. After a stop all
    forests of a model have the same draws; a stop while propensity scores are estimated or during a cross-validation is R's error in `bart_machine_wait`, and one after it leaves the scores and the statistics complete.
    `bart_machine_watch(build, time_delay_in_seconds = 5, verbose)`, a method or function beside `bart_machine_progress`, plots sigma^2 (without a single one the number of leaves) of every iteration so far, a line per
    chain, until the build has ended, and gives the progress as of the last plot, which then also has the `draws` (columns `chain`, `iteration`, `sigsq` if there is a single sigma^2, and `num_leaves`: R's data frame;
    Stata stores none). The language's null plots once and returns; in Go, whose durations have none, 0 does, in MATLAB, where `[]` is the default of every option, the option `Once`, and in Stata the option `once`. The
    delay is at least 0.1 seconds. A look is `bart_build_progress_draws()` and, of its results, `bart_plot_build()`; between two looks is `bart_build_wait()` with the delay, so that the end of the build is shown at once and
    a user's interrupt ends the watching, not the build (where other work of the language would wait too, ask in short steps instead). Python, MATLAB and Octave, and Stata draw with their own graphics into one window, which
    they renew. In the others, "live" is a function of the user's, `on_plot`, that gets this progress at every look, with the plot as its `figure` in the form that the language has for figures: to show it in a window, a web
    page or a notebook, or to write a file again and again. It is optional, is called on the caller's thread (JavaScript awaits it), not at a look before the first iteration, when there is no figure, and ends the watching, not
    the build, if it returns false, in the form that this has for the progress function of a fit (`ControlFlow::Break` in Rust; in Go an error, which the watching returns too). The result has the last `figure` too. Where a
    progress is plain values that can be compared, all this is a type around it (`WatchedProgress` in Rust and Swift). The kinds of model without a convergence show no draws: R's error, which `bart_plot_build()` gives. A failed
    build is no error here: `failed`, as from `bart_machine_progress`.
    WebAssembly has no threads (`bart_build_supported()` is 0): JavaScript has all this in Node only, and in a browser `wait: false` is an error that says so.

Look out for: the numbers of a table are not copied by the C interface, so they must be pinned or kept alive until the table is freed; `bart_last_error()`
belongs to the thread; no exception may leave a callback into C; matrices are column-major.

## The checks of models

R's seven functions of 2.4.0 that check a fitted model, and `print()` of their results. Everything R decides is in the shared layer (`cpp/bart_model_checks.hpp`, `bart_check_*()` in `c/bart.h`): which
numbers go with which model, the folds, the defaults, the refusals and R's words for them, the tables, the text and the figures. A language passes the arguments and shapes what comes back; it checks no
argument itself but what it needs for the conversion, and computes nothing.

| R | C | arguments besides the model, with R's defaults |
|---|---|---|
| `check_calibration` | `bart_check_calibration` | `new_data`, `new_y`, `new_exposure`, `new_y_upper`, `k_folds` 5, `folds_vec`, `num_bins` 10, `num_groups` 4, `coverage_level` 0.9, `conf_level` 0.95, `seed`, `plot` true, `verbose` false |
| `log_predictive_density` | `bart_log_predictive_density` | `new_data`, `new_y`, `new_exposure`, `new_y_upper`, `k_folds` 5, `folds_vec`, `seed`, `verbose` false |
| `check_posterior_predictive` | `bart_check_posterior_predictive`, `bart_finish_posterior_predictive` | `statistics`, `predictions` "in_sample" (or "out_of_fold"), `k_folds` 5, `folds_vec`, `num_draws` 1000, `conf_level` 0.95, `seed`, `plot` true, `verbose` false |
| `check_survival_predictions` | `bart_check_survival_predictions` | `new_data`, `new_time`, `new_event`, `times`, `num_groups` 3, `log_scale` true, `k_folds` 5, `folds_vec`, `conf_level` 0.95, `seed`, `plot` true, `verbose` false |
| `check_causal_assumptions` | `bart_check_causal_assumptions` | `estimand` "ATE" (or "ATT", "ATC"), `propensity` (scores, or "model"), `k_folds` 5, `folds_vec`, `conf_level` that of the model, `seed`, `plot` true |
| `check_systematic_error_regions` | `bart_check_systematic_error_regions` | `new_data`, `new_y`, `new_exposure`, `search_in`, `max_depth` 2, `min_size`, `num_sign_flips` 199, `k_folds` 5, `folds_vec`, `conf_level` 0.95, `seed`, `plot` true, `verbose` false |
| `check_extrapolation` | `bart_check_extrapolation` | `new_data` (needed), `plot` true |
| `print.bartMachine_check` | `bart_check_text` | `digits` 3 |

**The call.** All take the same arguments: the kind of the pointer (`BART_OF_MODEL`, ...), the model, the table it was fitted to, one struct `bart_check_options`, the threads, progress, and the results.
Fill the struct with `bart_check_options_default()` and set only what the user gave, so that the defaults stay the engine's. What each kind of model is refused for comes back as `BART_INVALID` with R's message.

- `training`: the table of the fit, with the linear covariates and the random intercepts (causal, survival, counts, hurdle: the covariates). The model keeps the rest (the response, settings, exposures, censoring).
  Pass it whenever the package has it. A loaded model has none: pass NULL and leave the refusal to the engine; new data still work with `check_calibration`, `log_predictive_density`,
  `check_systematic_error_regions` and `check_survival_predictions`.
- `new_y`: numbers; of a classification 1 for the class whose probability is predicted, else 0; of an ordinal or multiclass model the level's number from 0. Codes come from the labels, as for the held-out errors
  of `summary`; a label that the model does not have is the language's error, `new_y has levels the model was not trained on: <labels>.`
- `propensity` = "model" is `model_propensity` 1; scores go into `propensity`. `estimand` is 0, 1, 2 and `predictions` = "out_of_fold" is `out_of_fold` 1; another text is the language's error.
- `num_groups` is 3 for `check_survival_predictions` and 4 for `check_calibration`; -1 in C, not given, is the one of the function.
- `k_folds` may be infinite (leave-one-out). `folds_vec` is of any numbers, one per training row, and `seed` not given leaves `has_seed` 0.
- `verbose` prints progress: a language gives its progress function, if it has one, or accepts and ignores it.
- `search_in` is any table with a row per record; its columns need not be the model's.

**The results** are one object per call, with R's names. A result `<table>.<column>` is a column of a table, in R's order; the table called `table` is the data frame that R returns, and the others are R's attributes
or list elements of that name. So one generic conversion does for all seven: split the names at the first point, take a column of texts where `bart_results_num_texts()` is above 0, make each table what the
language calls a data frame (or a record of arrays), and keep the rest as vectors and matrices (column-major).

| Function | Tables | Besides |
|---|---|---|
| `check_calibration`, classes | `table`: `level`, `test`, `statistic`, `df`, `p_value`, `n`; `bins`: `level`, `predicted`, `observed`, `lower`, `upper`, `n` | `calibration_error` (one per `shown_levels`), `p_hat` (records x `levels`) |
| `check_calibration`, others | `table`: as above without `level`; `histogram`: `from`, `to`, `density`, `lower`, `upper`; `coverage`: `level`, `coverage`, `lower`, `upper` (99 rows); `coverage_by_prediction`: `from`, `to`, `n`, `coverage`, `lower`, `upper` (`num_groups` rows, fewer where predictions are equal) | `pit` (records), `coverage_level` |
| `log_predictive_density` | `table`: `log_density`, `se`, `mean`, `n` (one row) | `pointwise` (records) |
| `check_posterior_predictive` | `table`: `statistic`, `observed`, `mean`, `lower`, `upper`, `p_value`, `num_draws` | `replicated` (sets x statistics) |
| `check_survival_predictions` | `summary`: `measure`, `estimate`, `lower`, `upper`; `risk_groups`: `group`, `n`, `observed`, `expected`, `statistic`, `p_value`; `brier`: `time`, `brier`, `brier_km`, `scaled_brier`; `curves`: `group`, `time`, `predicted`, `observed`, `lower`, `upper`, `at_risk` | `survival` (subjects x times), `title` |
| `check_causal_assumptions` | `overlap`: `arm`, `n`, `effective_n`, `min`, `median`, `max`, `outside`, `flagged`; `balance`: `covariate`, `mean_treated`, `mean_control`, `difference`, `weighted_difference`, `variance_ratio`, `weighted_variance_ratio`; `sensitivity`: `estimand`, `estimate`, `lower`, `upper`, `bias_estimate`, `bias_interval`, `strength_estimate`, `strength_interval`; `benchmarks`: `covariate`, `difference`, `effect`, `bias` | `propensity`, `weights` (units), `title` |
| `check_systematic_error_regions` | `table`: `region`, `n`, `mean_error`, `lower`, `upper`, `statistic`, `p_value`, `share_of_mse` | `errors`, `region_of_record` (from 1) |
| `check_extrapolation` | `table`: `dissimilarity`, `flagged`, `nearest`, `outside` | `threshold`, `training`, `weights` (per name in `features`) |

`folds` (one per training row, from 1) is there where folds were used, but, as in R, not of `check_posterior_predictive` and `check_causal_assumptions`. NaN is the language's missing value; `flagged` of extrapolation is a truth value or missing. Regions, folds and `nearest` count from 1 in C;
a language that counts from 0 gives `nearest`, which is an index of a row, in its own way and says so, and leaves the numbers of folds and regions as they are. What else the results have (`check`, `conf_level`, `shown_levels`,
`treatment`, `sd_y`, `propensity_source`, `estimand`) is for the text and the figures, and need not be offered.

**The result object** has the tables and arrays as members with these names in the language's case style, its text, and its figures.
- The text is `bart_check_text(results, digits)`, with digits 0 for R's default: for survival and causal checks what `print.bartMachine_check()` prints, for the others the data frame as R prints it. It is what printing or
  converting the object to text gives, and a method where the language has no such protocol.
- The figures are `bart_plot_check(results, 0 ...)`, their number `bart_num_check_figures()`; survival `brier`, `risk_groups`; causal `overlap`, `balance`, `sensitivity`, in this order. They are drawn with
  `plot` on, as items 7 and 16 say: by the language's own graphics from the JSON, or as `figure` (one) or `figures` (by these names) of the result.
- Python, MATLAB, Julia and Stata draw from the JSON themselves and have to learn its new keys (`plot/README.md`): of a panel `y_categories` (labels of a discrete y axis, from below, with line breaks) and `y_absolute`
  (numbers without their sign); the layer type `texts` with `labels`, centered above the points; of a legend's entry `dashed` and the shape `none`. They are absent where not used, so read them with a default. A dashed `line`
  has many short pieces: draw it as one path, or it looks solid.
- R's panels side by side are one above the other here, and the "unweighted" marks of the balance are open circles (R: triangles for "weighted"). Give figures of several panels about 230 pixels of height per panel.
- Both read the C results, so make them before these are freed, or keep the handle in the object and free it with it. The second lets the user ask for other digits or draw later, and is the better one.

**Errors.** The engine makes them all but three, and with R's words where R has its own: a wrong kind of model, a loaded model without training data, folds, levels, lengths and ranges are `BART_INVALID`
(the message from `bart_last_error()`), a progress function that asks to stop is `BART_INTERRUPTED`. The language's own three are a label the model does not have, an unknown text for `estimand`, `predictions` or `propensity`,
and a user's statistic that does not return one number. The kinds that are refused:

| Function | Refuses |
|---|---|
| `check_calibration`, `log_predictive_density` | quantile, survival and causal models |
| `check_posterior_predictive` | these, classes of every kind and censored responses |
| `check_systematic_error_regions` | these but binary classes, i.e. quantile, survival, causal, ordinal, multiclass and censored ones (the last take new data) |
| `check_survival_predictions` | all but `bart_fit_events()` with one type of event and regressions with censoring; interval-censored training data |
| `check_causal_assumptions` | all but causal models and `bcf` |
| `check_extrapolation` | counts, hurdle, survival and causal models |

`new_y_upper` is taken by a censored model, also by one that was loaded from a file.

**A user's own statistics** (`statistics` of `check_posterior_predictive`: names, functions, or both, with or without names). The engine never calls back. Give `statistics` a name for a built-in one and NULL for a function, and
`statistic_names` the user's names or NULL (the engine makes R's names of the rest). If one is NULL, the results are not finished: they have `y`, the responses, and `replicates`, records x sets. Apply each function, in order, to `y`
and to every column of `replicates`, and give the values to `bart_finish_posterior_predictive()`, which makes the results that a call without functions gives. A function that does not return one number is the
language's error: `The statistic "<name>" must return one number for a vector of responses.` (the names are in `statistics`); a NaN is the engine's.

**Names** by the rule above: `check_calibration`, `checkCalibration`, `CheckCalibration`, and so on, methods or functions like `check_assumption_homoskedasticity`. In Stata they are subcommands of a command, as
`check_assumption` is, where 32 characters do not hold the name. They are of every kind of model that the table of `bart.h` lists: plain, extended, ordinal, multiclass, count, hurdle, survival, causal and `bcf`
(R's `bart_machine_causal(method = "bcf")`; its own `bart_machine_bcf()` has no such check).

**Tests.** `reference/diagnostics/` (its script's header says what is in it) against the package's own functions, with `==`: one model of each kind per function and the printed texts are enough, since
`cpp_tests/test_model_checks.py` compares all of it with the shared layer; copy the arguments from there. Also a loaded model's refusal, and a statistic of the user's (`predictive.functions`).

## Tests

The package's own test tool runs them. They include: both reference models (`reference/README.md`), bit for bit, with no tolerance; that `model.bart` loads and predicts the same,
and so do `model_v1.bart` (the version 1 file of 2.2) and `classification/model_v2.bart` (without labels); that saving gives the same bytes (`model.bart`), and without labels those of
`model_v2.bart`; that labels that contradict the file, and damaged ones (one, three, two equal, not UTF-8), are errors; the five models of
`reference/wrappers/` and the three of `reference/multiclass/` (fitted: the same bytes; loaded: every number of the predictions file, exactly; both: the
printed summary of `summary_*.txt`, the build time masked); the results of `reference/studies/` for items 11 to 13
(exactly, the scaled weights to 1e-10), and those of `reference/extended/` for items 14 and 15 (exactly, the files' bytes included); those of `reference/ordinal/` for the functions that build many models, given an ordinal response (exactly); those of `reference/dpm/` for nonparametric errors (exactly, the files' bytes included); those of `reference/checks/` for items 16 and 17 (exactly, but the
Shapiro-Wilk and t-tests, which R computes itself, to 1e-9); 1 and 4 threads give the same (but variable selection for classification, by permutation and by cross-validation, where, as in R, the selecting models have one chain per thread); for item 18 that the bytes are those of the fit that waits, that a stopped model has the bytes of a run with its number of samples, an error after a stop in the burn-in, and handles
dropped while they run; every function of the list at least once; errors (a bad option, the wrong columns, a missing value without
`use_missing_data`); stopping a fit; using a model after it is closed, where the language can close one (in Rust the compiler forbids it: a `compile_fail` doc test; Swift's ownership makes it impossible; Erlang has no close).

## The guide

Each package has the long document that its community expects, the counterpart of R's vignette: what BART is in a few sentences, installing, a worked regression with
intervals and checks of convergence, classification, missing values, variable importance and selection, cross-validation, partial dependence, saving and sharing models with other
languages, speed and threads, and how to cite. Every code block has been run and its output is real, or the text says that it has not been run.

| Language | Guide |
|---|---|
| Python | Sphinx documentation and a Jupyter notebook |
| JavaScript | README, TypeDoc API pages from the `.d.ts`, and a browser example |
| MATLAB | `GettingStarted.m` in publishing markup, `Contents.m`, help text of each function |
| Julia | Documenter.jl site |
| Java | Javadoc with `package-info.java`, and a user guide |
| Ruby | YARD documentation and a guide |
| C# | XML documentation and a DocFX article |
| Rust | rustdoc, with tested examples |
| Go | package documentation (`doc.go`) and testable `Example` functions |
| PHP | a `docs/` folder and PHPDoc |
| Stata | help files (`.sthlp`) and an example do-file |
| Erlang | HexDocs (EDoc or ex_doc) with a guide |
| Swift | DocC, with an article as the guide |

## Honesty

`<language>/TESTED.md` says what was run, where and with which versions, and what was not. Nothing is called tested that was not run.
