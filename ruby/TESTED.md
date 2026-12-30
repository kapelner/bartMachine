# What was tested

Nothing here is called tested that was not run. Last run: 2026-12-30.

## The checks of fitted models, 2026-12-30

Not on this machine: on GitHub's CI, run 52673896434 of `languages.yml` (branch `diagnostics-languages` at 464a5661, Ruby 4.0.10): Linux x86-64 and macOS arm64 **212 runs, 144695 assertions, 0 failures, 0 errors, 1 skip**;
Windows 212 runs, 144693 assertions, 0 failures, 0 errors, 2 skips. New: `test/test_model_checks.rb` compares the seven checks (`check_calibration` ... `log_predictive_density`) of the kinds of models that they are
for with `bindings/reference/diagnostics` (what R gives): every number with `==`, and R's printed texts line for line (of the multiclass model with its labels as the numbers 0, 1 and 2, because the package sorts
labels). Also statistics that are lambdas, models that were loaded, refusals, stopping by `progress`, one thread against two, and the figures.
`bundle exec rake guide` ran the guide from start to end on Linux (WSL 2); its outputs and images are what that run gave.

## The trees drawn to files, 2026-12-23

**The trees drawn to files** (`print_tree_illustrations`, 2026-12-23), `scripts/dev/run test-lang ruby` (all tests passed): `test_checks.rb` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

## Many ordinal models, 2026-12-23

`scripts/dev/run test-lang ruby` (a copy of the tree of branch `ordinal-parity`, Ruby 4.0.0, g++ 15 with OpenMP): **ok**, 166 runs with 65169 assertions, no failure, 1 skipped, and the program of
`skills/bartmachine/references/recipes_ruby.md` ran to its end. New: `test/test_ordinal.rb` compares cross-validation, the grid and the three searches, the covariate test,
partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without additions, with a linear covariate
and random intercepts, and with the cloglog link; every number with `==`. Also refusals.

## R's names for the functions and their arguments (2026-12-23)

Ruby 4.0.0, Rice 4.12.0, g++ 15 with OpenMP, on Linux (WSL 2), the engine of this tree (branch lang-parity, commit 34c6529). Sections below this one use the names of their time.

- `scripts/dev/run test-lang ruby`: compiled; **150 runs, 54427 assertions, 0 failures, 0 errors, 1 skip**; the 17 blocks of `skills/bartmachine/references/recipes_ruby.md` ran.
- New tests: `bart_predict_for_test_data` (its errors are those of `regression_errors`, `classification_errors` and `errors`), `bart_machine_get_sd_posterior` against `bindings/reference/extended`,
  `pd_plot` with and without its figure, `type:` of the importance, that the homoskedasticity plot shows the residuals that were tested, and that the old names are gone.
- `bundle exec ruby -Ilib guide/build.rb`: the guide ran from start to end; `guide/guide.md` and its images are of that run.
- Not run: the vignette (`guide/vignette.src.md`), whose code still has the old names: it is generated from `bindings/vignette`.

## Run

On Linux x86-64 (Ubuntu 26.04 under WSL2), Ruby 4.0.0, Rice 4.12.0, g++ 15 with OpenMP, minitest 6.1.0, engine 2.2.0:

- `rake compile`, then all of `test/`: **28 runs, 607 assertions, 0 failures, 0 errors, 0 skips**. After `cross_validate` learned lists of points
  (and its test `test_cross_validation_with_a_list_of_points`), all of `test/` again with the same extension: **29 runs, 619 assertions, 0 failures,
  0 errors, 0 skips**.
  - `test_reference.rb`: both reference models of `bindings/reference` fitted with 1 and with 4 threads and compared exactly (`assert_equal` on Floats: predictions,
    credible and prediction intervals, the posterior draws of the first row, the draws of sigma^2, the split counts); the bytes of the fit equal
    `model.bart`; `model.bart` loaded predicts the same and serializes to the same bytes.
  - `test_model.rb`: every function once; that every option changes the model; missing values and unseen levels in new data; levels sorted by bytes; classes;
    `Marshal`; cross-validation, the permutation test, variable selection; errors (a bad option, wrong columns, missing values without
    `use_missing_data`, a damaged file); a progress function that reports, stops, raises and throws; `Timeout`, `Thread#kill`, Ctrl+C (`SIGINT`) and a signal
    with a handler that does not stop the fit; a model used by 8 threads at once.
  - `test_plots.rb`: every figure described and rendered; a decoded PNG file equals the pixels; the numbers behind the plots.
- The gem built with `gem build`, installed from the file into an empty folder (`gem install --local`, which compiles the extension there) and used from it:
  the first prediction of the reference regression came out exactly.
- `ruby -Ilib guide/build.rb`: the guide ran from start to end; its outputs and images are what that run gave.
- `yard doc`: 99% documented, no warnings. Again after the vignette was added to `.yardopts` (YARD 0.9 from a private gem folder): the same, with
  pages for `vignette.md` and `vignette_theory.md` (whether YARD turns the links between them into links of its pages was not looked at).
- **The vignette** (`guide/vignette.md`, the counterpart of R's vignette): `python3 guide/check_vignette.py` (Python 3.14.4, which runs
  `ruby -Ilib guide/build_vignette.rb` and then compares) on 2026-12-18, with 1 thread (`BARTMACHINE_THREADS=1`): built in 6.5 minutes, and every
  number that it records equals the number that R's vignette prints in `bindings/vignette/r_outputs.txt` (all 76 blocks there), to R's printed
  digits: **every number equals R's**. Exceptions in what is compared: the Shapiro-Wilk p values are compared to 3 decimals only, since the gem has no
  Shapiro-Wilk test and the vignette reads the p value from the title of the QQ plot; the p values of the permutation tests of the regression, the
  prices of the partial dependence on `horsepower` and the nine new features of the missing-data model are compared with R's text or with what R
  prints in other blocks, as the check's table says. Its outputs and images are those of that run, except that a sentence of text (no code) was
  edited after it. The build's figures were looked at only in part (the permutation test of `width`).

The tests ran with 1 thread for most fits (the machine was shared; `BARTMACHINE_THREADS`), and with 4 threads where 1 and 4 are compared.

## Multiclass, the models built on the fits, and version 2 of the model file (engine of the 2.3.0 tree)

On 2026-12-18, Ruby 4.0.0, Rice 4.12.0, minitest 6.1.0, g++ 15 with OpenMP, the engine re-vendored from the current tree
(`python3 bindings/vendor.py ruby/ext/bartmachine/engine`) and the extension rebuilt with `rake compile` (its Makefile made again, since the
engine has new source files; one build job), against the reference files regenerated with the defaults of engine 2.3.0:

- `rake test`: **61 runs, 1007 assertions, 0 failures, 0 errors, 0 skips**.
  - `test/test_wrappers.rb` (20 runs): each of the five kinds of `bindings/reference/wrappers` fitted with `data.csv`, `event_times.csv` and
    `options.txt` with 1 and with 4 threads gives the bytes of `<kind>.bart` (by `to_bytes` and by `save`); each file loaded with
    `BartMachine.load` gives every number of `<kind>_predictions.txt` with `assert_equal` on the Floats (no tolerance; `inf` read as
    `Float::INFINITY`), the names in the file's order, and the same with 4 threads; roles, numbers of trees and draws, columns, features,
    `conf_level`, `fit_results`, `estimates`, Marshal; `load` returns the class of each kind and a `Model` for a regression; refusals; wrapper options
    that change the model; progress and stopping; version 1 and 2 of both plain references.
  - `test/test_multiclass.rb` (10 runs): each of the three multiclass methods fitted with 1 and 4 threads gives the bytes of `<method>.bart` and
    the numbers of its `fit.` lines; loaded, every number of `<method>_predictions.txt` (probabilities, draws, intervals) with 1 and 4 threads;
    `fit` with three classes; numbers as classes; class order, reference class, covariances, `predict_class`, `errors`, Marshal, save and load;
    refusals; progress and stopping.
  - `test/test_reference.rb`: also loads `model_v1.bart` of both references and compares every prediction exactly.
  - Earlier the same day the fits differed from the references, made through the C interface with the old defaults; a scratch run giving those
    defaults reproduced all ten files. Reported and fixed in the shared layer.
- `ruby -Ilib guide/build.rb` after the last rebuild: the guide ran from start to end, the new sections included (version 1 and 2 of the file;
  more than two classes; causal effects, survival, competing risks, recurrent events, hurdle, saving and loading one); its outputs are from that run.
- `yard stats`: 99.40% documented (the one undocumented object, `Figure#inspect`, is older).
- **The vignette** against R's outputs of the 2.3.0 tree (`bindings/vignette/r_outputs.txt`, 177 blocks): `python3 guide/check_vignette.py` built `guide/vignette.md` on 1 thread (now with R's section "Models built on the fits": causal effects and the tidy table, survival on `lung` with curves,
  medians, RMST to 365 and the hazard ratio, competing risks, recurrent events, the hurdle model, and prior weights with constraints naming the added
  columns and missing values) and compared **90 numbers: 89 equal R's, 1 differs**. The one is a number of R's *text*, not of its outputs: the
  prices of the partial dependence on horsepower, which R's vignette still states as $9,570 and $11,320 while the model of this tree gives 9,394 and
  11,577 (R's prose was not regenerated). Not compared, and said so in the text: R's example of saving a model (it fits the data of R's subsection on
  Bayesian causal forests, which R draws and the repository does not hold), R's iris example of more than two classes (a sample that R draws), and
  R's subsections on the additions to the sampler, which the bindings do not wrap yet.
- Not repeated in this round: `gem build` and the install from the gem file.

## Final R outputs of 2.3.0, the engine's reductions and errors, and arrays of models (2026-12-18)

- Suites after the engine's reductions, errors (`BartMachine.regression_errors`, `classification_errors`), `average_prediction` and `fit_array`
  were added: `rake test`: **66 runs, 1126 assertions, 0 failures, 0 errors, 0 skips**. Among them: `fit_array` of the reference fit with 2 more
  models, averaged, equals `bindings/reference/{regression,classification}/array_predictions.csv` exactly.
- **The vignette** against the final `bindings/vignette/r_outputs.txt` of 2.3.0 (97 blocks): `python3 guide/check_vignette.py` built
  `guide/vignette.md` and compared **95 numbers in 56 blocks: every number equals R's**, with R's "Averaging Several Models" (line 2285), the saved
  model of "Model persistence" (lines 2319 and 2396) and "Interoperability with Other Languages" (line 3373) new. `guide/build.rb` made
  `guide/guide.md` again.

## R's summary() through the engine's bart_summary (2026-12-19)

- `Model#summary(labels: nil, prob_rule: 0.5)` and `to_s` (`puts model`; `inspect` stays one line): `rake test`: **68 runs, 1142 assertions,
  0 failures, 0 errors, 0 skips**; the summary test compares the reference fit (1 thread; labels "1", "0"; `prob_rule: 0.7`) and `model.bart` loaded
  with `bindings/reference/*/summary_*.txt`, the build time masked: equal.
- The vignette prints R's summaries with `model.summary`: `python3 guide/check_vignette.py`: the whole text of blocks 599, 1562, 2544 and 2609 equals
  R's, and **every number equals R's** (73 numbers and 4 summaries). The guide shows `puts model`.

## Argument names of R's 2.1.0 scheme, and reduce made internal (2026-12-19)

After the renames (`conf_level:`, `num_draws_per_row:`, `tree_counts`, `prob_rule:` in `predict_class`; the extension's arguments too) and with
`reduce` moved into the private module `Data` (the test checks that `BartMachine.reduce` is gone), the engine re-vendored (the C struct field is
now `conf_level`) and `ruby/tmp` deleted for a clean build:

- `bundle exec rake test`: **68 runs, 1141 assertions, 0 failures, 0 errors, 1 skip** (`test_matrix`: the gem `matrix` is not installed in this
  Ruby), the reference tests included.
- `python3 guide/check_vignette.py` (`BARTMACHINE_THREADS=4`): **every number equals R's**. `ruby -Ilib guide/build.rb`: the guide ran from start
  to end.

## Convergence diagnostics, the nodes, the linearity test and the early stop (2026-12-22)

With `Model#convergence_diagnostics` (and `ConvergenceDiagnostics#text` / `to_s`), `stop_alpha:` in `permutation_test`, `BartMachine.linearity_test`,
`.ols_residuals`, `.model_matrix`, `Model#leaves`, `#same_leaf`, `#projection_weights`, `#node_table` and the option `keep_leaf_y_avg`, the engine
re-vendored from the tree of commit a170e8b and `ruby/tmp` deleted for a clean build (Ruby 4.0.0, Rice 4.12.0, minitest 6.1.0, `BARTMACHINE_THREADS=4`):

- `bundle exec rake test`: **87 runs, 1431 assertions, 0 failures, 0 errors, 1 skip** (`test_matrix`, as before), the reference tests included.
  - `test_diagnostics.rb` (11 runs), the port of the Python package's `test_diagnostics.py`, against `bindings/reference`: the convergence
    diagnostics of both reference fits and of both `model.bart` loaded, of chosen rows with other thresholds and of a fit of 3 chains with thinning,
    every number with `==` (NaN equal to NaN) and R's text line for line; the OLS residuals and the model matrix; the projection weights (1 and 3
    threads), the counts of `same_leaf` and its first two samples, `same_leaf` equal to what `leaves` implies, the node tables of samples 1 and
    40 with and without the training data and of `model.bart` loaded; the model with `keep_leaf_y_avg` has the reference's bytes; the early stop
    of a permutation test (1 and 3 threads) and the linearity test (1 and 4 threads) with R's fits, permuted fits and p-values; the refusals.
  - `test_model.rb`: `keep_leaf_y_avg` added to the options that do not change the model.
- `ruby -Ilib guide/build.rb`: the guide ran from start to end (with the new blocks of `convergence_diagnostics` and `linearity_test`).

## Messages, cross-validation as in R, the searches, and what else came with them (2026-12-22)

`scripts/dev/run test-lang ruby` (a copy of the tree, Ruby 4.0.0, minitest 6.1.0, g++ 15 with OpenMP): **ok, 117 runs, 0 failures, 0 errors, 1 skip**
(the gem matrix is not installed there), and then the program of `skills/bartmachine/references/recipes_ruby.md`, which ran to its end.

- `test/test_studies.rb` compares every line of `bindings/reference/studies` with `==` (the scaled weights to 1e-10, the texts exactly): the errors
  of `cross_validate`, `fit_cv` on a grid and by the three searches, for three classes too, `select_variables_cv` (with 2 threads for the
  classification, as its result depends on the number of threads, in R too), the counts and shares by trees, the split probabilities and
  concentrations, the convergence of the three multiclass methods; what `verbose:` prints and warns, and that nothing is printed without it;
  refusals; stopping by the progress function.
- Not run: `rake guide`, `rake vignette`, `yard`; of the models built on the fits, only the warning of a causal model.

## Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang ruby`: 154 runs, 0 failures, 1 skip, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

## Not run

- In the vignette: R's `rmse_by_num_trees` with 200 replicates and up to 5,000 trees (the vignette runs the gem's defaults and compares no number),
  and what the gem does not have: R's `bart_machine_convergence_diagnostics` beyond sigma^2, `var_selection_by_permute_cv`, `bartMachineArr`, the
  split probabilities of the sparse prior, the searches of `bartMachineCV` other than a grid; the vignette says so where they would be.

- macOS and Windows; Ruby 3.2 to 3.4; clang; a build without OpenMP (written in `extconf.rb`, with the same results by the engine's design, but not built here).
- `ChunkyPNG::Image` from `Figure#image`: the gem chunky_png was not installed, so only the `BartMachine::Image` branch ran.
- Data frames of the gem rover-df and `Numo::NArray`: accepted through `keys`/`to_h` and `to_a`, tested only with Hash, Array and `Matrix`.
- `gem push`, and installing from RubyGems.org: nothing was published.
- Ractors.

A model that is closed: Ruby frees models with the garbage collector, and the gem has no `close`, so there is no such test.
