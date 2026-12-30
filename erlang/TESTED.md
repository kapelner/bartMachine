# What was run

## The checks of fitted models, 2026-12-30

`scripts/dev/run test-lang erlang` (a copy of the tree of branch `diagnostics-systems`): **all 147 tests passed**, and the 18 blocks of `skills/bartmachine/references/recipes_erlang.md` ran.
New: `test/bartmachine_model_checks_tests.erl` compares every number, text and printed table of `bindings/reference/diagnostics` (what R gives; not those of soft splits, which the package does not
have) with `==`, for each of the seven functions and kind of model; a test fails if a value of the reference was not compared. The reference sorts the classes as low, mid, high and the package by their names, so the
tests call `high` `nigh` and replace it in the printed text. Also: functions of the user as statistics, models from files with new data, R's refusals, a raised stop flag, progress, one thread
against two, and the figures (valid, not looked at). Not tested: that `verbose => true` prints nothing.

## The trees drawn to files, 2026-12-23

**The trees drawn to files** (`print_tree_illustrations`, 2026-12-23), `scripts/dev/run test-lang erlang` (all tests passed): `bartmachine_checks_tests` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

## Models of the logarithm of the response, 2026-12-23

`scripts/dev/run test-lang erlang` (a copy of the tree of branch `log-response`): **all 90 tests passed**, and the recipes ran. New in `bartmachine_extended_tests`:
the files (kind 36), numbers and texts of `of_log` and `of_log_mixed` of `bindings/reference/extended` with `==`, `of_log_cv.txt` (cross-validation and the
cross-validated fit), and what is refused.

## Many ordinal models, 2026-12-23

`scripts/dev/run test-lang erlang` (a copy of the tree of branch `ordinal-parity`, Erlang/OTP 27, rebar3, g++ 15 with OpenMP): **ok**, all 97 tests, and the program of
`skills/bartmachine/references/recipes_erlang.md` ran to its end. New: `test/bartmachine_ordinal_tests.erl` compares cross-validation, the grid and the three searches, the covariate test,
partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without additions, with a linear covariate
and random intercepts, and with the cloglog link; every number with `==`. Also refusals.

## R's names, 2026-12-23

After the functions and options took R's names, `scripts/dev/run test-lang erlang` (a copy of the tree of branch `lang-parity` at 34c6529 with uncommitted changes,
Erlang/OTP, rebar3, g++ 15.2.0 with OpenMP): **all 87 tests passed**, and the 16 blocks of `skills/bartmachine/references/recipes_erlang.md` ran. New in the tests:

- `predict/3`, `predict_class/3`, `bart_machine_get_posterior/3`, `calc_credible_intervals/3`, `summary_values/1` and `bart_machine_load/1` of every kind of model that has them;
- `pd_plot/4,5` with its figure, `plot_convergence_diagnostics/1,2` (also of a model from a file, with the option `plots`), `bart_predict_for_test_data/3,4` (errors equal to
  those of R's summary of the training rows), `bart_machine_get_sd_posterior/2` against `sd_draws`;
- the plot of `check_assumption_homoskedasticity/3` with the residuals that were tested, in-sample and out-of-fold; what a verbose fit of `bart_machine_extended/3` prints of a
  response of integers.

Not run: the vignette, `rebar3 ex_doc`, the hex steps, the Elixir calls. The sections below name the functions as they were called on their days.

## Models with additions to the sampler, causal forests, the checks of the noise and R's summary as numbers, 2026-12-22

`scripts/dev/test_lang.sh erlang` (a copy of the tree of branch `lang-parity`, Erlang/OTP 27, rebar3, g++ 15.2.0 with OpenMP): **ok**, and the program of
`skills/bartmachine/references/recipes_erlang.md` ran to its end. New tests:

- `bartmachine_extended_tests`: every number of `bindings/reference/extended` with `==`, its files byte for byte and its texts: a linear part, random intercepts, censored,
  interval and ordinal responses (both links), heteroskedastic noise, causal forests with estimated and given scores; refusals; stopping.
- `bartmachine_checks_tests`: `bindings/reference/checks`: the three checks of the assumptions (1 and 3 threads, in-sample and out-of-fold residuals), the numbers of
  `summary()`, `glance`, `tidy`, `augment` of a causal model, and what a verbose fit of the extended models prints; with `==`, but the statistics and
  p-values of R's own `shapiro.test()` and `t.test()` (1e-9); the texts include those of an interval response, the cloglog link and
  the options with a message, and nothing is printed without verbose. Also the normality check of a regression with additions to the sampler (its residuals to 1e-12), the plots of
  the normality and homoskedasticity checks (on, off, of out-of-fold residuals, against the response),
  `tidy` of a causal forest that leaves flagged units out, and the importance, the partial dependence and the permutation test (1 and 2 threads) of the three
  multiclass methods with their plots, of a fitted and of a loaded model.

Not run again: the vignette; `rebar3 ex_doc` and the hex steps.

## Messages, cross-validation, the searches, tree counts, split probabilities and multiclass diagnostics, 2026-12-22

Erlang/OTP 27, rebar3, g++ 15.2.0 with OpenMP, on Linux (WSL 2), against the engine of this tree (branch lang-parity, on commit 207b577 with uncommitted
changes in `bindings/`), copied by `bindings/vendor.py`:

| Command | Result |
|---|---|
| `scripts/dev/run test-lang erlang` (`rebar3 compile`, `rebar3 eunit`, then the recipes of `skills/bartmachine/references/recipes_erlang.md` with `file:eval/1`) | all 55 tests passed; the 14 blocks of the recipes ran |

New tests, `bartmachine_studies_tests`, against `bindings/reference/studies` (what R gives), every number compared with `==` (`nan` with `nan`; the scaled weights to 1e-10) and every text exactly:

- `cross_validate/3` (R's errors, folds, `best`; 1 and 3 threads; without `num_chains`), `fit_cv/3` with a grid, with more settings and shorter chains, and
  with the three searches and their trials, the prediction of the chosen model, folds given, refusals, a raised flag, and a fit that the receiver of
  its progress messages stops; `select_variables_cv/3`.
- What `fit/3` and `fit_cv/3` print, for regression, two classes and more, and that they print nothing without `verbose`; the warnings of `logger` about new
  data in every function that predicts, also of the models built on the fits, and about too few permutations.
- `split_counts/2` and `inclusion_proportions/2` by trees, `split_probabilities/1`, `split_concentrations/1`, `projection_weights/4` with `regression_kludge`,
  `convergence_diagnostics/3` of the three kinds of multiclass model, refusals of loaded models.
- `bartmachine_guide_tests` runs the guide's new code.

Not run: `rebar3 ex_doc` and the hex steps, the Elixir calls of the recipes' introduction, other platforms and versions of OTP.

## Convergence diagnostics, the linearity test, early stops, the nodes and the model matrix, 2026-12-22

Same machine and versions (Erlang/OTP 27, rebar3 3.26.0, g++ 15.2.0 with OpenMP), against the engine of this tree at commit a170e8b (branch
v2.3.0), copied again by `python3 bindings/vendor.py erlang/c_src/engine`, as `bart.h` grew. In a compute slot of two threads:

| Command | Result |
|---|---|
| `rebar3 eunit` | all 40 tests passed (`dying_caller_test` among them); the hook built the NIF with `make -C c_src` |

New tests:

- `bartmachine_nodes_tests` (6), every number compared with `==` (`nan` with `nan`), against `bindings/reference`:
  - `convergence_test_` (regression, classification): `convergence_diagnostics/2,3` of both reference fits with R's defaults gives every result of
    `convergence_fit_values.txt` and its `text` that of `convergence_fit.txt`, `converged` 0; regression also the rows 5, 1, 60, 22, 37 with other
    thresholds and `max_rows_shown => 1`, and the fit of 3 chains, `thin => 2`, `dispersed_starts` at 7 rows; `model.bart` loaded with
    `num_rows => 0`; refusals (a row beyond the data, f(x) without the training data, `geweke_frac1 => 0.6`, `rhat_threshold => 0.99`, an unknown
    option).
  - `nodes_test_` (regression, classification) against `nodes/<kind>.txt` (the reference fits with `keep_leaf_y_avg`): `ols_residuals/2`,
    `model_matrix/1,2` (names and numbers; with the model's options its first column is x1), `projection_weights/3` at the first 9 rows and those
    rows among the training rows' weights, `same_leaf/3` summed over the training rows and for samples 1 and 2, `leaves/2` against `same_leaf/3`,
    `node_table/3` of samples 1 and 40 (all 13 columns) and without the training data, a model from bytes (records, leaf values, no `y_avg`, the same
    weights), refusals; regression also `permutation_test/3` of x2 with `stop_alpha => 0.2` and 1 and 3 threads.
  - `stop_after_test`: `permutation_stop_after/2` (undefined, 0, 0.05 of 99, refusing 1.5); `linearity_test_`: `linearity_test/3` of `end_time` of
    `wrappers/data.csv` with `stop_alpha => 0.2` against `nodes/linearity.txt` (residuals, fit, the 7 sign-flip fits done, p-value) with 1 and 4 threads.
- `bartmachine_guide_tests`: the guide's new code (the printed convergence diagnostics, the early stop and the linearity test, the node table,
  projection weights and model matrix) with its numbers.

Not run this time: `rebar3 ex_doc` and the hex steps (this machine's proxy does not let rebar3 fetch their plugins), the vignette's long test.

## The models built on the fits, multiclass classification and the model file of 2.3.0, 2026-12-18

Erlang/OTP 27 (erts 15.2.7.4), rebar3 3.26.0, GNU Make 4.4.1, g++ 15.2.0 with OpenMP; the engine of this tree (branch v2.3.0, which still reports
2.2.0; the defaults of 2.3.0: `sparse` on, `sample_k` for classification only), copied by `python3 bindings/vendor.py erlang/c_src/engine` (now with
`bart_model_file.cpp`, `bart_multiclass.cpp`, `bart_multinomial.cpp` and `cpp/bart_wrapper_models.cpp`) after the references were regenerated with
those defaults. In a compute slot of one thread:

| Command | Result |
|---|---|
| `rebar3 eunit` | 25 of 26 tests passed (15 in `bartmachine_tests`, 2 in `bartmachine_guide_tests`, 5 in `bartmachine_wrappers_tests`, 3 in `bartmachine_multiclass_tests`, 1 in `bartmachine_vignette_tests`); the hook built the NIF with `make -C c_src` |
| `erlc +warnings_as_errors` (through rebar3) | no warnings |

The one failure is `bartmachine_tests:dying_caller_test_/0`, by time only: after 12 fits are killed, the next fit got a dirty CPU scheduler and
finished, but after more than the test's 10 seconds (a separate run measured 18.0 s) while all three compute slots of the machine were busy with
other sessions' work. Nothing in it changed; it was not loosened.

New and changed tests:

- `bartmachine_wrappers_tests` (5) against `bindings/reference/wrappers`: each of the five kinds fitted gives the bytes of `<kind>.bart`, and the
  fit results; causal, competing risks and recurrent with 4 threads give the same bytes and every number of the predictions; each file read with
  `load_any/1` gives every number of `<kind>_predictions.txt` exactly (`=:=`; Python's `1e-05` and `inf` are read exactly), and the same bytes;
  roles, features, columns, summary; `model_v1.bart` of both reference models read, compared and written again as version 2 and, with
  `to_binary/2`, as version 1; refusals (another kind's function, a missing value without `use_missing_data`, a bad coverage, `num_trees = 0`, an
  unknown option, survival with code 2, competing risks without it, wrong lengths, a treatment that is not 0/1, added weights without
  `cov_prior_vec`, an unknown propensity, the wrong columns, an event not in the model); a raised `stop` flag; options that reach the engine,
  progress messages.
- `bartmachine_multiclass_tests` (3) against `bindings/reference/multiclass`: each method fitted with 1 and 4 threads gives the bytes of
  `<method>.bart` and the `fit.*` numbers (and `multiclass_errors/3` the same Brier score); `fit/3` of three classes gives the default method's
  file; each file loaded gives `probabilities.mean`, `probabilities.draws` and `credible_intervals` exactly, labels, class order, reference class,
  covariances (probit); refusals (also the covariances of a sequential model) and a raised `stop` flag.
- `bartmachine_tests`: a response of three classes now makes a multiclass model (with `target` it is still refused); the option test sets `sparse`
  to the opposite of the default; `options.txt` is read with `sparse` and `sample_k`.
- `bartmachine_guide_tests`: the numbers of the guide are those of the 2.3.0 defaults (and `guides/guide.md` with them); `models_test_/0` runs the
  code of the two new sections.

Long calls of the new kinds (fits, predictions) run on dirty CPU schedulers, on a thread of their own, as before.


On 2026-12-18, on one machine: Ubuntu 26.04 (WSL 2) on x86-64, Erlang/OTP 27 (erts 15.2.7.4), rebar3 3.26.0, GNU Make 4.4.1, g++ 15.2.0 with OpenMP,
the engine of bartMachine 2.2.0 (`python3 bindings/vendor.py erlang/c_src/engine`).

| Command | Result |
|---|---|
| `rebar3 eunit` | all 16 tests passed (15 in `bartmachine_tests`, 1 in `bartmachine_guide_tests`); the hook built the NIF with `make -C c_src` |
| `erlc +warnings_as_errors` (through rebar3) | no warnings |

The tests:

- the two reference models of `bindings/reference`: fitted with 1 and with 4 threads; predictions, credible and prediction intervals, the posterior
  draws of row 1, sigma^2 and split counts compared with `=:=` (the files' numbers read with `binary_to_float/1`); the binary of the model equal
  to `model.bart`; the file loaded, compared in the same way and turned into the same binary;
- every function; every option (each changes the saved model); classes (binaries, atoms, `true`/`false`); files and binaries; new data (other
  order, a map, names as atoms and binaries); missing values and unseen levels (a missing level predicts the same whatever levels the new data
  list); cross-validation, permutation test, variable selection, replicate models, RMSE by number of trees; wrong arguments, also those that only
  the NIF refuses (each is `{error, {invalid, _}}`, none an exception);
- progress messages; a flag that stops a fit after 0.2 seconds, stays raised and is lowered; every long function with a raised flag;
- **a caller that dies**: as many fits of 100 million draws as there are dirty CPU schedulers are started and their processes killed; a new fit
  then gets a scheduler and returns within seconds. A flag whose maker dies is raised;
- 4 processes that share a model and read their own errors; 50 models left to the garbage collector;
- plots: each of the 13 figures (18 drawings) as JSON, pixels and PNG, both as the engine writes it and compressed with OTP's `zlib` (whose pixels,
  decompressed, are the engine's); what cannot be drawn is an error;
- `bartmachine_guide_tests`: the code of `guides/guide.md` with the numbers that the guide prints.

## Argument names of R's 2.1.0 scheme, 2026-12-19

`rebar3 eunit`: 33 of 34 passed (`dying_caller_test` by time only, as before). The vignette test with 4 threads: passed, 0 mismatches.

## Version 2.3.0, 2026-12-19

The version is the engine's major.minor (R/DESCRIPTION, written by `scripts/sync_version.py`). `rebar3 eunit`: 33 of 34 passed; `dying_caller_test` failed by time only (over 10 s; it has failed so in the last three full runs and passes alone). The vignette test with 4 threads: passed, 0 mismatches with R.

## R's summary through `bart_summary`, 2026-12-19

`rebar3 eunit`: 33 of 34 tests passed, with `reference_summary_test_` (regression, classification): `summary/1` (classification also
`summary/2` with `classes => {<<"0">>, <<"1">>}, prob_rule => 0.7`) of the fitted reference models (1 thread) and of `model.bart` loaded equal R's
`summary_*.txt`, build time masked; `num_rows/1` 60 and 0. The one failure, twice in the full suite, was `dying_caller_test` by time only (over
10 s while the machine was loaded); alone it passed twice. `BARTMACHINE_VIGNETTE=1 rebar3 eunit --module=bartmachine_vignette_tests` with 4
threads: passed; 44 blocks with R's numbers (48 of R), 0 mismatches. The vignette prints R's summaries with the package's call (R's blocks 599, 1562, 2544 and 2609; the hand-built summary text and the hand-built
confusion matrix of those blocks are gone); those four models leave the chains unset and run on four threads, which is the same model as four chains
and makes the summary say "on 4 cores, 50 trees" as R's. The vignette's check masks `built in [0-9.]+ (secs|mins)` on both sides.
`guides/vignette_tool.py outputs` now also rebuilds doc/ (`rebar3 ex_doc`, which renders the vignette) unless CI is set; here it could not, as the plugin
rebar3_ex_doc is not in the offline Hex cache.

## The vignette against R's final outputs of v2.3.0, 2026-12-18

`BARTMACHINE_VIGNETTE=1 rebar3 eunit --module=bartmachine_vignette_tests`: passed (354 s): its 64 blocks ran, their outputs are the page's
(regenerated with `guides/vignette_tool.py outputs`), and every number printed by the 44 blocks with R's numbers (48 blocks of R) equals R's (0
mismatches). Two figures changed (`cov_test_age`, `pd_glu`). Against the final `bindings/vignette/r_outputs.txt` of v2.3.0 (97 blocks of R, lines 505-3621). The markers were remapped to the new lines by
matching the code (the two blocks that are both `bart_machine`, and the two `curves$median_survival`, in order). New comparisons: the save demo
(R's 2396: the file is 1.29143 MB, as R's, and the loaded model predicts the same), the prediction of the loaded model (2319), which R's vignette
now makes on the same data, and R's new "Interoperability with Other Languages" (3373), mirrored: the first four rows written with 15 significant
digits as `write.csv` writes them, read back and predicted, giving R's four numbers. The averaging block uses `replicates` and gives R's 1.187795.
Prose brought in line with the outputs: the coverages (97.33% and 97.05%), the Shapiro-Wilk test of the cross-validated model (p = 0.049: it just
rejects), the classification grid (50 trees win), the "Yes" error with the threshold 0.7 (12%), the test of `glu` (p about 0.01: significant), the
probability of a zero of the hurdle model (0.74 to 0.18), the RMSE of the single model (1.218). R's own prose still says p = 0.059 for `glu`
(R's output is 0.00990099). In a compute slot of one thread.

Not compared (49 of R's 97 blocks): blocks that print no numbers (setup, fits that print only progress, figures: 505, 548, 580, 851, 911, 1175,
1196, 1283, 1505, 1549, 1616, 1773, 1784, 1897, 2309, 2720, 3548, 3621); blocks that print only names or labels (1665, 1672, 1678, 2342, 2480, 2676);
the linearity test, which needs a least-squares fit (891); `rmse_by_num_trees` over 200 splits (690, about an hour; the function is there, the page does not run it); the cross-validated choice of a
selection rule (1725) and the posterior split probabilities (1845), which the package does not return; the additions to the sampler, not wrapped yet
(2043, 2060, 2083, 2115, 2125, 2165, 2180, 2203, 2216, 2245, 2260, 2978); the iris example of multiclass classification, left out with a sentence
(2789, 2803, 2852, 2865, 2878); bartMan and bartXViz, packages of R (3462, 3485, 3510, 3522).

## The vignette with the 2.3.0 defaults and section 6, 2026-12-18

`BARTMACHINE_VIGNETTE=1 rebar3 eunit --module=bartmachine_vignette_tests`: passed (443 s): its 62 blocks ran, their outputs are the page's, and every
number printed by the 41 blocks with R's numbers equals R's (0 mismatches), section 6's 11 blocks among them. the vignette's section 6 ("Models built on the fits": causal effects with the tidy table, survival on `lung` downloaded and checked by SHA-256
with curves, median, RMST to 365 and the hazard ratio of sex 2 to 1, competing risks, recurrent events, hurdle, and the example of prior weights,
missing values and interaction constraints naming the added columns) was added, a sentence each for the left-out additions to the sampler and the
iris example of multiclass classification, and the markers of R's blocks were remapped to the new lines of the `.Rnw` by matching the code (the two
blocks that are both `bart_machine` in order). Against `bindings/vignette/r_outputs.txt` of the tree with the 2.3.0 defaults (89 blocks of R with
code; the file's bare duplicate headers, a bug of R's runner, are skipped by the check, which takes the header followed by code and outputs). In a
compute slot of one thread.

Changed to follow R's vignette: the informed-prior models turn the sparse prior off (`sparse = FALSE` in R); the classification grid tries only
k = 2 with 50 and 200 trees (R does so when k is drawn); the confusion matrix with the threshold 0.7 is of a model with the default settings, and the
test of `age` uses the cross-validated settings, as R's code does; numbers are printed as R formats them (a vector with common decimals, matrix
columns with common decimals). Not compared: R's block 2263, which predicts with a model that R's vignette builds on the data of its example of
Bayesian causal forests (drawn in R, not in `data/`); the text says so. The prose numbers outside section 6 were not updated, as R's outputs will be
regenerated once more.
Figures redrawn.

## The vignette (guides/vignette.md)

Run on 2026-12-18 with the same versions, against the engine of this tree as `bindings/vendor.py` copied it that day (the engine's sources were being
changed by other sessions, so this is the state of that hour):
`BARTMACHINE_VIGNETTE=1 rebar3 eunit` through the compute slot: `bartmachine_vignette_tests` passed (161 s; every one of its 50 blocks ran, its
output equals the page's, and every number printed by the 31 blocks that print numbers equals the next number of the same blocks of R's vignette in
`bindings/vignette/r_outputs.txt`: 35 blocks of R). The numbers of R that it does not reproduce are only those of functions it leaves out (see the page). Threads: one run
had `OMP_NUM_THREADS=4` set inside a slot meant for one thread (a mistake of the run, not of the test); the numbers do not depend on it. No block
was stored instead of run: the slowest, the four permutation tests, take about a minute with 4 threads.

In the same run, three tests of `bartmachine_tests` failed, none of them from a change in this folder: the two reference tests (the bytes of
`bartmachine:to_binary/1` differ from `bindings/reference/*/model.bart`, which other sessions' changes of the engine's model file, `bart_model_file.cpp`, did
not regenerate) and `dying_caller_test` (a new fit took more than 10 s to get a scheduler on a machine loaded by other sessions). The test of a grid
given as a list of points passed.

Not run: `rebar3 ex_doc`, so the KaTeX of `before_closing_body_tag` and the `assets` of the figures in `rebar.config` were written from the documentation of
ExDoc and never rendered; the download of `Pima.te` by `curl` (the file was already in `bindings/vignette/data/downloaded`; its SHA-256 check ran).

# Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang erlang`: 99 tests passed, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

# What was not run

- **`rebar3 ex_doc`, `rebar3 hex build`, `rebar3 hex publish`**: rebar3 could not fetch plugins on this machine (its HTTP client does not
  authenticate to the proxy of the sandbox). For the same reason the NIF is built by `c_src/Makefile` through a rebar3 hook and not by the port
  compiler plugin `pc`; the Makefile needs nothing from the network. The `-doc` attributes compile; how ExDoc renders them was not seen. The list of
  files of the Hex package (`files` in the `.app.src`) was not checked by building one.
- **Elixir**: the Elixir code in the guide and the README was written from the Erlang API and not run (no Elixir here). Mix building this
  dependency was not tried.
- Dialyzer on the typespecs.
- "Using a model after it is closed": there is no close; a model lives as long as a process has it.
- Other platforms: macOS (the Makefile's part without OpenMP), the BSDs. Windows is not supported by the Makefile.
- Hot code loading of the NIF (`upgrade` is implemented, untested), distribution (a model cannot leave its node: documented), a node under load with
  many concurrent fits beyond the test above.
- That nothing can crash the virtual machine was tested with the wrong arguments listed above, not with a fuzzer.
- The pictures were checked to be valid and not empty, not looked at.
