# What was run

## The checks of fitted models, 2026-12-30

`scripts/dev/run test-lang go` (a copy of the tree of branch `diagnostics-systems`, Go 1.26.8, g++ 15 with OpenMP): **ok**, all tests and examples, and the program of
`skills/bartmachine/references/recipes_go.md` ran to its end. New: `model_checks_test.go` compares every number, text and printed table of `bindings/reference/diagnostics` (what R gives; not those of soft
splits, which the package does not have) with `==`, for each of the seven functions and kind of model. The reference sorts the classes as low, mid, high and the package by their names, so the tests call `high`
`nigh` and replace it in the printed text. Also: functions of the user as statistics, models from files with new data, R's refusals, a progress function that stops, a context that is cancelled, one
thread against two, and the figures (valid, not looked at). A context that is cancelled is noticed within about 0.1 seconds, so a check that takes less can still give its results.

On GitHub (run 52673896434, commit 464a5661) Windows passed, and Ubuntu failed in one test: the check that was to be cancelled had ended before the engine asked whether to stop. That test now uses a
check of 2,000 folds. macOS (arm64) failed in one: Go fuses the multiplication and addition that made the test's propensity scores there, so they were not R's; they are now computed without. Both changes were compiled
and vetted, not run.

The tests of the checks also ran with the build tag `bart_system` against a shared library of the engine; the other tests did not.

## The trees drawn to files, 2026-12-23

**The trees drawn to files** (`Options.PrintTreeIllustrations`, 2026-12-23), `scripts/dev/run test-lang go`: **ok**: `plot_test.go` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages.

## Many ordinal models, 2026-12-23

`scripts/dev/run test-lang go` (a copy of the tree of branch `ordinal-parity`, Go 1.26.8, g++ 15 with OpenMP): **ok**, all tests and examples, and the program of
`skills/bartmachine/references/recipes_go.md` ran to its end. New: `ordinal_test.go` compares cross-validation, the grid and the three searches, the covariate test,
partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without additions, with a linear covariate
and random intercepts, and with the cloglog link; every number with `==`. Also refusals. Not run: the test of the vignette.

## R's names, 2026-12-23

`scripts/dev/run test-lang go` (a copy of the tree of branch `lang-parity`, Go 1.26.8, g++ 15 with OpenMP): **ok**, 36 s for the tests with the examples, and the program of
`skills/bartmachine/references/recipes_go.md` ran to its end. The tests of the sections below ran with it, under the new names. New:

- predictions for test data with their errors: a regression and both classes, of one class only, an unknown class, the errors of R's summary to 1e-12 (which are of the
  sampler's own sums), and the three multiclass methods with `==`;
- the draws of the noise's standard deviation (`sd_draws` of `bindings/reference/extended/heteroskedastic.txt`, `==`) and the refusal for the other models;
- the plots of convergence, all and by name, of a regression, a classification and a loaded model; partial dependence with and without the figure;
- the plot of the homoskedasticity check is that of the residuals tested, in sample and out of fold, against the fitted values and the response.

`go vet .` and `go vet -tags vignette .`: clean, so the vignette's test compiles with the new names.

Not run: the vignette, the build tag `bart_system`, `go test -race`. Known: `docs/vignette.md` and `vignette_test.go` have one block (the prediction from a CSV file) in
different places and some different line numbers of R's vignette, since before this change.

## Models with additions to the sampler, causal forests, the checks of the noise and R's summary as numbers, 2026-12-22

`scripts/dev/test_lang.sh go` (a copy of the tree of branch `lang-parity`, Go 1.26.8, g++ 15 with OpenMP): **ok**, and the program of
`skills/bartmachine/references/recipes_go.md` ran to its end, on 2026-12-23. New tests:

- `extended_test.go`: every number of `bindings/reference/extended` with `==`, its files byte for byte and its texts: a linear part, random intercepts, censored,
  interval and ordinal responses (both links), heteroskedastic noise, causal forests with estimated and given scores; refusals; stopping.
- `checks_test.go`: `bindings/reference/checks`: the three checks of the assumptions (1 and 3 threads, in-sample and out-of-fold residuals), the numbers of
  `summary()`, `glance`, `tidy`, `augment` of a causal model, and what a verbose fit of the extended models prints; with `==`, but the statistics and
  p-values of R's own `shapiro.test()` and `t.test()` (1e-9); the texts include those of an interval response, the cloglog link and
  the options with a message, and nothing is printed without verbose. Also the normality check of a regression with additions to the sampler (its residuals to 1e-12), the plots of
  the normality and homoskedasticity checks (on, off, of out-of-fold residuals, against the response),
  `tidy` of a causal forest that leaves flagged units out, and the importance, the partial dependence and the permutation test (1 and 2 threads) of the three
  multiclass methods with their plots, of a fitted and of a loaded model.

Not run again: the vignette, and the build tag `bart_system`.

## Messages, cross-validation as in R, the searches, and what else came with them, 2026-12-22

`scripts/dev/run test-lang go` (a copy of the tree, Go 1.26.8, g++ 15 with OpenMP): **ok**, the examples included, and then the program of
`skills/bartmachine/references/recipes_go.md`, which ran to its end. `go vet -tags vignette .`: clean, so the vignette's test compiles; it was not run.

- `tuning_test.go` compares every line of `bindings/reference/studies` with `==` (the scaled weights to 1e-10, the texts exactly): the errors of
  `KFoldCv`, `BartMachineCV` on a grid and by the three searches, `BartMachineMulticlassCV`, `VarSelectionByPermuteCv` (with 2 threads for the classification, as its
  result depends on the number of threads, in R too), the counts and shares by trees, the split probabilities and concentrations, the convergence of
  the three multiclass methods; what `Options.Verbose` prints and warns, and that nothing is printed without it; refusals; stopping by the progress
  function.
- Not run: the build tag `bart_system`; of the models built on the fits, only the warning of a causal model.

## Convergence diagnostics, the linearity test, early stops, the nodes and the model matrix, 2026-12-22

Same machine and versions (Go 1.26.8, `GOTOOLCHAIN=local`, `GOPROXY=off`, `GOFLAGS=-p=1`, cgo with g++ 15.2.0 and OpenMP), against the engine of
this tree at commit a170e8b (branch v2.3.0), copied again by `python3 go/vendor_engine.py`, as `bart.h` grew. In a compute slot of two threads
(`GOMAXPROCS=2`):

| Command | Result |
|---|---|
| `go vet .` | clean |
| `go test -count=1 .` | ok: 31 tests and 17 examples with their output (the vignette's test has its build tag and did not run) |

New tests:

- `nodes_test.go`, every number compared with `==` (NaN with NaN), against `bindings/reference`:
  - `TestConvergenceDiagnosticsAreThoseOfR`: `Model.BartMachineConvergenceDiagnostics` of both reference fits with R's defaults gives every result of
    `convergence_fit_values.txt` and its `Text` (and `String`) the text of `convergence_fit.txt`, and `Converged` false; regression also the rows 5,
    1, 60, 22, 37 with other thresholds and `MaxRowsShown = 1`, and the fit of 3 chains, `Thin = 2`, `DispersedStarts` at 7 rows; `model.bart`
    loaded with `NumRows = 0`; refusals (a row beyond the data, `GewekeFrac1 = 0.6`, `RhatThreshold = 0.99`, f(x) without the training data) and
    `ErrClosed` after `Close`.
  - `TestNodesAndModelMatrixAreThoseOfR` against `nodes/{regression,classification}.txt` (the reference fits with `KeepLeafYAvg`): `OLSResiduals`,
    `DummifyData` (names and numbers; with the model's options its first column is x1), `GetProjectionWeights` at the first 9 rows and those rows among
    the training rows' weights, `NodePredictionTrainingDataIndices` summed over the training rows and for samples 1 and 2, `Leaves` against `NodePredictionTrainingDataIndices` everywhere,
    `ExtractRawNodeData` of samples 0 and 39 (all 13 columns) and without the training data, a model from bytes (records, leaf values, no `y_avg`, the same
    weights), refusals; regression also `CovImportanceTest(x2, 19, 0.2)` with 1 and 3 threads; `PermutationStopAfter` (NaN, 0, 0.05 of 99,
    refusing 1.5).
  - `TestLinearityTestIsThatOfR`: `LinearityTest` of `end_time` of `wrappers/data.csv` with `stopAlpha = 0.2` against `nodes/linearity.txt`
    (residuals, fit, the 7 fits done, p-value) with 1 and 4 threads. The test now calls the engine's `bart_linearity_test` (sign flips of the
    residuals, not permutations), and the reference was regenerated with it.
- `example_test.go`: three new examples of the guide, `ExampleModel_BartMachineConvergenceDiagnostics` (R's printed diagnostics), `ExampleLinearityTest` (the
  early stop and the linearity test) and `ExampleModel_ExtractRawNodeData` (node table, projection weights, model matrix).

Not run this time: `go test -race`, the vendoring check with a second module, the vignette test.

## The models built on the fits, multiclass classification and the model file of 2.3.0, 2026-12-18

Ubuntu 26.04 (WSL 2), x86-64, Go 1.26.8 (`GOTOOLCHAIN=local`, `GOPROXY=off`, `GOFLAGS=-p=1`, `GOMAXPROCS=1`), cgo with g++ 15.2.0 and OpenMP;
the engine of this tree (branch v2.3.0, which still reports 2.2.0) with the defaults of 2.3.0 (`sparse` on, `sample_k` for classification only),
copied by `python3 go/vendor_engine.py` (now with `bart_model_file.cpp`, `bart_multiclass.cpp`, `bart_multinomial.cpp` and
`cpp/bart_wrapper_models.cpp`) after the references were regenerated with those defaults. In a compute slot of one thread:

| Command | Result |
|---|---|
| `go vet .` | clean |
| `go test -count=1 -v .` | 42 passed: 24 tests (4 subtests) and 14 examples with their output |

New and changed tests:

- `reference_test.go`: `TestReference` has a `fitted` subtest (1 and 4 threads, the bytes of `model.bart`, `MarshalBinaryVersion(1)` equal to
  `model_v1.bart`) and a `loaded` one per reference model; `options.txt` is read as it is (now with `sparse` and `sample_k`).
- `wrappers_test.go` (5 tests) against `bindings/reference/wrappers`: each of the five kinds fitted gives the bytes of `<kind>.bart` (causal,
  competing risks and recurrent also with 4 threads, whose predictions equal the file too); each file read with `BartMachineLoad` gives every number of
  `<kind>_predictions.txt` with `slices.Equal` (`strconv.ParseFloat` reads `inf`) and marshals to the same bytes; roles, columns, features,
  summary, fit results; every method after `Close` (`ErrClosed`); `model_v1.bart` of both reference models loaded and compared, written again as
  version 2 and with `SaveVersion(path, 1)` as version 1; `BartMachineLoad` of plain files; refusals (another kind's method, a missing value without
  `UseMissingData`, a bad coverage, `NumTrees = 0`, survival with code 2, competing risks without it, wrong lengths, a treatment that is not 0/1,
  added weights without `CovPriorVec`, the wrong columns, an event not in the model); stopping a fit by its progress function; options that reach
  the engine.
- `multiclass_test.go` (3 tests) against `bindings/reference/multiclass`: each method fitted with 1 and 4 threads gives the bytes of
  `<method>.bart` and the `fit.*` numbers (and `Errors` the same Brier score); `BartMachineClasses` of three labels gives the default method's file; each
  file loaded gives `probabilities.mean`, `probabilities.draws` and `credible_intervals` exactly, labels, class order, reference class, covariances
  (probit), and `ErrClosed` after `Close`; refusals and stopping.
- `bartmachine_test.go`: the option test sets `SampleK = Bool(true)` and `Sparse` to the opposite of the default.
- `example_test.go`: four new examples of the guide (`ExampleBartMachineCausal`, `ExampleBartMachineSurvival`, `ExampleBartMachineHurdle`, `ExampleBartMachineMulticlass`); the
  older examples' output is now that of the 2.3.0 defaults, and their comments say what it shows (R-hat stays above 1.05 also with the longer run;
  with 39 permutations no rule chooses a feature).

Not run this time: `go test -race`, the vendoring check with a second module, the vignette test.

## Earlier: the first draft (then numbered 0.1.0), with the engine of 2.2.0

On 2026-12-18, on one machine: Ubuntu 26.04 (WSL 2) on x86-64, Go 1.26.8 (`GOTOOLCHAIN=local`), cgo with g++ 15.2.0 and OpenMP, the engine of
bartMachine 2.2.0 (`python3 go/vendor_engine.py`). The module has no dependencies.

| Command | Result |
|---|---|
| `go vet .` | clean |
| `go test -v .` with `GOMAXPROCS=1` | 28 passed: 16 tests (2 subtests) and 10 examples with their output |
| `GOMAXPROCS=4 go test -race .` | passed |
| a second module with `replace`, `go mod vendor`, `go build -mod=vendor`, run | 588 files vendored (486 headers); the program fitted a model |

The tests:

- `reference_test.go`: both reference models of `bindings/reference` fitted with 1 and with 4 threads; predictions, credible and prediction
  intervals, the posterior draws of row 1, sigma^2 and split counts compared with `==` (`slices.Equal`); the saved bytes equal to `model.bart`;
  `model.bart` loaded, compared in the same way and marshalled to the same bytes.
- `bartmachine_test.go`: every function, every option (each changes the saved model), classes, files, new data, missing values and unseen levels (a
  missing level predicts the same whatever levels the new data list), cross-validation, permutation test, variable selection, wrong arguments, the
  progress function (its error, a panic, and using the engine from inside it), contexts (a deadline; the flag of an outer call after an inner one),
  goroutines that share a model and read their own errors while the garbage collector runs, every method after `Close` (`ErrClosed`), models freed by
  the garbage collector.
- `plot_test.go`: each of the 13 figures (20 drawings) as JSON (parsed), `*image.NRGBA` and PNG (decoded by `image/png` and compared with the
  image); the record of the sampler (kept draw j of a chain is row `NumBurnIn + j`), tree shapes, replicate models, RMSE by number of trees, cutoffs,
  Shapiro-Wilk.
- `example_test.go`: the guide. `go test` compares what each example prints with its `// Output:` comment.

## Argument names of R's 2.1.0 scheme, 2026-12-19

`go test -count=1 -v .`: 28 tests (8 subtests) and 14 examples passed. The vignette with 4 threads: passed, 0 mismatches.

## Version 2.3.0, 2026-12-19

The version is the engine's major.minor (R/DESCRIPTION, written by `scripts/sync_version.py`). Module path now `github.com/kapelner/bartMachine/go/v2` (go.mod, imports, docs). `go vet` and `go test -count=1 -v .`: 28 tests (8 subtests) and 14 examples passed. `go test -tags vignette -run Vignette` with 4 threads: passed (139 s), 0 mismatches with R.

## R's summary through `bart_summary`, 2026-12-19

`go test -count=1 -v .`: 28 tests (8 subtests, `TestReference/{regression,classification}/summary` among them) and 14 examples passed. The
summary tests compare `Summary()` (classification also `SummaryWith([]string{"0", "1"}, 0.7)`) of the fitted reference models (1 thread) and of
`model.bart` loaded with R's `summary_*.txt`, whole, build time masked: equal; `NumRows` 60 and 0; `String` a line. `go test -tags vignette -run
Vignette` with 4 threads: passed (117 s); 44 blocks with R's numbers (48 of R), 0 mismatches. The vignette prints R's summaries with the package's call (R's blocks 599, 1562, 2544 and 2609; the hand-built summary text and the hand-built
confusion matrix of those blocks are gone); those four models leave the chains unset and run on four threads, which is the same model as four chains
and makes the summary say "on 4 cores, 50 trees" as R's. The vignette's check masks `built in [0-9.]+ (secs|mins)` on both sides.

## The vignette against R's final outputs of v2.3.0, 2026-12-18

`go test -tags vignette -run Vignette -timeout 0 -count=1 .`: passed (270 s): its 75 blocks ran (62 in the test function, 13 at the level of the
file), their outputs are the page's (regenerated with `docs/vignette_tool.py outputs`, the test with `test`), and every number printed by the 44
blocks with R's numbers (48 blocks of R) equals R's (0 mismatches). Two figures changed (`cov_test_age`, `pd_glu`). Against the final `bindings/vignette/r_outputs.txt` of v2.3.0 (97 blocks of R, lines 505-3621). The markers were remapped to the new lines by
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

`go test -tags vignette -run Vignette -timeout 0 -count=1 .`: passed (399 s): its 74 blocks ran (60 in the test function, 14 at the level of the file), their outputs are the page's, and every number printed
by the 41 blocks with R's numbers equals R's (0 mismatches), section 6's 11 blocks among them. the vignette's section 6 ("Models built on the fits": causal effects with the tidy table, survival on `lung` downloaded and checked by SHA-256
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

## The vignette (`docs/vignette.md`, test `vignette_test.go` with the build tag `vignette`), 2026-12-18

Same versions, against the engine of this tree as `vendor_engine.py` copied it that day (other sessions were changing the engine's sources
meanwhile). `vendor_engine.py` now writes a cgo file per source of the engine: the single file of all sources no longer compiled, as
`bart_model_file.cpp` and `bart_options.cpp` both define `require()` in an anonymous namespace. Run through the compute slot:

| Command | Result |
|---|---|
| `go vet -tags vignette .` | clean |
| `go test -tags vignette -run 'Vignette\|Tokens' -timeout 0 .` | passed (about 5 minutes): the 49 blocks of the page that are statements and the 12 that declare functions and types are in the test word for word; the statements ran; their output is the page's; every number printed by the 31 blocks that print numbers equals the next number of the same blocks of R's vignette (`bindings/vignette/r_outputs.txt`; 35 blocks of R) |
| `go test -tags vignette -timeout 0 .` (everything) | `TestReference` failed: the saved bytes differ from `bindings/reference/*/model.bart`, which other sessions' changes of the engine's model file did not regenerate; the predictions and the other numbers still equal the files. All other tests and examples passed |

Numbers of R not reproduced: only those of functions the package leaves out (the prior's OLS estimate of sigma^2, the t-test of the residuals,
`linearity_test`, the diagnostics beyond sigma^2, `var_selection_by_permute_cv`, the sparse prior's weights); the page says so at each. No block is
stored instead of run; `rmse_by_num_trees` with 5,000 trees (43 minutes in R) is shown and not run. Threads: some runs had `OMP_NUM_THREADS=4`
inside a compute slot meant for one thread, by mistake; the numbers do not depend on it. Not run: the download of `Pima.te` with `net/http` (the file
was already there; its SHA-256 check ran); `go vet` once ran outside the compute slot (it compiled the engine, about 2 minutes on one core).

# Convergence diagnostics of the extended models (2026-12-23)

On Linux x86-64 (WSL2), by `scripts/dev/run test-lang go`: passed, and the recipes. New: the diagnostics of the nine models of `bindings/reference/extended`,
of five given rows with other thresholds and of three loaded files, every number equal to R's (`convergence.txt`) and the text byte for byte (`convergence_messages.txt`).

# What was not run

- `go get` from the network, the module proxy, pkg.go.dev: nothing is tagged or pushed. That a release commit with the generated files builds for
  users was checked only through the local `replace` above.
- macOS (no OpenMP there: `!darwin` in `cgo.go`), Windows (`-fopenmp` with MinGW; `__thread` in `bridge.c`), other architectures, clang.
- The build tag `bart_system` (linking a library of your own), but for the tests of the checks of fitted models.
- Go 1.24 and 1.25: `go.mod` says `go 1.24` because of `runtime.AddCleanup`; only 1.26.8 was here.
- `go test -race` checks Go's memory, not the engine's; the engine's own tests are in `cpp_tests/`.
- The pictures were checked to be valid and not empty, not looked at.
- `runtime.Goexit` in a progress function (as `t.FailNow` does) is documented as not allowed, and not tested.
