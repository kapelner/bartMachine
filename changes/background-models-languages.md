# Builds in the background of every kind of model, in every language

THIS IS A WORKING GUIDE until every language has its part; the integration step deletes everything above the line `## NEWS` and keeps the entries below it.

What is done: the engine, the C++ and C interfaces, their tests, `bindings/CONTRACT.md` item 18, and Python completely. What is left: the 12 other packages. They all have
builds of plain, extended and ordinal models already (`BartMachineBuild`), so a language EXTENDS what it has. R is the authority: `?bart_machine_progress` (`R/R/bart_package_background.R`) and
`R/tests/testthat/test-background-models.R` and `test-background-cv.R`. The pattern to copy: `python/src/bartmachine/_background.py`, `git log -p -- python` of this branch, and
`python/tests/test_background_kinds.py`.

### The user's view, the same in every language

- Every function that builds a model takes `wait` (default true): multiclass, `bart_machine_cv`, `bart_machine_causal`, `_bcf`, `_survival`, `_competing_risks`, `_recurrent`, `_hurdle`, `_count`. False
  returns a `BartMachineBuild` at once. `bart_machine_wait` returns what the function returns when it waits: the same class of model, for `bart_machine_cv` the same record (model, `cv_stats`, folds, `cv_trials`).
- Java, C#, Swift, Rust, Go: a function of its own instead of the option: `bart_machine_multiclass_no_wait`, `bart_machine_cv_no_wait`, `bart_machine_causal_no_wait`, ... in the case style of the language, as
  `bart_machine_no_wait` there. Where `bart_machine_classes` and the like exist, multiclass goes through the function that builds a multiclass model.
- Not for functions that return errors or tests (`k_fold_cv`, `cov_importance_test`, `var_selection_by_permute`, `bart_machine_arr`, ...).
- A progress function, stop flag or cancel token together with `wait = false` is refused, as for the kinds that there are.
- `bart_machine_progress` gets the option `convergence`, default true as in R. New fields of its record, absent (null, none, missing) where they do not apply:

| Field (each language's case style) | From | When |
|---|---|---|
| `models` | `models` (texts) | several models that belong together; else absent |
| `iterations` | chains x models, column-major | a vector over the chains without `models` |
| `num_iterations` | a number per model | one number without `models`. A statically typed language may use a list always, but must not break its present field: add one |
| `cross_validated` | `cross_validated` | cross-validations |
| `convergence` (a record: `diagnostics` with the columns `quantity`, `rhat`, `ess_bulk`, `ess_tail`; `num_rows`, `num_chains`, `num_draws_per_chain`, `every`, `reason`) | `convergence_*` | plain, extended and ordinal models, not after a cross-validation |
| `sampling_error` | `sampling_error` (NaN: absent) | the same, but not ordinal |

- Printing the handle shows the convergence too, as R's `print()`: pass the progress WITH convergence to the text function.
- With `verbose`, `bart_machine_cv(wait = false)` prints only `bartMachine cross-validates in the background...` and a line end, not the settings that are tried. The other kinds print what they print when they wait.

### The C functions (`bindings/c/bart.h`, "Models that are built in the background")

Starts, each with the arguments of the function without `_start` but for `progress`, `user` and the outputs, then `bart_build** out`: `bart_fit_causal_start`, `bart_fit_events_start` (survival and competing
risks), `bart_fit_recurrent_start`, `bart_fit_hurdle_start`, `bart_fit_count_start`, `bart_fit_bcf_start`, `bart_fit_multiclass_start`, `bart_fit_cv_start`, `bart_fit_extended_cv_start`,
`bart_fit_regression_cv_start`, `bart_fit_ordinal_cv_start`, `bart_fit_multiclass_cv_start`.

`bart_build_kind()` returns `BART_OF_MODEL` 0, `BART_OF_EXTENDED` 1, `BART_OF_MULTICLASS` 2, `BART_OF_WRAPPER` 3 or `BART_OF_BCF` 4, and says which function gives the model: `bart_build_model`, `_extended`,
`_multiclass`, `_wrapper`, `_bcf`. `bart_build_stats()` gives the statistics of a cross-validation (what `bart_fit_cv()` puts in `stats`). `bart_build_progress_convergence()` is `bart_build_progress()` with
the convergence. In C++ (`bindings/cpp/bart_build.hpp`) all of this is `bart::ModelBuild`: `fit_causal()`, ..., `kind()`, `multiclass_model()`, `wrapper_model()`, `bcf_model()`, `stats()`, `progress(true)`.

**Ownership**
- The start copies everything: table, response, options, strings and arrays in the options. All of it may be freed or changed when the function has returned. During the call it must stay where it is (pin it).
- `*out` is the caller's, freed once by `bart_build_free()`; NULL after an error. A model, a `bart_results` and the statistics taken from a build are the caller's too, freed by their own functions, and outlive the build.
- Every call of `bart_build_wrapper()` and its relatives gives a new handle to the same model: free each.

**Threads**
- The build has a thread of the library's own. It never calls the language: no progress function, no function of `bart_set_interrupt()`, no flag of `bart_set_stop()`, no `bart_last_error()`.
- All `bart_build_*()` may be called by several threads at once, except `bart_build_free()`, which must be the last call.
- `bart_build_wait()` blocks: release the language's lock around it as the package does now. The interrupt function or stop flag of the CALLING thread ends the waiting (`BART_INTERRUPTED`), not the build.
- `bart_build_progress_convergence()` can take a second or two with many draws: release the lock around it too.
- A start returns once the arguments are checked and the data prepared, not once the model is built. Release the lock around it as around a fit.

**After a stop, an error, a dropped handle**
- `bart_build_stop()` returns at once and may be called again. After it the build still runs for a moment: `bart_build_wait()` before taking the model. Taking it earlier is `BART_FAILED` ("the model is still being built").
- Wrong arguments are `BART_INVALID` from the start, for every kind, also what the engine finds in the data (R gives some of these from `bart_machine_wait()`, e.g. fewer than 5 positive values of a hurdle model).
- A stop too early leaves no model: the function that takes it is `BART_FAILED` and `bart_last_error()` is R's message, one of three ("... before the burn-in was over ...", "... while the propensity scores were estimated
  ...", "... during the cross-validation ..."). `failed` of the progress is 0 then: nothing went wrong.
- `bart_build_free()` never waits for the thread, so a finalizer or garbage collector may call it at any time, from any thread. The thread ends within about 0.1 seconds.
- A fork cannot use the build of its parent (`BART_FAILED`), but may free it.

**What a stop leaves, by kind**

| Kind | `models` of the progress | After a stop |
|---|---|---|
| multiclass `sequential` | `<class> vs later`, one per binary model | all forests have the same draws; no chain is left out |
| multiclass, the other methods; recurrent; count; survival | none | the draws so far; the last chains that are less than half as far as the furthest are left out |
| competing risks | `event_1`, ... | all models have the same draws; no chain is left out |
| hurdle | `zero`, `positive` | the same |
| causal, `propensity` estimated; BCF without given scores | `propensity`, `outcome` | error while the scores are estimated; later the propensity model is complete and the outcome model has fewer draws |
| causal without scores or with given ones; BCF with given ones | none | as a model with one forest |
| cross-validation | none (`sequential`: those of the last model, once it has begun) | error during the cross-validation; later the statistics are complete and the last model has fewer draws |

### Traps

- `bart_build_is_extended()` is no longer enough to tell which function gives the model: it is 0 for three more kinds. Use `bart_build_kind()`, and ask AFTER the build is done: for `bart_fit_regression_cv_start()` it is -1
  until the cross-validation has chosen between a plain and a heteroskedastic model. If the build was stopped before, it stays -1: call `bart_build_model()` for the error.
- Some entries of the progress are texts (`models`, `convergence_quantity`, `convergence_reason`, `sampling_error_reason`): their numeric length is 0, read them with `bart_results_num_texts()` and `bart_results_text()`. Code
  that makes a number of every entry breaks.
- `bart_build_text()` needs the progress as the library gave it. A language that converts the results and back (as Python) must keep the texts.
- Polling loops, in tests too: `convergence = false`.
- The start of an ordinal cross-validation needs `loss = BART_LOSS_RPS` for R's default, as `bart_fit_ordinal_cv()` does.
- `bart_fit_extended_cv_start()` is for `response_transform` only and `bart_fit_regression_cv_start()` for `heteroskedastic_cvs`, `heteroskedastic` or `variance_prior_sd`: choose as the package does for the waiting function.
- `record_time` and class codes: what the package does to the results of a fit (indices from 0 or 1, labels, class order) it must do to the model of a build. Give the build a function that completes the model, the same one
  that the waiting path calls.
- Comparing two models of a build and a fit: file bytes, and `fit_results()`. Not the summary, which has the build time.
- A stopped model with two chains may have one (see the table): compare with a run of as many chains, or use one chain. In a cross-validation make the folds short (`cv_chain_share` 0.0001; not for multiclass) or the test
  waits for long folds.
- The number of draws of a cross-validation's last model can change with the choice (`sample_k_cvs`): read `num_samples` from the progress, not from the options.
- Never edit a vendored engine. `bindings/c/bart.h` has already been copied to `php/resources/` and `swift/Sources/CBartSystem/`.

### The tests to write (each package's background test file; names in Python's `test_background_kinds.py`)

1. For each of the 4 multiclass methods, survival, competing risks, recurrent, hurdle, count (negative binomial), causal without scores, causal, BCF, with 1 and 2 chains: built in the background it is identical (bytes,
   `fit_results`) to the one that waits, with the same seed; progress 1, all draws, no convergence.
2. A stopped model is that of a shorter run with its `num_samples`, for each kind; causal and BCF against a run that is given the scores of the stopped model.
3. Stopped too early: the three messages.
4. Progress: `models`, the shape of `iterations`, "% of the work" in the text; 0 completed draws while the scores are estimated.
5. Convergence of a plain regression: two quantities, 50 rows, `rhat` equal to that of `summary_values` of the model, the two lines of the text; the reason during the burn-in; ordinal: one quantity and no sampling error;
   `convergence = false`: absent.
6. Cross-validation: regression, classification, a search, `heteroskedastic_cvs` with a response for which either kind is chosen, `response_transform`, ordinal, multiclass: same record and model bytes. Stopped during it: the
   message; after it: complete statistics, and the bytes of an ordinary model with the chosen setting and as many draws.
7. Dropped builds of every kind end; wrong arguments and a progress function together with `wait = false` are errors at the start.
8. Remove what the present test says is refused (multiclass and `bart_machine_cv` without `wait`).

### The files of each language

All: `README`, `CHANGELOG`, the reference documentation, the cells of `bindings/parity.csv` (the nine rows with "(wait" that say `missing`, and `bart_machine_progress (convergence)`), then
`python3 scripts/check_parity.py --write`. The files that have the present build, and what they call:

| Language | Interface | Files |
|---|---|---|
| Julia | C, `ccall` | `julia/src/background.jl` (line with `bart_build_is_extended`), `extended.jl`, `model.jl` and the files of the wrappers, multiclass and cross-validation; `julia/docs/src/reference.md`; `julia/test/background.jl` |
| JavaScript | C++ (`ModelBuild`) | `javascript/src/addon.cpp` (class of the build), `lib/api.js`, `lib/node.js`, `lib/browser.js`, `lib/index.d.ts`, `README.src.md`; `test/background.js`, `test/types.test-d.ts`. In a browser `wait: false` stays an error, for every kind |
| MATLAB | C++ | `matlab/src/bartmex.cpp`, `+bartmachine/BartMachineBuild.m` and the functions that build; `Contents.m`; `tests/testBackground.m` |
| Java | C, foreign functions | `Native.java`, `BartMachineBuild.java`, `BuildProgress.java`, `Bart.java` and the classes of the models; `BackgroundTest.java` |
| C# | C, P/Invoke | `Native.cs`, `BartMachineBuild.cs` (has the progress record), `Bart.cs`, the classes of the models; `BackgroundTests.cs` |
| Ruby | C++ | `ext/bartmachine/bartmachine.cpp` (`Build`), `lib/bartmachine/background.rb`, `functions.rb`, `extended.rb`; `test/test_background.rb` |
| Rust | C | `bartmachine-sys/src/lib.rs` and its `tests/layout.c` (every new function in both), `bartmachine/src/background.rs`; `tests/background.rs` |
| Go | C, cgo | `go/background.go`, `doc.go`; `background_test.go` |
| PHP | C, FFI | `src/BartMachineBuild.php`, `src/BuildProgress.php`, `src/Bart.php`; `tests/BackgroundTest.php` |
| Swift | C | `Sources/BartMachine/BartMachineBuild.swift` and the `.docc` page; `BackgroundTests.swift` |
| Erlang | C, NIF | `c_src/bartmachine_nif.cpp` (which asks `bart_build_is_extended`), `src/bartmachine.erl`; `test/bartmachine_background_tests.erl` |
| Stata | C, plugin | `plugin/commands.cpp` (`builds()`, `keep_build()`, `build_wait()`, and the lists of options that refuse `nowait`), `plugin/engine.hpp`, the `.ado` of each command; `tests/test_background.py`, `stata_commands.do` |

Harder than the others: **Stata** (its package may install at most 100 files and is just below: no new file, and the help goes into the topics that there are; a build has a name in `builds()` and `bart_machine_wait` must
post for each kind what its command posts in `e()`, which now happens in the command: move that into a function that both call, as `bart_machine.ado` does for `nowait`); the statically typed ones, **Rust**, **Swift**, **Java**,
**C#** and **Go**, where the present build class is of one or two model types and needs a type parameter or a build class with a completing function, and nine functions each; **JavaScript**, whose
type declarations and browser build have to follow. Easier: Ruby, PHP, Julia, Erlang, MATLAB.

Tests of a language run on GitHub: `gh workflow run languages.yml --ref BRANCH -f languages="..."`, when pushing is allowed.

## NEWS: The other languages
* All 13 language packages build every kind of model in the background, as R does: models of several classes, `bart_machine_cv`, causal effects and Bayesian causal forests, survival, competing risks,
  recurrent events, hurdle models and counts have `wait = FALSE` in the form of each language. A stopped model has the same draws in all of its forests; one stopped before its propensity
  scores or its cross-validation were complete is an error that says so.
* `bart_machine_progress` of the 13 language packages also has the convergence of the chains and the sampling error of the mean prediction so far, as R's.

## FINISHED: Predictions, builds in the background and the packages of Python
- [x] Builds in the background of the remaining kinds of models in all languages. One handle, `bart::ModelBuild` and `bart_build` in C, serves every kind (12 more functions that start one, `bart_build_kind()`,
      `bart_build_stats()`, `bart_build_progress_convergence()`). The engine's wrappers tell a caller that can stop them when their arguments are checked, so that a start gives wrong arguments as errors. A build is identical
      to the fit that waits, and a stopped one to the shorter run, for every kind (`cpp_tests/test_c_background_kinds.c`, under both sanitizers, and a test file in each package).
      The sanitizers found two mistakes: a table of numbers of the engine (`log_gamma()`) and the state of the GPU were destroyed at the end of the program before a build that nobody waits for had
      ended, if that build was the first to use them (also possible for the kinds that there were before).

## ROADMAP
- Remove from "Building models in the background" the rows `bartMachine (wait multiclass)`, `bartMachineCV (wait)`, `bart_machine_causal (wait)`, `bart_machine_bcf (wait)`, `bart_machine_survival (wait)`,
  `bart_machine_competing_risks (wait)`, `bart_machine_recurrent (wait)`, `bart_machine_hurdle (wait)` and `bart_machine_count (wait)`, once every language has them. `bart_machine_watch()` stays.
- [ ] (Until every language has it.) `bart_machine_progress (convergence)`: the convergence and the sampling error in `bart_machine_progress` of every language.
