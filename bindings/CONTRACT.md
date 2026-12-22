# What every binding does

The bindings are thin: they check and convert arguments and call the engine. They hold no statistics of their own.

## Layout

Each language has a folder at the root of the repository, named after it in lowercase as `bartMachine/` holds the R package: `python/`, `javascript/`, `matlab/`, `julia/`,
`java/`, `ruby/`, `csharp/`, `rust/`, `go/`, `php/`, `stata/`, `erlang/`, `swift/`. Each is a complete package as its community
expects it, with `README.md`, `CHANGELOG.md`, `LICENSE`, the guide (below), tests and the manifest of its package manager. Every package starts at version
0.1.0, has its own version from then on, and reports that of the engine (`bart_version()`). Names follow the language's conventions.

## The engine

- `python3 bindings/vendor.py <dir>` copies the engine's sources with the few headers they need, for packages that compile on the user's machine or in CI. The
  copy goes to a git-ignored directory (`<language>/engine` or where the tool wants it) and is never committed or edited.
- Languages that load a C library at run time find it, in this order: the environment variable `BARTMACHINE_LIBRARY` (a path), the copy inside the
  package for this platform, the system's library path. Languages that link when they are built use it there or not at all: Rust reads it in
  `build.rs`; Go has a build tag (`bart_system`) and Swift a system-library target for a library of the system instead.
- PHP and Swift read a copy of `c/bart.h` (`php/resources/bart.h`, `swift/Sources/CBartSystem/bart.h`); copy it there whenever it changes: a test in
  each fails until then.

## Functions (named as the language names things)

1. Fit for regression and classification, with every option of `bart_options`, their defaults taken from the engine and not written down again;
   `num_threads`; an optional progress function that can stop the fit.
2. Data: a numeric matrix and, where the language has them or a plain equivalent, columns with names and factors. Levels are sorted by their bytes. NaN and the language's own missing value
   are missing values. For classification, any two class labels: the second in sorted order is the one whose probability is predicted unless the user says otherwise.
3. `predict`, posterior draws, credible intervals, prediction intervals (regression), partial dependence. New data are matched to the training columns by name.
   A level that was not in the training data must behave as it does in the C interface; do not invent a rule.
4. sigma^2 draws, split counts and inclusion proportions, interaction counts, convergence, feature names, the numbers of trees and draws.
5. Save and load (file and bytes), in the engine's format only. The format does not hold the class labels of a classification model (until the
   engine stores them, planned with multiclass classification in 2.3.0): document that, and let the user set them after loading. Write no files
   beside the model; every package does it the same way, so a model saved in one language means the same in every other.
6. Cross-validation over a grid, the permutation test, variable selection.
7. The plots of the R package. Python, MATLAB, Julia and Stata draw them with the language's own graphics, with R's content, titles and colors. The other languages return an
   image in the language's native form, which users save with its image tools: the shared renderer (`bart_plot_*()` in `c/bart.h`, `cpp/bart_plot.hpp`) draws the pixels.
8. Errors as the language's own exceptions or error values, with the engine's message. Ctrl+C, a cancel token or a flag stops any long call where
   the language allows it. Models are freed by the garbage collector or a destructor and, where usual, by an explicit close.

9. The models built on the existing fits (2.3.0; `cpp/bart_wrapper_models.hpp`, or `bart_fit_causal()`, `bart_fit_events()`, `bart_fit_recurrent()`,
   `bart_fit_hurdle()` and `bart_wrapper_*()` in `c/bart.h`): causal effects, survival and competing risks (one fit, by the number of event codes; name
   both as R does: `causal`, `survival`, `competing_risks`, `recurrent`, `hurdle`), recurrent events, hurdle models. Each takes the covariates as data
   (item 2), the response(s), every option of item 1 and those of `bart_wrapper_options`; each gives what R's `print()` / `$estimates` give
   (`bart_wrapper_summary()`), what only fitting gives (`bart_wrapper_fit_results()`), and its predictions (causal effects at new rows; survival
   curves, RMST and median survival, and the hazard ratio; recurrent events with new histories; hurdle predictions). Results are named arrays: read
   them once, by name, into the language's own types (a data frame or table where the language has one, else a record of arrays), and keep R's names
   where R has them. Save and load as for item 5: version 3 of the file, which R also reads; loading any file first asks `bart_kind_of()`, so that one
   `load` function of the package returns the right kind of model. The text of R's `print()` (`bart_wrapper_summary_text()`) is `summary_text` in the
   language's casing, and what printing the model shows where the plain model's summary is.

10. Multiclass classification (`bart::Multiclass`, `bart_fit_multiclass()` and `bart_multiclass_*()`): a response with more than two class labels makes a
    multiclass model, as in R, with the method (probit_independent by default), class order and reference class as options. It gives the class
    probabilities (means and draws), their credible intervals, the predicted class, the in-sample errors, and the text of R's `summary()` (`bart_multiclass_summary()`). The file stores the class
    labels.

Look out for: the numbers of a table are not copied by the C interface, so they must be pinned or kept alive until the table is freed; `bart_last_error()`
belongs to the thread; no exception may leave a callback into C; matrices are column-major.

## Tests

The package's own test tool runs them. They include: both reference models (`reference/README.md`), bit for bit, with no tolerance; that `model.bart` loads and predicts the same,
and so does `model_v1.bart` (the version 1 file of 2.2); that saving gives the same bytes (`model.bart`, version 2); the five models of
`reference/wrappers/` and the three of `reference/multiclass/` (fitted: the same bytes; loaded: every number of the predictions file, exactly; both: the
printed summary of `summary_*.txt`, the build time masked); 1 and 4 threads give the same; every function of the list at least once; errors (a bad option, the wrong columns, a missing value without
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
