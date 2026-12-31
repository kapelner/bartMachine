# What was tested

Nothing here is called tested that was not run. Last run: 2026-12-30.

## The checks of fitted models, 2026-12-30

`scripts/dev/run test-lang matlab` (branch `diagnostics-numeric`, Octave 11.1.0; **not MATLAB**): **ok**, 178 tests, 0 failed, and the program of the recipes ran. `testModelChecks.m` compares every number, text
and refusal of `bindings/reference/diagnostics` for the seven functions and each kind of model (`isequaln`), one thread against two, statistics of the user's own, models from files, stopped calls, and that
every key of the reference was compared.

The ten figures were drawn in Octave with gnuplot, its only graphics here (`BARTMACHINE_FIGURES=<folder>` makes the test save them), and compared by eye with the pictures of the shared renderer. That found, and
corrected, titles and labels of which only the first line was drawn, labels cut off or with subscripts for underscores, and small texts on their marks; the first and the underscores also concerned older figures. What stays, with
gnuplot: ribbons are not transparent and lie below the bars, titles are centered, and `print -dpng` leaves out the gray background and draws some thin colored lines black (gnuplot's own PNG has both right).
MATLAB's and Qt's drawing was not seen.

## Many ordinal models, 2026-12-24

`scripts/dev/run test-lang matlab` (a copy of the tree of branch `integration-230`, Octave 11.1.0; not MATLAB): **ok**, 142 tests, 0 failed, and the program of `skills/bartmachine/references/recipes_matlab.md` ran to its end. `matlab/tests/testOrdinal.m` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==`. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

## The trees drawn to files, 2026-12-23

**The trees drawn to files** (`'PrintTreeIllustrations'`, 2026-12-23), `scripts/dev/run test-lang matlab` (Octave; all tests passed): `testPlots.m` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits, arrays of models). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages. MATLAB itself was not run for it.

## R's names (2026-12-23)

The functions and options have R's names (`bartmachine.bartMachine`, `calcCredibleIntervals`, `'KFolds'`, ...). The sections below are of runs before that; where they
name a function, it is by its present name.

- **Octave 11.1.0** on Linux (WSL 2): `scripts/dev/run test-lang matlab`: `make`, `runTests()`: **121 tests, 0 failed**, and the 17 blocks of the recipes of
  `skills/bartmachine/references/recipes_matlab.md` as one script. `doc/GettingStarted.m` ran from start to end.
- New: `bartPredictForTestData` against the errors of R's summaries (`bindings/reference/checks`), `bartMachineGetSdPosterior` against
  `bindings/reference/extended`, `pdPlot` with and without its figure, `'Type'`, the residuals that the plot of `checkAssumptionHomoskedasticity` shows, also out of
  fold, and that the old names are gone.
- **MATLAB R2026b Update 3** (outside the sandbox, which MATLAB needs), on the same day: `BARTMACHINE_USE_MATLAB=1 scripts/dev/run test-lang matlab`: `make`, `runTests()`: **121 tests,
  0 failed**, and the 17 blocks of the recipes as one script. The script puts the folder under test first on the path: a toolbox on MATLAB's saved path was tested instead before.
- `doc/Vignette.m` was not run.

## The two builds of the toolbox (2026-12-22)

In MATLAB R2026b Update 3 on Linux (Ubuntu, glibc 2.43), outside the sandbox, with a scratch preferences folder and add-ons folder, one session:

- `package_toolbox` made the sources-only build (596 files, no binary), the full build with the four MEX files of the rehearsal run 51105156684 of
  `release-matlab.yml`, and `-partial-glnxa64` with the MEX file built here; without `'partial'` it refused a folder that lacks a platform.
- **The full build** (`-partial-glnxa64`), installed with `installToolbox`: `runTests()` from the installed folder, nothing compiled: **70 tests, 0 failed**.
- **The sources-only build**, installed: the first call says that there is no MEX file and to run `make`; `make` in the installed folder, which R2026b makes
  read-only, then worked in the same session. The tests were not run on that one.
- A damaged MEX file: `fit`, `fromBytes`, `defaultOptions` and `engineVersion` say that it does not load, why, and to run `make`. In Octave 11 both
  messages were seen too.
- One build over the other: of the same version, MATLAB keeps the installed one whichever way the other is installed; after an uninstall the other is
  installed. A later version replaces the older one.
- Found: the Linux MEX file that CI built with R2023b asked for an executable stack, and this glibc refused to load it. `make.m` now links with
  `-z noexecstack`; the full build of run 51168562278, made since, installs and loads here in R2026b (its tests were not run here).
- **On GitHub, MATLAB R2023b Update 11** (`release-matlab.yml`, run 51168562278): the full build with all four MEX files, installed with nothing
  compiled, on Linux (Ubuntu 22.04), Windows, macOS on Apple silicon and Intel: **70 tests, 0 failed** on each; the sources-only build, installed
  and compiled with `make`, on Linux: 70 tests, 0 failed; the Octave package in Octave 11.1.0: 70 tests, 0 failed.
- Not run: the full build in releases between R2023b and R2026b, in R2026b on Windows and macOS, and from a file downloaded by a browser (macOS's
  quarantine mark).

## Messages, cross-validation, the searches, tree counts, split probabilities and multiclass diagnostics (engine of the 2.3.0 tree)

On 2026-12-22, on Linux (WSL 2), the engine copied by `bindings/vendor.py` from this tree (branch lang-parity, on commit 207b577 with uncommitted changes
in `bindings/`):

- **Octave 11.1.0**: `scripts/dev/run test-lang matlab`: `make`, `runTests()`: **88 tests, 0 failed**, and the 14 blocks of the recipes of
  `skills/bartmachine/references/recipes_matlab.md` as one script.
- **MATLAB R2026b Update 3** (outside the sandbox, which MATLAB needs): `make`, `runTests()`: **88 tests, 0 failed**; then the recipes as a script, all 14
  blocks, and the summary of a classification of a categorical response, which names its classes.
- New: `tests/testStudies.m` (19 tests) against `bindings/reference/studies` (what R gives), every number with `isequaln` (the scaled weights to 1e-10)
  and every text with `strcmp`; the last test checks that no line and no text of the reference was left out. `kFoldCv` (R's errors, folds, `Best`; 1
  and 3 threads; without `'NumChains'`); `bartMachineCV` with a grid, with more settings and shorter chains, and with the three searches and their trials, the
  prediction of the chosen model, folds given, refusals, a progress function that stops it or fails; `varSelectionByPermuteCv`; what `fit` and `bartMachineCV` print, and
  that they print nothing without `'Verbose'`; the warnings about new data in every method that predicts, also of the models built on the fits, and about
  too few permutations; `'Type'`, `splitProbabilities`, `splitConcentrations`, `'RegressionKludge'`; `bartMachineConvergenceDiagnostics` of the three kinds of
  multiclass model.
- `doc/GettingStarted.m` ran from start to end in Octave with its new code (`kFoldCv` with R's errors, `bartMachineCV` with `'Search', 'bayesopt'`); not in MATLAB.
  `doc/Vignette.m` was not run: its private functions still choose the best setting themselves.

## Convergence diagnostics, the linearity test, the early stop and the nodes (engine of the 2.3.0 tree)

On 2026-12-22, the engine re-vendored from the current tree (`python3 bindings/vendor.py matlab/engine`; the copy made earlier that day was
older than the commit that changed classification's sampler, and gave other classification models than `bindings/reference`):

- **Octave 11.1.0**: `make`, then `runTests()`: 69 tests, of which 67 passed in the full run and the 2 convergence tests failed on a call
  chained on a function's result (`bartmachine.bartMachineLoad(path).bartMachineConvergenceDiagnostics()`, which Octave refuses) in the test itself; after that fix
  `runTests('testDiagnostics')`: **10 tests, 0 failed**. `doc/GettingStarted.m` ran from start to end with the new paragraphs
  (`bartMachineConvergenceDiagnostics` and `bartmachine.linearityTest` with `'StopAlpha'`).
- **MATLAB R2026b Update 3** (outside the sandbox): `make`, then `runTests()`: **69 tests, 0 failed**.
- New: `tests/testDiagnostics.m` (10 tests) against `bindings/reference` (`regression|classification/convergence_*`, `nodes/*.txt`), every
  number with `isequaln` and every text with `strcmp`: `bartMachineConvergenceDiagnostics` of the fit with R's defaults, of `model.bart` loaded, of rows
  5, 1, 60, 22, 37 with other thresholds and `'MaxRowsShown', 1`, and of the fit with 3 chains, `Thin` 2 and `DispersedStarts` at 7 rows,
  and `disp` showing the text; `olsResiduals` and `dummifyData`; with `'KeepLeafYAvg', true` the bytes of `model.bart`; `getProjectionWeights`
  (1 and 3 threads), `nodePredictionTrainingDataIndices` (its sums over the training rows and samples 1 and 2), `leaves` (agreeing with `nodePredictionTrainingDataIndices`) and `extractRawNodeData` of
  samples 1 and 40 (with and without the training data, and of the loaded model); `'StopAlpha', 0.2` of `covImportanceTest` with 1 and 3
  threads; `linearityTest` of `wrappers/data.csv` with 1 and 4 threads (stops after 5 permutations); refusals. `testModel/everyOptionIsUsed`
  checks that `'KeepLeafYAvg'` leaves the model's bytes as they are.

## Multiclass, the models built on the fits, and version 2 of the model file (engine of the 2.3.0 tree)

On 2026-12-18, the engine re-vendored from the current tree (`python3 bindings/vendor.py matlab/engine`, with `bart_model_file.*`,
`bart_multiclass*` and `cpp/bart_wrapper_models.*`), against the reference files regenerated with the defaults of engine 2.3.0:

- **Octave 11.1.0**: `make` (mkoctfile), then `runTests()`: **52 tests, 0 failed**. `doc/GettingStarted.m` ran from start to end with the new
  sections (version 1 and 2; more than two classes; causal effects, survival, hurdle).
- **MATLAB R2026b Update 3** (outside the sandbox, which MATLAB needs): `make`, then `runTests()`: **52 tests, 0 failed**; `publish` of
  `doc/GettingStarted.m` to HTML ran without an error.
- New: `tests/testWrappers.m` (15 tests): each of the five kinds of `bindings/reference/wrappers` fitted with 1 and 4 threads gives the bytes of
  `<kind>.bart`; each file loaded gives every number of `<kind>_predictions.txt` with `isequal` (no tolerance; `inf` read as `Inf`), names in the
  file's order, with 1 and 4 threads; what a model holds, `estimates`, save and load; `bartmachine.bartMachineLoad` returns a `WrapperModel` for each kind and
  a `BartModel` for a regression; refusals; options that change the model; progress and stopping. `tests/testMulticlass.m` (10 tests): each of
  the three multiclass methods fitted with 1 and 4 threads gives the bytes of `<method>.bart` and the numbers of its `fit.` lines; loaded, every
  number of `<method>_predictions.txt`; `bartmachine.bartMachine` with three classes; numbers as classes; class order, reference class, covariances,
  `predictClass`, `errors`; refusals; progress and stopping. `tests/testReference.m` also loads `model_v1.bart` of both references, compares every
  prediction exactly, and checks `toBytes(model, 1)` and `bartMachineSave(model, path, 'Version', 1)` against it.
- Found on the way, and fixed in the shared layer (not here): MATLAB gave one number of the survival and competing-risks files one ulp away
  (the average RMST was summed in `long double`, which MATLAB's x87 precision setting rounds differently); and Octave calls a local function `fit`
  of a test file instead of `bartmachine.bartMachine`, so the local functions of the tests are named otherwise.
- **The vignette** against R's outputs of the 2.3.0 tree (`bindings/vignette/r_outputs.txt`, 177 blocks), in Octave 11.1.0: `python3
  doc/check_vignette.py` (which runs `doc/make_vignette.py` for the theory, then `Vignette.m` on 1 thread) with the new section "Models built on the
  fits" (causal effects and the tidy table, survival on `lung` with curves, medians, RMST to 365 and the hazard ratio, competing risks, recurrent
  events, the hurdle model, and prior weights with constraints naming the added columns and missing values) compared **90 numbers: 89 equal R's, 1
  differs**: a number of R's *text*, the prices of the partial dependence on horsepower, which R's vignette still states as $9,570 and $11,320 while
  the model of this tree gives 9,394 and 11,577 (R's prose was not regenerated). Not compared, and said so in the text: R's example of saving a model
  (it fits the data of R's subsection on Bayesian causal forests, which R draws and the repository does not hold), R's iris example of more than two
  classes, and R's subsections on the additions to the sampler, which the bindings do not wrap yet. **In MATLAB R2026b** (outside the sandbox): `Vignette.m` run with
  `matlab -batch` and its numbers compared by `check_vignette.py --numbers`: the same, **89 of 90 equal R's**, the same one of R's text differing.

## Run

On Linux x86-64 (Ubuntu 26.04 under WSL2), engine 2.2.0, compiled by g++ 15 with OpenMP:

- **MATLAB R2026b Update 3** (26.2.0.3476561), without toolboxes: `make` built `bartmex.mexa64` (with `-lut` for `utIsInterruptPending`, and OpenMP),
  then `runTests`: **25 tests, 0 failed**.
- **GNU Octave 11.1.0**: `make` built `bartmex.mex` with mkoctfile, then `runTests`: **25 tests, 0 failed**. One of the 25, the test with tables,
  categorical and string arrays, has nothing to run in Octave and says so; in MATLAB it ran.
  - `testReference.m`: both reference models of `bindings/reference` fitted with 1 and with 4 threads and compared exactly (`isequal` on the doubles:
    predictions, credible and prediction intervals, the posterior draws of the first row, the draws of sigma^2, the split counts); the bytes of the fit
    equal `model.bart`; `model.bart` loaded predicts the same and serializes to the same bytes; in MATLAB also from a table with a categorical in
    another order of categories, and predictions from a table with a string column.
  - `testModel.m`: every function once; that every option changes the model and that giving the defaults does not; missing values and unseen levels in
    new data; levels sorted by bytes; classes as cellstr, logicals and numbers; cross-validation, the permutation test, variable selection; errors
    with their identifiers (a bad option, wrong columns, missing values without `UseMissingData`, a damaged file); a progress function that reports,
    returns nothing, stops and fails; a model after `delete`.
  - `testPlots.m`: the numbers behind the plots, and every plot drawn once into invisible figures (in Octave with gnuplot, as there was no display),
    with checks of the axes, titles, labels and limits.
- `doc/GettingStarted.m`: run from start to end in Octave, and published to HTML with `publish` in MATLAB (19 outputs, 10 figures, no error). The
  numbers of the two runs agree in what both print.

### The vignette (`doc/Vignette.m`)

- **Octave 11.1.0**: `python3 doc/check_vignette.py` ran `doc/Vignette.m` from start to end (5.3 minutes on one thread) and compared every
  number it records with `bindings/vignette/r_outputs.txt`, R's vignette run with the same engine: **75 numbers in 42 blocks, all equal to R's** to
  R's printed digits (the script ends "every number equals R's"). Two blocks are compared with R's *text*, as R's code does not print them: the prices of the partial dependence of `horsepower`
  ("9,570 to 11,320") and the nine new features of the model with missing data.
- One number is weaker than R's: the toolbox has no Shapiro-Wilk test, so the vignette takes its p value from the title of the QQ plot, where the
  engine rounds it to three decimals; it is compared with R's rounded to three decimals (R prints five).
- `kFoldCv` with a struct array of points (new, to pair `Nu` and `Q` as R's `nu_q_cvs`): `testModel/crossValidation` covers it; `runTests('testModel')`
  in Octave after the change: **13 tests, 0 failed**; in MATLAB R2026b the test `crossValidation` alone passed (the 100 seconds that MATLAB may run
  here are too few for the whole file).
- **MATLAB R2026b**: every one of the 192 distinct equations of `Vignette.m` (the theory, after `doc/make_vignette.py` maps `\boldsymbol`,
  `\text`, `\mathbb`, `aligned` and `\dfrac` to what MATLAB's LaTeX interpreter knows) was drawn with `text(..., 'Interpreter', 'latex')` without an
  error. The first lines of the vignette (reading the automobile data, the default fit, `summarizeRegression`, and `loadPima` with the SHA-256 by
  Java) ran in MATLAB and printed the same numbers as in Octave, which equal R's (the 9 numbers of R's block 590).
- Not run: `publish('Vignette.m')` in MATLAB, which runs the whole script (minutes) and renders its equations, did not fit in the 100 seconds
  allowed here; a `publish` with `'evalCode', false` (before the equations were mapped) was stopped by that limit too, after it had found the equations that MATLAB could not render. The vignette's figures were made in Octave (invisible, with
  gnuplot) but not looked at. R's `rmse_by_num_trees` with 200 replicates up to 5,000 trees (R's block 681) is not reproduced: the vignette runs the
  toolbox's defaults and compares no number there.

The tests ran with 1 thread for most fits (the machine was shared; `BARTMACHINE_THREADS`), and with 4 threads where 1 and 4 are compared.

## Final R outputs of 2.3.0, the engine's reductions and errors, and arrays of models (2026-12-18)

- Suites after the engine's reductions, errors (`bartmachine.regressionErrors`, `classificationErrors`), `predictBartMachineArr` and `bartMachineArr` were
  added: Octave 11.1.0 `runTests()`: **57 tests, 0 failed**; MATLAB R2026b Update 3 (outside the sandbox): **57 tests, 0 failed**. Among them:
  `bartMachineArr` of the reference fit with 2 more models, averaged, equals `bindings/reference/{regression,classification}/array_predictions.csv` exactly.
- **The vignette** against the final `bindings/vignette/r_outputs.txt` of 2.3.0 (97 blocks): `python3 doc/check_vignette.py` (Octave) compared **95
  numbers in 56 blocks: every number equals R's**; in MATLAB R2026b, `Vignette.m` run with `matlab -batch` and compared by `check_vignette.py
  --numbers`: the same, **95 of 95**. New: R's "Averaging Several Models" (line 2285), the saved model of "Model persistence" (lines 2319 and
  2396) and "Interoperability with Other Languages" (line 3373); the prices of the partial dependence now equal R's text. `doc/GettingStarted.m`
  ran in Octave and was published in MATLAB.

## R's summary() through the engine's bart_summary (2026-12-19)

- `summary(model, 'Labels', ..., 'ProbRuleClass', ...)`, and `disp(model)` (typing its name) shows it: Octave 11.1.0 `runTests()`: **59 tests, 0
  failed**; MATLAB R2026b Update 3: **59 tests, 0 failed**. The summary test compares the reference fit (1 thread; labels '1', '0'; ProbRuleClass 0.7)
  and `model.bart` loaded with `bindings/reference/*/summary_*.txt`, the build time masked: equal; `disp` shows the same text.
- The vignette prints R's summaries with `showSummary` (the model's `summary`; the hand-built `summarizeRegression`, `summarizeClassification` and
  `tTestP` are gone): `python3 doc/check_vignette.py` (Octave) and the run in MATLAB R2026b (`--numbers`): the whole text of blocks 599, 1562,
  2544 and 2609 equals R's (the fits with 4 threads, chains following them, as R's), and **every number equals R's** (73 numbers and 4 summaries),
  in both. The check now also publishes the vignette in Octave (`html/Vignette.html`); `doc/GettingStarted.m` was published in MATLAB.

## Option names of R's 2.1.0 scheme (2026-12-19)

After the renames (`'ConfLevel'`, `'NumDrawsPerRow'`, `'ProbRuleClass'` in `predictClass`, `treeCounts` / `TreeCounts` in `rmseByNumTrees`, the
property `WrapperModel.ConfLevel`; the MEX file too), the engine re-vendored (the C struct field is now `conf_level`) and the MEX file rebuilt
with `make` in each:

- **Octave 11.1.0**: `runTests()`: **59 tests, 0 failed**. `python3 doc/check_vignette.py` (`BARTMACHINE_THREADS=4`): **every number equals R's**;
  `doc/GettingStarted.m` ran from start to end.
- **MATLAB R2026b Update 3** (outside the sandbox): `runTests()`: **59 tests, 0 failed**; `Vignette.m` run with `matlab -batch` and compared by
  `check_vignette.py --numbers`: **every number equals R's**; `publish` rebuilt `html/Vignette.html` with its figures.

## Not run

- **Ctrl+C.** MATLAB and Octave ran in batch mode, where no key can be pressed, so neither `utIsInterruptPending` (MATLAB) nor
  `octave_interrupt_state` (Octave) was seen stopping a call. The same path in the MEX file is what the progress function uses to stop a fit, which is
  tested.
- Storing a model in a MAT-file with the built-in `save` and `load` (`saveobj`, `loadobj`): written, not run.
- The appearance of the plots in Octave: the figures were made and checked as objects, but not rendered to an image and looked at. One of MATLAB's
  published figures was looked at.
- Windows and macOS; MSVC; older MATLAB releases (the code needs R2018a for the MEX interface and R2019b for some syntax; neither was tried);
  Octave before 11; `make('noopenmp')` and `make('nointerrupt')`.
- MATLAB's own OpenMP library beside g++'s in one process: no problem showed in these runs, which is not a proof.
- Packaging as a `.mltbx` toolbox, and installing one from a GitHub release (there is none yet).
