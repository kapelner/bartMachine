# What was tested

Nothing here is called tested that was not run. Last run: 2026-12-30.

## Run

**The checks of fitted models (2026-12-30).** `scripts/dev/run test-lang javascript` (a copy of the tree of branch `diagnostics-scripting`, the Node addon, Node 22.22.1): **ok**, 255 tests, 0 failures, and the program of
`skills/bartmachine/references/recipes_javascript.md` ran to its end. The WebAssembly build (`npm run build:wasm`, Emscripten 3.1.69; `node --test test/wasm.test.js`): 254 tests, 254 passed. `test/model_checks.js` compares the
seven checks (`checkCalibration` ... `logPredictiveDensity`) of the kinds of models that they are for with `bindings/reference/diagnostics` (what R gives): every number with `==`, and R's printed texts line for line (of the
multiclass model with its labels as the numbers 0, 1 and 2, because the package sorts labels). Also statistics that are JavaScript functions, loaded models, refusals, stopping by `onProgress` and by a signal, one thread
against two (the addon), and the figures. `tsc -p test/tsconfig.json` accepted the declarations, and `node scripts/build_readme.mjs` ran all 32 blocks of the README, whose outputs are what that run gave.
One earlier run of the addon's suite the same day failed in an older test, `bartMachineCV: random` of `test/studies.js`, in its assertion on the shares that `onProgress` gets; it did not come back in later runs.

**Many ordinal models (2026-12-24).** `scripts/dev/run test-lang javascript` (a copy of the tree of branch `integration-230`, the Node addon, Node 22.22.1): **ok**, 169 tests, 0 failures, and the program of `skills/bartmachine/references/recipes_javascript.md` ran to its end. `javascript/test/ordinal.js` compares cross-validation, the grid and the
three searches, the covariate test, partial dependence, importance, interactions and both variable selections of an ordinal response with `bindings/reference/ordinal` (what R gives): without
additions, with a linear covariate and random intercepts, and with the cloglog link; every number with `==`. Also refusals. The same run covers the trees drawn to files of a model of log(y) and of the
models that the cross-validations of an ordinal response and of log(y) build: once each, with the sizes of R's files (`small_log` of `bindings/reference/illustrations`).

**The trees drawn to files** (`printTreeIllustrations`, 2026-12-23), `scripts/dev/run test-lang javascript` (the Node addon; all tests passed): `test/plots.js` checks the names of the files in the working directory and that each decodes to the width and height of R's file (`bindings/reference/illustrations`), R's message with verbose, that
the model has the same bytes with it on and off and that nothing is written by default, a heteroskedastic, an ordinal and a cross-validated model, and the refusals (three or more classes, models built
on the fits). The places and labels of the nodes are compared with R's in `cpp_tests/test_illustrations.py`, once for all languages. The WebAssembly build (`npm run build:wasm`, `node --test test/wasm.test.js`: 148 tests passed), whose `lib/browser.js` has no files, refuses the option before it fits.

On Linux x86-64 (Ubuntu 26.04 under WSL2), Node 22.22.1, engine 2.2.0:

- The addon, built with node-gyp 9 and g++ 15 with OpenMP against node-addon-api 8.9.2 (`node-gyp rebuild`): `node --test test/node.test.js`:
  **29 tests, 29 passed**.
- The WebAssembly build, made by `scripts/build_wasm.sh` with Emscripten 3.1.69 and run in Node: `node --test test/wasm.test.js`: **28 tests, 28 passed**
  (the one test less is "JavaScript goes on during a fit", which needs threads).
- Both run the same suite: the two reference models of `bindings/reference` fitted with 1 and with 4 threads and compared exactly (`deepEqual` on the
  numbers: predictions, credible and prediction intervals, the posterior draws of the first row, the draws of sigma^2, the split counts); the bytes of the
  fit equal `model.bart`; `model.bart` loaded predicts the same; every function once; that every option changes the model; missing values and unseen
  levels; levels sorted by bytes where JavaScript's own order differs; classes; files; cross-validation, the permutation test, variable selection;
  errors; a model that was freed; `onProgress` that reports, stops and throws; an `AbortSignal` (aborted before, by a timeout during a fit, and during
  predictions that wait for a thread); every figure described and rendered, and a decoded PNG file equal to the pixels.
  So the WebAssembly build gave the reference numbers bit for bit, as the addon did.
- `tsc -p test/tsconfig.json` (TypeScript 5.9.3): the declarations accept the uses of `test/types.test-d.ts` and refuse its wrong ones.
- `typedoc` 0.28: the API pages were generated without errors or warnings, into `docs/api`, with the vignette and its theory as project documents.
- `node scripts/build_readme.mjs`: the README ran from start to end; its outputs and images are what that run gave.
- The vignette, `docs/vignette.md` (the counterpart of R's vignette): `python3 scripts/check_vignette.py` on 2026-12-18 ran
  `node scripts/build_vignette.mjs` from start to end (about 2 minutes on one thread; every block, none stored from an earlier run), whose outputs
  and the images of `docs/images` are what that run gave, and then compared every number the vignette records with
  `bindings/vignette/r_outputs.txt` (R's vignette run with this engine): **all 75 equal R's to R's printed digits**, among them the cross-validated
  hyperparameters and out-of-fold errors, the permutation-test p values, the selected variables, the coverages of the intervals, the classification
  tables, Brier score and log loss. Two are compared in a weaker form, as the check says: the Shapiro-Wilk p value only to three decimals (the package
  has no such test; it is read from the title of the figure of the errors), and the partial-dependence prices against R's text, which rounds them to
  tens of dollars. Not reproduced, as the vignette says: the replicate models of `bartMachineArr`, the split probabilities of the sparse prior, R's full
  convergence diagnostics (only sigma^2's R-hat and ESS are compared), `var_selection_by_permute_cv`, and R's figure of the RMSE by up to 5,000 trees
  (the package defaults are run instead, and no number of it is compared).
- After `kFoldCv` learned lists of points (2026-12-18), the node and WebAssembly suites above were run again: 29 and 28 passed. The test
  "cross-validation" checks that a list of points gives the columns of the product grid that has them, that pairs of nu and q work, and the errors.
- `examples/browser/serve.js`: started, and its page and the `.wasm` file were fetched with the right content types.

The tests ran with 1 thread for most fits (the machine was shared; `BARTMACHINE_THREADS`), and with 4 threads where 1 and 4 are compared.

## Multiclass, the models built on the fits, and version 2 of the model file (engine of the 2.3.0 tree)

On 2026-12-18, Node 22.22.1, node-gyp 12.1.0, g++ 15, Emscripten 3.1.69, the engine re-vendored from the current tree (`npm run vendor`, with
`bart_model_file.*`, `bart_multiclass*` and `cpp/bart_wrapper_models.*`):

- `node --test test/node.test.js` (the addon, `node-gyp rebuild -j 1`): **61 tests, 61 passed**.
- `node --test test/wasm.test.js` (`scripts/build_wasm.sh`, one job): **60 tests, 60 passed**.
- Both against the reference files regenerated with the defaults of engine 2.3.0 (`sparse` on, `sample_k` -1; `options.txt` now lists them, and
  the tests read every setting from it). Earlier the same day, before the regeneration, the fits differed from the files made through the C
  interface (which did not yet take the engine's new defaults); a scratch run with the old defaults given gave their bytes exactly. That was
  reported and fixed in the shared layer, not here.
- Fitting each of the two reference models (1 and 4 threads in Node, and from records), each of the five kinds of `wrappers/` and each of the
  three multiclass methods gives the bytes of the reference file; the multiclass fits also the numbers of the `fit.` lines.
- Also, in both: loading each file of `wrappers/` gives every number of `<kind>_predictions.txt` exactly (1 and 4 threads in Node); loading
  each multiclass file gives every number of its predictions file (probabilities, their draws, intervals); loading `model.bart` and
  `model_v1.bart` (version 1) of both references predicts exactly, saves as version 2, and `toBytes({ version: 1 })` gives `model_v1.bart`;
  roles, trees, draws, columns, features, `confLevel`, `fitResults`, `estimates`, `free`; `bartMachineLoad`/`fromBytes` return the class of each kind; refusals
  (a wrong kind's class, missing values without `useMissingData`, unknown and misplaced options, `factorOrders`, `confLevel`, `overlapRule`, event
  codes, `addedWeights`, lengths, propensity scores, missing columns; for multiclass two classes, unknown classes, `classOrder` with another
  method, `method`, a multiclass option with two classes); options that change the model; progress, stopping by `onProgress` and by a signal.
- `tsc -p test/tsconfig.json`: the new declarations accept the uses of `test/types.test-d.ts` (wrappers, multiclass) and refuse its wrong ones.
- `typedoc` (from a scratch configuration that points at the private `@types/node`): no errors or warnings; pages for every new class.
- `node scripts/build_readme.mjs`: the README ran from start to end with the new sections (version 1 and 2; more than two classes; causal effects,
  survival, hurdle); its outputs are from that run.
- **The vignette** against R's outputs of the 2.3.0 tree (`bindings/vignette/r_outputs.txt`, 177 blocks): `python3 scripts/check_vignette.py` built `docs/vignette.md` on 1 thread (now with R's section "Models built on the fits": causal effects and the tidy table, survival on `lung` with curves,
  medians, RMST to 365 and the hazard ratio, competing risks, recurrent events, the hurdle model, and prior weights with constraints naming the added
  columns and missing values) and compared **90 numbers: 89 equal R's, 1 differs**. The one is a number of R's *text*, not of its outputs: the
  prices of the partial dependence on horsepower, which R's vignette still states as $9,570 and $11,320 while the model of this tree gives 9,394 and
  11,577 (R's prose was not regenerated). Not compared, and said so in the text: R's example of saving a model (it fits the data of R's subsection on
  Bayesian causal forests, which R draws and the repository does not hold), R's iris example of more than two classes (a sample that R draws), and
  R's subsections on the additions to the sampler, which the bindings do not wrap yet.
- Not repeated in this round: the browser example.

## Final R outputs of 2.3.0, the engine's reductions and errors, and arrays of models (2026-12-18)

- Suites after the engine's reductions, errors (`regressionErrors`, `classificationErrors`), `predictBartMachineArr` and `bartMachineArr` were added:
  `node --test test/node.test.js`: **66 tests, 66 passed**; `node --test test/wasm.test.js`: **65 tests, 65 passed**; `tsc` on the types: no
  errors. Among them: `bartMachineArr` of the reference fit with 2 more models, averaged, equals `bindings/reference/{regression,classification}/
  array_predictions.csv` exactly, in Node and in WebAssembly.
- **The vignette** against the final `bindings/vignette/r_outputs.txt` of 2.3.0 (97 blocks): `python3 scripts/check_vignette.py` built
  `docs/vignette.md` and compared **95 numbers in 56 blocks: every number equals R's**, with R's "Averaging Several Models" (line 2285), the saved
  model of "Model persistence" (lines 2319 and 2396) and "Interoperability with Other Languages" (line 3373) new. `scripts/build_readme.mjs` wrote
  `README.md` again (25 blocks).

## R's summary() through the engine's bart_summary (2026-12-19)

- `model.summary({ labels, probRuleClass })` and `numRows`: `node --test test/node.test.js`: **68 tests, 68 passed**; `test/wasm.test.js`: **67 tests,
  67 passed**; `tsc`: no errors. The summary test (Node and WebAssembly) compares the reference fit (1 thread; labels "1", "0"; `probRuleClass: 0.7`)
  and `model.bart` loaded with `bindings/reference/*/summary_*.txt`, the build time masked: equal.
- The vignette prints R's summaries with `model.summary()`: `python3 scripts/check_vignette.py`: the whole text of blocks 599, 1562, 2544 and 2609
  equals R's, and **every number equals R's** (73 numbers and 4 summaries). `README.md` (made again) shows `model.summary()`.

## Option names of R's 2.1.0 scheme, and reduce made internal (2026-12-19)

After the renames (`confLevel`, `numDrawsPerRow`, `treeCounts`, `probRuleClass` in `predictClass`, the getter `WrapperModel.confLevel`; the C++ of the
addon and of WebAssembly too) and with `reduce` no longer exported (kept under `Symbol.for("bartmachine.internal")` for the tests and the
vignette), the engine re-vendored (the C struct field is now `conf_level`), the addon rebuilt (`node-gyp rebuild`) and WebAssembly rebuilt
(`scripts/build_wasm.sh`, Emscripten):

- `npm test`: **135 tests, 135 passed** (the addon and WebAssembly, the reference tests included); `tsc -p test/tsconfig.json`: no errors.
- `python3 scripts/check_vignette.py` (`BARTMACHINE_THREADS=4`): **every number equals R's**. `node scripts/build_readme.mjs`: the README ran
  from start to end.

## Convergence diagnostics, the nodes, the linearity test and the early stop of permutation tests (2026-12-22)

After `bartMachineConvergenceDiagnostics` / `ConvergenceDiagnostics`, `leaves`, `nodePredictionTrainingDataIndices`, `getProjectionWeights`, `extractRawNodeData`, the option `keepLeafYAvg`,
`covImportanceTest`'s `stopAlpha`, `linearityTest`, `olsResiduals` and `dummifyData` were added to the addon, to WebAssembly and to `lib/api.js`,
the engine re-vendored (`npm run vendor`, the tree of 2026-12-22 08:37), the addon rebuilt (`node-gyp rebuild`, g++ 15.2) and WebAssembly rebuilt
(`scripts/build_wasm.sh`, Emscripten 3.1.69), on Node 22.22.1:

- `npm test`: **169 tests, 169 passed** (85 for the addon, 84 for WebAssembly). `test/diagnostics.js`, the port of Python's
  `tests/test_diagnostics.py`, runs in both: of the two reference models, every number of `bart_machine_convergence_diagnostics()` against
  `bindings/reference/*/convergence_*_values.txt` (with `===`, NaN equal to NaN) and its text against `convergence_*.txt`, line for line: of the
  fit (R's defaults, 50 rows), of `model.bart` loaded (no rows), and for the regression of the rows 5, 1, 60, 22, 37 with other thresholds and
  `maxRowsShown` 1 and of the fit with 3 chains, `thin` 2 and dispersed starts at 7 rows; `olsResiduals`, `dummifyData` (its features too),
  `getProjectionWeights` (1 and 3 threads, and of the loaded model), `nodePredictionTrainingDataIndices` (the counts and the first two samples), `extractRawNodeData` of samples 1 and 40
  (all 13 columns, with and without the training data, and of the loaded model) against `nodes/regression.txt` and `nodes/classification.txt`;
  that `leaves` agrees with `nodePredictionTrainingDataIndices` everywhere; that `keepLeafYAvg` leaves the bytes of `model.bart`; the early stop with `stopAlpha` 0.2 (1 and
  3 threads) and `linearityTest` of `wrappers/data.csv` (1 and 4 threads) against `nodes/regression.txt` and `nodes/linearity.txt`, bit for bit;
  and the refusals. All equal R's. "every option is used" now lists `keepLeafYAvg` among the options that do not change the model.
- `tsc -p test/tsconfig.json` (TypeScript 5.9.3): no errors, with the new uses and refusals in `test/types.test-d.ts`.
- `node scripts/build_readme.mjs` (`BARTMACHINE_THREADS=4`): the README ran from start to end, with the new examples. Its other outputs that changed
  (classification, the models built on the fits, and `numSamples: 0` among the defaults) come from the re-vendored engine, not from this change.
- Not run again: the vignette check (`scripts/check_vignette.py`) and `typedoc`.

## Messages, cross-validation, the searches, tree counts and split probabilities (2026-12-22)

Node 22.22.1, g++ 15.2.0, Emscripten 3.1.69, on Linux x86-64 (WSL2):

- `scripts/dev/run test-lang javascript` (the addon): **117 tests, 117 passed**, and the recipes of the Agent Skill
  (`skills/bartmachine/references/recipes_javascript.md`) as one module.
- `scripts/build_wasm.sh`, then `node --test test/wasm.test.js`: **116 tests, 116 passed**.
- The new `test/studies.js` runs in both and compares every result of `bindings/reference/studies` with `===`, but the scaled projection weights to a
  relative 1e-10, and the texts line for line: `kFoldCv`, `bartMachineCV` over the grid, with more settings, and by the random, halving and Bayesian search,
  `varSelectionByPermuteCv`, `getVarCountsOverChain` and `getVarPropsOverChain` by trees, `splitProbabilities`, `splitConcentrations`, `getProjectionWeights` with
  `regressionKludge`, the diagnostics of the three multiclass methods, and `bartMachineCV` of three classes. Also: `verbose` on and off, refusals, and stopping
  `bartMachineCV` and `varSelectionByPermuteCv` with `onProgress`.
- `tsc -p test/tsconfig.json` (TypeScript 5.9.3): no errors, with the new uses and refusals in `test/types.test-d.ts`.
- Not run again: `scripts/build_readme.mjs` (the README's new sections have no code blocks), the vignette and `typedoc`.

## R's names, the checks of the noise and the multiclass functions (2026-12-23)

Node 22.22.1, g++ 15.2.0, on Linux x86-64 (WSL2), after the functions and options took R's names:

- `scripts/dev/run test-lang javascript`: `node --test test/node.test.js`: **148 tests, 148 passed**, and the recipes of the Agent Skill
  (`skills/bartmachine/references/recipes_javascript.md`), as one program. New: `bartPredictForTestData` (the reference's predictions, and the errors that the engine
  gives of them), `bartMachineGetSdPosterior`, `pdPlot` with and without its figure; partial dependence, importance and the permutation test of three or more classes,
  and the checks of the noise, against `bindings/reference/checks`; the plot of `checkAssumptionHomoskedasticity` shows the residuals that were tested, in sample and
  out of fold; the old names are gone.
- The WebAssembly build, made by `npm run build:wasm`: `node --test test/wasm.test.js`: **147 tests, 147 passed**.
- `tsc -p test/tsconfig.json`: no errors. `node scripts/build_readme.mjs`: the README ran from start to end.
- Not run again: the vignette, whose source still has the names of before, `typedoc` and the page of `examples/browser`.

## Not run

- **The browser example in a browser.** Headless Chrome 159 returned an empty document on this machine in three attempts, so the page, its Web Worker and
  the canvas were not seen working. What the worker calls (`lib/browser.js`, fits, `plots`, `pixels()`, `toBytes()`) is what `test/wasm.test.js` runs
  in Node. Stopping a fit by ending the worker was not tried.
- Any browser's own WebAssembly engine (the tests use Node's V8), `load(url)` with `fetch`, bundlers, and CDNs.
- macOS and Windows; Node 20 and 24; the `prebuilds/` made by prebuildify; `npm install` from the registry (npm's client could not use this machine's
  proxy, so the development packages were fetched another way and `npm ci` was not run); `npm publish`.
- The build without OpenMP on macOS (`scripts/openmp.cjs`), and MSVC.
