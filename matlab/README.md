# bartmachine for MATLAB and GNU Octave

Bayesian additive regression trees (BART) for regression and classification, with credible and prediction intervals, missing values, variable
selection, cross-validation, partial dependence and the plots of the R package. The toolbox is the C++ engine of the R package
[bartMachine](https://github.com/kapelner/bartMachine) behind a MEX file: the same data, options and seed give the same model, bit for bit, as in R,
Python, JavaScript, Ruby and the other languages, and a model saved in one is read by all.

```matlab
X = rand(200, 3);  y = 10 * sin(pi * X(:, 1) .* X(:, 2)) + randn(200, 1);
model = bartmachine.bartMachine(X, y, 'Seed', 1, 'NumChains', 4);

model                                                       % R's print(model): its summary (also summary(model))
yhat = predict(model, X);                                   % the posterior mean
ends = calcPredictionIntervals(model, X, 'ConfLevel', 0.9);      % for new responses
plotConvergenceDiagnostics(model);
bartMachineSave(model, 'model.bart');                                  % for any language
```

## Installing

**MATLAB (R2023b or later), nothing to compile:** download `bartmachine-X.Y.Z-full.mltbx` from the
[GitHub release of bartMachine](https://github.com/kapelner/bartMachine/releases) with the tag `matlab-vX.Y.Z` and open it in MATLAB, or run

```matlab
matlab.addons.toolbox.installToolbox('bartmachine-X.Y.Z-full.mltbx')
bartmachine.engineVersion()                                 % the toolbox is on the path and its MEX file loads
```

The compiled MEX files are inside: Windows, Linux (x86-64, glibc 2.35 or later, as in Ubuntu 22.04, and `libgomp.so.1`), and macOS 11 or later on Apple
silicon and Intel. On another system, or where the MEX file does not load, the toolbox says so and asks you to compile it: go to its folder and
run `make`, as below. The macOS files are not notarized by Apple; if macOS blocks the one you downloaded, the error message has the command that
allows it.

**MATLAB, compiling it yourself:** `bartmachine-X.Y.Z-sources-only.mltbx` is the same toolbox without the MEX files. After installing it, compile once.
That needs a C++17 compiler (`mex -setup C++`):

```matlab
cd(fileparts(fileparts(which('bartmachine.bartMachine')))); make
```

The two files are one toolbox to MATLAB, so it never has both. To change from one to the other, first uninstall the one you have
(`matlab.addons.uninstall('bartmachine')`): MATLAB R2026b otherwise keeps it and says nothing.

**Octave:** install the Octave package of a release with `pkg`, which compiles the MEX file (a C++17 compiler is needed), then load it:

```octave
pkg install "https://github.com/kapelner/bartMachine/releases/download/matlab-v2.4.0/bartmachine-2.4.0.tar.gz"
pkg load bartmachine
```

(There is no release yet. Until the first, `foreign_language_releases/ready_releases.sh matlab octave` builds these files from a checkout, the full
toolbox with the Linux MEX file only. Or use a
checkout, as follows.)

**From a checkout, MATLAB (R2019b or later) or Octave:**

1. Put this folder (the one that holds `+bartmachine`) on the path: `addpath('/path/to/bartMachine/matlab')`.
2. Compile the MEX file once: `make`. It needs a C++17 compiler: `mex -setup C++` in MATLAB; Octave (7 or later) uses the
   compiler it was built with. In a checkout of the repository, copy the engine first: `python3 bindings/vendor.py matlab/engine`.

`make('noopenmp')` builds without OpenMP (one thread, same results), which is also what happens on macOS. In MATLAB, Ctrl+C stops a running call
through `utIsInterruptPending`, an undocumented function of MATLAB's own library; `make('nointerrupt')` builds without it. In MATLAB on Linux, GCC's
C++ runtime is linked statically, as MATLAB's own can be older than the compiler's; `make('shared')` links the shared one.

## Documentation

- `doc/GettingStarted.m`, the guide: a worked regression with intervals and checks of convergence, classification, missing values, variable
  importance and selection, cross-validation, partial dependence, saving models, more than two classes, causal effects, survival and
  hurdle models, speed and how to cite. With `doc` on the path,
  `publish('GettingStarted.m')` makes a page with its output and figures.
- `doc/Vignette.m`, the counterpart of the vignette of the R package: its sections, data, settings and seeds, with the theory of BART and its
  appendix, and every number R's vignette prints (`doc/check_vignette.py` runs it in Octave and compares them). Run `publish('Vignette.m')` or
  `run('Vignette.m')` from the folder `doc`; it reads the data in `bindings/vignette/data` of the repository and downloads `Pima.te` once.
- `Contents.m` lists every function; `help bartmachine.bartMachine`, `help bartmachine.BartModel` and the help of every function and method say the rest.

## Data and options

Data are a numeric matrix, a table (MATLAB), or a struct with a field per column (MATLAB and Octave). Columns of texts (cellstr, string,
categorical) are factors; `NaN`, `<undefined>`, `<missing>` and `''` are missing values, which need `'UseMissingData', true`. Options are name-value
pairs in the manner of MathWorks' functions, such as `'NumTrees', 100`; names are taken without regard to case and underscores, so R's
`num_trees` works too. Their defaults are the engine's: `bartmachine.defaultOptions()`.

## More than two classes, and the models built on the fits

A response with three or more classes makes a `bartmachine.MulticlassModel`, as R's `bartMachine` does (`'MulticlassMethod'`: `'probit_independent'`, the
default, `'sequential'` with `'ClassOrder'`, `'probit'` with `'ReferenceClass'`, `'logit'`, multinomial logistic regression); `predict` gives rows x classes of probabilities, and the file holds
the labels. Its `pdPlot` and `investigateVarImportance`, and `bartmachine.covImportanceTest` of such a response, are R's `pd_plot()`,
`investigate_var_importance()` and `cov_importance_test()` of these models. `bartmachine.bartMachineCausal`, `bartMachineSurvival`, `bartMachineCompetingRisks`, `bartMachineRecurrent`, `bartMachineHurdle` and `bartMachineCount` are R's `bart_machine_causal`,
`bart_machine_survival`, `bart_machine_competing_risks`, `bart_machine_recurrent`, `bart_machine_hurdle` and `bart_machine_count`, computed by the same engine; they return
a `bartmachine.WrapperModel`, whose `predict` gives a struct of results under R's names. `bartmachine.bartMachineLoad` returns the class of a file's kind.
`toBytes(model, 1)` and `bartMachineSave(model, path, 'Version', 1)` write the layout of bartMachine 2.2.

```matlab
causal = bartmachine.bartMachineCausal(X, treatment, y, 'Seed', 1, 'NumChains', 4);
s = summaryValues(causal);        % s.estimates: ATE, ATT, ATC by estimate, sd, lower, upper
r = predict(causal, Xnew);        % r.cate_mean, r.cate_lower, ...
counts = bartmachine.bartMachineCount(X, claims, 'Exposure', years, 'Family', 'negative_binomial', 'Seed', 1);
r = predict(counts, Xnew, 'Exposure', 10);   % r.mean, r.pi_lower, r.pi_upper, r.prob_zero
survival = bartmachine.bartMachineSurvival(X, time, event, 'NumTimePoints', 20, 'Seed', 1);
curves = predict(survival, Xnew); % curves.survival_mean (times x rows), curves.rmst_mean, ...
```

## Diagnostics, tests and the nodes

`bartMachineConvergenceDiagnostics(model, X)` is R's `bart_machine_convergence_diagnostics()` (`disp` shows R's text); `bartmachine.linearityTest` and
`'StopAlpha'` of `bartmachine.covImportanceTest` are R's `linearity_test()` and `stop_alpha`; `leaves`, `nodePredictionTrainingDataIndices`, `getProjectionWeights` and
`extractRawNodeData` give R's `node_prediction_training_data_indices()`, `get_projection_weights()` and `extract_raw_node_data()`. A model does not keep
its training data, so these take them.

```matlab
d = bartMachineConvergenceDiagnostics(model, X)                        % R-hat, ESS and Geweke z of sigma^2, the leaves and f(x) at 50 rows
t = bartmachine.linearityTest(X, y, 'StopAlpha', 0.05);      % t.PValue
nodes = extractRawNodeData(model, X, 'G', 1);                    % a struct of 13 columns, a row per node
w = getProjectionWeights(model, X, X(1:5, :));                  % 5 x 200: the weight of each training row
```

`checkAssumptionHomoskedasticity(model, X)`, `checkAssumptionIndependence(model, 'Order', time, 'Groups', site, 'Coordinates', place)` and `checkAssumptionErrorNormality(model)` are R's
`check_assumption_*()`: the tests of the assumptions about the noise, a row each in `check.Table`; the first and the last also draw
R's plot of the residuals (`'Plot', false`: no plot). `summaryValues(model)` has the numbers of R's `summary()`,
`tidy(model)` and `glance(model)` are R's `tidy()` and `glance()`; a causal model also has `tidy` and `augment`.

`checkCalibration(model, X)`, `logPredictiveDensity`, `checkPosteriorPredictive`, `checkSurvivalPredictions`, `checkCausalAssumptions`, `checkSystematicErrorRegions` and `checkExtrapolation(model, X, newData)`
are R's checks of a fitted model (`check_calibration()` and so on), for every kind of model that R's take. `X` is the training data, not needed with `'NewData'` and `'NewY'`. Each gives a `bartmachine.ModelCheck`: R's
tables as properties, R's text when it is shown, R's figures (`plot(check)`). `help bartmachine.CheckedModel` has the options.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `CoverageByPrediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

## Linear parts, random intercepts, censored and ordinal responses, causal forests

`bartmachine.bartMachineExtended` is R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `quantile` or `nonparametric_errors`;
`bartmachine.bartMachineOrdinal` that with an ordered factor (`bartmachine.bartMachine` calls it for an ordinal categorical of more than two categories); both return a
`bartmachine.ExtendedModel`. `bartmachine.bartMachineBcf` is `bart_machine_bcf()` and returns a `bartmachine.BcfModel`.
`bartMachineConvergenceDiagnostics(model, X)` of an `ExtendedModel` checks the chains as R does, f(x) with the linear part and the intercepts.

```matlab
grouped = bartmachine.bartMachineExtended(X, y, 'LinearCovariates', 'age', 'RandomIntercepts', 'school');
r = predict(grouped, Xnew);                           % r.mean, intervals, r.sd_mean; getLinearPart(grouped)
q90 = bartmachine.bartMachine(X, y, 'Quantile', 0.9);  r = predict(q90, Xnew);   % the 0.9 quantile of y instead of its mean
skewed = bartmachine.bartMachine(X, y, 'NonparametricErrors', true);  e = getErrorDensity(skewed);  plot(e.grid, e.density)   % errors that are not normal
aft = bartmachine.bartMachineExtended(X, log(time), 'Censored', event == 0);  curves = bartMachineAftSurvival(aft, Xnew, [1 2 5]);
ordered = bartmachine.bartMachineOrdinal(X, grade, 'Levels', {'low', 'mid', 'high'});     % predict gives class_probs
tuned = bartmachine.bartMachineCV(X, grade, 'Levels', {'low', 'mid', 'high'});  pdPlot(tuned.model, X, 'age', [30 50 70]);
forest = bartmachine.bartMachineBcf(X, treatment, y);  estimates(forest), effects = bcfEffects(forest, Xnew);
```

With `'Levels'` (or an ordinal categorical) `kFoldCv`, `bartMachineCV`, `covImportanceTest`, `investigateVarImportance`, `interactionInvestigator`, `varSelectionByPermute` and
`varSelectionByPermuteCv` do what R does with an ordered factor, also with `'LinearCovariates'` and `'RandomIntercepts'`. They compare models by the ranked probability score
(`'LossFunction', 'rps'`), which is aware of the order of the levels.

## Building in the background

With `'Wait', false`, R's `wait = FALSE`, `bartMachine` and the other functions that build a model, `bartMachineCV` among them, return a `bartmachine.BartMachineBuild` at once, while threads
of the engine build the model:

```matlab
build = bartmachine.bartMachine(X, y, 'NumSamples', 100000, 'Seed', 1, 'NumChains', 4, 'Wait', false);
p = bartMachineProgress(build);  p.Progress          % also NumSamplesCompleted, TimeRemainingEstimate, Convergence, SamplingError; build shows R's text
bartMachineWatch(build, 'TimeDelayInSeconds', 1);    % plots the draws of every chain in one window until they are done; Ctrl+C ends only the watching
bartMachineStop(build);                              % enough: use the draws that there are
model = bartMachineWait(build);
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in there is none, and
`bartMachineWait` is an error. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and `bartMachineCV`
its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. For `bartMachineCV`, `[model, cv] = bartMachineWait(build)`.
Clearing the build gives it up. The convergence and the sampling error are those of the models of `bartMachine` (up to two classes), `bartMachineExtended` and `bartMachineOrdinal`; they can take
a second or two, so a loop that polls asks with `'Convergence', false`. `bartMachineWatch`, R's `bart_machine_watch()`, is for the same models; with `'Once', true` it plots once.

## Tuning, selection and messages, as in R

| R | Here |
|---|---|
| `k_fold_cv()` | `bartmachine.kFoldCv(X, y, grid, 'KFolds', 5, 'LossFunction', 'brier')`: out-of-fold predictions, R's errors, `Folds` and `Best` |
| `bartMachineCV()` | `[model, cv] = bartmachine.bartMachineCV(X, y, 'NumTreesCvs', ..., 'Search', 'bayesopt', 'SearchBudget', 10)`, also with `'SampleKCvs'`, `'SparseCvs'`, `'HeteroskedasticCvs'`: `cv.CvStats`, `cv.Folds`, `cv.CvTrials` |
| `var_selection_by_permute_cv()` | `bartmachine.varSelectionByPermuteCv(X, y, 'KFolds', 5)`: `BestMethod`, `ImportantVars`, `ErrorByMethod`, `Folds` |
| `get_var_counts_over_chain(type = "trees")` | `getVarCountsOverChain(model, 'Type', 'trees')`, `getVarPropsOverChain(model, 'Type', 'trees')` |
| `bart_predict_for_test_data()` | `bartPredictForTestData(model, Xnew, ynew)`: the predictions with their errors |
| `bart_machine_get_sd_posterior()` | `bartMachineGetSdPosterior(model, Xnew)` of a heteroskedastic model |
| `pd_plot()` | `pd = pdPlot(model, X, 'x1', values)`: the values, the averages and the figure (`'Plot', false`: no figure) |
| `fit$split_probs`, `fit$split_concentrations` | `splitProbabilities(model)`, `splitConcentrations(model)` |
| `get_projection_weights(regression_kludge = TRUE)` | `getProjectionWeights(model, X, Xnew, 'RegressionKludge', true, 'Y', y)` |
| `verbose = TRUE` | `'Verbose', true` prints R's messages; R's warnings, such as unknown features of new data, are `warning`s. Off by default |
| `print_tree_illustrations = TRUE` | `'PrintTreeIllustrations', true` draws the trees of a new model to PNG files in the working directory, one per posterior sample. Off by default |

## Indexing

Every index the toolbox takes or returns is from 1, as MATLAB indexes: posterior samples (`'G'`), the trees, nodes, daughters and split
features of `extractRawNodeData` (the root of the first tree is tree 1, node 1), the leaf numbers of `leaves`, features and columns given by number
(`pdPlot`, `'Covariates'` of `bartmachine.covImportanceTest`), the rows of `bartMachineConvergenceDiagnostics` (`'Rows'`, and `row`, `rows`, `chains_f` of
its results), the fold labels of `bartmachine.kFoldCv` (1, ..., `KFolds`) and its `Best` (a point of the grid), the
`class` of the diagnostics of a `MulticlassModel` and of the predictions of an ordinal model, the subjects of the person-time records (`record_subject`) and
the positions in the grid of times (`record_time`). `NaN` marks none (the `left` and `split_feature` of a leaf). The depth of a node is a count,
not an index: 0 at the root.

## MATLAB and Octave

The same code runs in both. The MEX file uses the classic C interface of MEX (`mex.h`), which Octave has, and the helpers are in the subpackage
`+bartmachine/+internal`, because Octave does not look into `private` folders of a package. What differs:

- Tables, categorical and string arrays exist only in MATLAB; in Octave use a struct of columns and cellstr.
- Storing a model in a MAT-file with the built-in `save` works in MATLAB (`saveobj` and `loadobj`). In both, `bartMachineSave(model, path)` writes the engine's
  file.
- Octave draws the plots with its own graphics; without a display it uses gnuplot.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Tests

```matlab
addpath('tests'); runTests
```

runs every test in MATLAB or Octave, the reference models of `../bindings/reference` included, which are compared exactly.
[TESTED.md](TESTED.md) says what was run, and where.

## Citing

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)

MIT license. The compiled engine contains parts of Boost (BSL 1.0) and xoshiro (public domain): see `engine/LICENSES`.
