# bartMachine for PHP

Bayesian Additive Regression Trees (BART) for regression and classification: predictions with credible and prediction intervals, missing values
handled inside the trees, variable importance and selection, cross-validation, partial dependence and plots. The computation is done by the C++
engine of the R package [bartMachine](https://github.com/kapelner/bartMachine), called through PHP's FFI extension, so the results are the same,
to the last bit, as in R and every other language the engine has a package for.

```php
use Kapelner\BartMachine\{Bart, DataTable, Options};

$x = DataTable::fromColumns(['age' => $age, 'income' => $income, 'region' => $region]);
$model = Bart::bartMachine($x, $y, new Options(numChains: 4, seed: 1), numThreads: 4);
$mean = $model->predict($newData);
$future = $model->calcPredictionIntervals($newData, 0.95);
echo $model->summary();   // R's summary(): the settings, the fit, the convergence
$model->bartMachineSave('model.bart');
```

## Causal effects, survival, competing risks, recurrent events, hurdle models, counts

`WrapperModel` has the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`, `bart_machine_survival()`,
`bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`. Their results are `Results`, arrays by R's names;
the files they save are read by R and every other package, and `Bart::bartMachineLoad()` reads a file of any kind.

```php
use Kapelner\BartMachine\{Bart, Options, WrapperOptions};

$causal = Bart::bartMachineCausal($x, $treatment, $y, new Options(numChains: 4, seed: 1), numThreads: 4);
$estimates = $causal->summaryValues()['estimates'];                     // a Matrix: ATE, ATT, ATC by mean, sd, lower, upper
$cate = $causal->predictCausal($newData)['cate_mean'];
$causal->bartMachineSave('causal.bart');
echo Bart::bartMachineLoad('causal.bart')->kind->label(), "\n";              // causal
$counts = Bart::bartMachineCount($x, $claims, new Options(seed: 1), new WrapperOptions(family: 'negative_binomial', exposure: $years));
$upper = $counts->predictCount($newData, exposure: 10.0)['pi_upper'];     // of a new count over 10 years
```

A response of three or more classes makes a `MulticlassModel` (`Bart::bartMachine()` or `Bart::bartMachineMulticlass()`), as in R's `bartMachine()`, whose
file holds its class labels. It has R's other studies too: `pdPlot` (its figure has a panel per
class), `investigateVarImportance` by forest, and `MulticlassModel::covImportanceTest`.

- [docs/guide.md](docs/guide.md): a worked regression, classification, missing values, variable selection, cross-validation, partial dependence,
  plots, saving models, the models built on the fits, threads. Its code is run and its outputs are real.
- [docs/vignette.md](docs/vignette.md): the counterpart of the R package's vignette, every example of R's article with the same data, seeds and
  numbers, in PHP (`python3 docs/run_vignette.py` runs it and compares its numbers with R's).
- [docs/web-servers.md](docs/web-servers.md): FFI is restricted on web servers; how to preload this package.
- [docs/stopping.md](docs/stopping.md): time limits and progress functions, and what is safe where.
- The classes have PHPDoc; `phpdoc -d src -t docs/api` (phpDocumentor) makes pages of it.
- [TESTED.md](TESTED.md): what was tested, where, and what was not.

## Linear parts, random intercepts, censored and ordinal responses, heteroskedastic noise, causal forests

`ExtendedModel` has R's `bartMachine()` with `linear_covariates`, `random_intercepts`, `censored` or `y_upper`, `heteroskedastic`, `quantile`, `nonparametric_errors` (`getErrorDensity()`), or an ordered factor
as the response; `BcfModel` is a Bayesian causal forest, R's `bart_machine_bcf()`. Their results are `Results`, and `Bart::bartMachineLoad()` reads their files too.
Only `Bart::bartMachineExtended()` takes nonparametric errors (`Options::$nonparametricErrors`): `Bart::bartMachine()` and all other functions refuse them.
A quantile of the response instead of its mean (`Options::$quantile`) is for `Bart::bartMachineExtended()` and `Bart::kFoldCv()`, whose errors are then the check loss; it has credible but no prediction intervals.

```php
$mixed = Bart::bartMachineExtended($x, $y, $options, new ExtendedOptions(linearCovariates: ['age'], randomIntercepts: 'clinic'));
$mean = $mixed->predict($newData)['mean'];
$bcf = Bart::bartMachineBcf($x, $treatment, $y, BcfModel::defaultOptions()->with(seed: 1));                // R's defaults for causal forests: 200 trees
                                                                          // missing covariates are imputed: BcfOptions::$impute
$effects = $bcf->summaryValues()['estimates'];                             // a Matrix: ATE, ATT, ATC by mean, sd, lower, upper
```

`$mixed->bartMachineConvergenceDiagnostics($x)` checks the chains as R does, f(x) with the linear part and the intercepts.
`Bart::bartMachineOrdinal()` takes the labels in their order, `bartMachineAftSurvival()` gives the survival curves of a censored model, and
`bartMachineGetSdPosterior()` the draws of the standard deviation of heteroskedastic noise.

What R does with many ordinal models needs the same labels: with `labels` (and, if there are any, `extendedOptions`), `kFoldCv()`, `bartMachineCV()`,
`covImportanceTest()`, `investigateVarImportance()`, `interactionInvestigator()`, `varSelectionByPermute()` and `varSelectionByPermuteCv()` take the label of every
row as the response. They compare models by the ranked probability score (`'rps'`), which is aware of the order of the levels.

```php
$levels = ['low', 'middle', 'high'];
$tuned = Bart::bartMachineCV($x, $grade, $options, labels: $levels)->model;
$test = Bart::covImportanceTest($x, $grade, $options, ['age'], 100, labels: $levels);      // Plots::covImportanceTestOrdinal($test)
$shown = $tuned->pdPlot($x, 'age', [30, 50, 70]);                                      // $shown->averages['high'], $shown->figure
```

## Building in the background

With `wait: false`, R's `wait = FALSE`, `Bart::bartMachine` and the other functions that build a model, `bartMachineCV` among them, return a `BartMachineBuild` at once, while threads of the
engine build the model. Its `bartMachineWait` returns what `wait: true` returns, a model or, for `bartMachineCV`, a `CvFit`, which with a seed is the same.

```php
$build = Bart::bartMachine($x, $y, $options, numThreads: 4, wait: false);
$share = $build->bartMachineProgress()->progress;   // also numSamplesCompleted, timeRemainingEstimate, convergence, samplingError; echo $build
$build->bartMachineWatch(1.0, function ($now) { $now->figure->savePng('build.png', 800, 550); });   // plots the draws of every chain until they are done
$build->bartMachineStop();                          // enough: use the draws that there are
$model = $build->bartMachineWait();                 // timeLimit: ends the waiting, not the build
```

A stopped model has the draws made after the burn-in, the same number from every chain: it is the model that a run with its samples and chains gives. Stopped in the burn-in there is none, and
`bartMachineWait` throws. The forests of several classes, types of event or parts of a hurdle model stop with the same draws. A causal model needs its propensity scores and `bartMachineCV`
its choice of the setting: stopped before, there is no model; stopped later, only the outcome model or the last model has fewer draws. The convergence and the sampling error, which
`bartMachineProgress(convergence: false)` leaves out, are those of `bartMachine` for up to two classes, `bartMachineExtended` and `bartMachineOrdinal`. A build ends when its object does, so at the
latest with the script or the request.

`bartMachineWatch`, R's `bart_machine_watch()`, is for the same models as the convergence. Its function gets the plot of sigma^2, or the number of leaves, of every chain by iteration, a `Figure`,
with the progress and the draws, until the build has ended or the function returns `false`; `null` instead of the seconds between two plots plots once. It returns the last progress, with its
`figure` and `draws`.

## Cross-validation as in R, and R's messages

`Bart::bartMachineCV()` is R's `bartMachineCV()`: it tries settings by cross-validation and builds the model of all rows with the best one.

```php
$tries = new CvOptions(numTreesCvs: [50, 200], kCvs: [2, 3, 5], kFolds: 5);                      // or search: 'bayesopt'; also sampleKCvs, sparseCvs, heteroskedasticCvs
$tuned = Bart::bartMachineCV($x, $y, new Options(seed: 1), $tries, numThreads: 4, verbose: true);
$errors = $tuned->cvStats['oos_error'];                            // of the settings tried, best first
$mean = $tuned->model->predict($newData);
```

`Bart::kFoldCv()` is `k_fold_cv()` at every point of a grid (for two classes the Brier score decides, as in R), and
`Bart::varSelectionByPermuteCv()` is `var_selection_by_permute_cv()`. `printTreeIllustrations: true` draws the trees of a new
model to PNG files in the working directory, one per posterior sample. `verbose: true` prints R's messages and raises its warnings as `E_USER_WARNING`;
without it nothing is printed.

For regression, `lossFunction: 'log_density'` of both chooses by minus the mean log predictive density of the held-out responses, on the scale of y, which judges the whole
predictive distribution, not only its mean (`$logDensity`, `$pointwiseLogDensity` of `kFoldCv()`). `heteroskedasticCvs: [false, true]` of `CvOptions` compares models with a
constant variance of the noise with heteroskedastic ones, by that loss unless another is given, and `extendedOptions: new ExtendedOptions(heteroskedastic: true)` of both functions
makes all models heteroskedastic. The tuned model is an `ExtendedModel` if the chosen setting is heteroskedastic.

## The assumptions about the noise, and a model as numbers

R's `check_assumption_homoskedasticity()`, `check_assumption_independence()` and `check_assumption_error_normality()` test, for a regression that was just fitted,
whether its noise is as the model assumes; a small p-value speaks against it. The checks of homoskedasticity and normality also make R's plot of the
residuals, `figure` of the result, unless `plot` is false.

```php
$p = $model->checkAssumptionHomoskedasticity($x, seed: 1)->test('white')->pValue;   // and breusch_pagan, bart
$model->checkAssumptionIndependence(groups: $clinic);                          // or order:, coordinates:
$model->checkAssumptionErrorNormality();
$row = $model->glance();                                             // rmse, rSquared, rhat, ...
$use = $model->tidy();                                               // how much the trees use every feature
$rmse = $model->bartPredictForTestData($newData, $newY)->regressionErrors->rmse;     // predictions of a test set and their errors
```

`summaryValues()` is the list that R's `summary()` returns; a causal `WrapperModel` has R's `tidy()` and `augment()`.

## Is the model right?

R's checks of fitted models are methods of every class of models. They predict each row by models of the other folds, or predict new data (`newData:`, `newY:`), and give R's numbers for the same
seed. `echo $check` prints what R prints; its tables are lists of rows (`$check->table`), and `figure`, or `figures`, has R's plots.

| Method | What it shows |
|---|---|
| `checkCalibration($x)` | whether predicted probabilities are the shares that occur, or the responses are where their predictive distributions have them |
| `logPredictiveDensity($x)` | the log density of held-out responses, to compare models |
| `checkPosteriorPredictive($x, $statistics)` | statistics of the responses, your own functions too, against those of responses that the model simulates |
| `checkSystematicErrorRegions($x)` | regions of the predictors where the predictions are too low or too high on average |
| `checkExtrapolation($x, $newData)` | which new rows are unlike the training data |
| `checkSurvivalPredictions($x)` | discrimination, Brier score and calibration of a survival model |
| `checkCausalAssumptions($x)` | overlap, balance and sensitivity of a causal model |

`$x` is the training data, which a model does not keep; it can be null where new data are given. A model that a check does not support is an `InvalidArgumentException` that says why.

## Indexing

Every index this package takes or returns counts from 0, as PHP's lists do: rows (the `rows` of `Model::bartMachineConvergenceDiagnostics()` and the
`row`, `rows` and `chains_f` of its results), folds (0 to k - 1), posterior draws, trees,
nodes, daughters, features (`extractRawNodeData()`'s `tree`, `node`, `left`, `split_feature`; the leaves of `leaves()`) and points of a grid. The
depth of a node is a count, 0 at the root. `record_time` of the person-time records (`WrapperModel::fitResults()`,
`WrapperModel::predictRecurrent()`) is the position in the grid of times from 0, as every other index. R's printed texts
(`ConvergenceDiagnostics::$text`) keep R's row numbers, from 1. Event types are codes (1, 2, ...), not indexes. So are the numbers of folds
and regions in the results of the checks of fitted models, from 1 as in R; `nearest` of `checkExtrapolation()` is an index of a row, from 0.

## Requirements and installing

PHP 8.1 or later with the extension `ffi`; `gd` only for `Figure::image()`, OPcache only for preloading on a web server.

```sh
composer require kapelner/bartmachine
vendor/bin/bartmachine-build     # compiles the engine into the package, if it has no library for your platform (CMake, a C++17 compiler)
```

Version 2.4.0 is not on Packagist yet.

## The native library

The engine is a C library (`libbart.so`, `libbart.dylib`, `bart.dll`). It is looked for in this order:

1. the file that the environment variable `BARTMACHINE_LIBRARY` names,
2. `lib/<os>-<arch>/` in the package (`linux-x86_64`, `darwin-aarch64`, `windows-x86_64`, ...),
3. the library path of the system.

The engine uses OpenMP for its threads, so its runtime (`libgomp` on Linux) must be on the machine.

## For AI coding agents

- This package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
  files are read by every other language of bartMachine. R's documentation and its [`llms.txt`](https://kapelner.github.io/bartMachine/llms.txt)
  carry over, with this package's names: see [the name map](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#names).
- What R has that this package doesn't yet: [the list](https://github.com/kapelner/bartMachine/blob/master/bindings/LANGUAGES.md#what-only-r-has-as-of-230). Check it before promising a user a feature.
- Assistants that don't write code can use bartMachine's [MCP server](https://github.com/kapelner/bartMachine/tree/master/mcp) instead.

## Developing

```sh
composer install
BARTMACHINE_LIBRARY=/path/to/libbart.so vendor/bin/phpunit
python3 docs/run_guide.py --check
```

The tests compare with the reference models in `../bindings/reference`, so they run in the repository of bartMachine only.
`resources/bart.h` is a copy of `../bindings/c/bart.h`, which a test compares; FFI reads its declarations from it.

## Notes

- `numThreads` is 1 by default, and a forked process (PHP-FPM with preloading) uses one thread whatever it is; see the guide.
- A model's memory is the engine's and does not count for `memory_limit`.
- Neither a file of a model nor `serialize()` holds the record of the sampler.

## License and citation

MIT, as bartMachine. The native library contains code of Eigen (MPL 2.0) and Boost (BSL 1.0); see `THIRD_PARTY`.

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical Software*,
70(4), 1-40. [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)
