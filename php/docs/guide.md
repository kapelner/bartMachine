# bartMachine for PHP: a guide

Every block of PHP in this guide is run by `docs/run_guide.py`, and the block of text after it is what it printed (with PHP 8.5 on Linux
x86-64; see [TESTED.md](../TESTED.md)). The blocks are parts of one script, in this order, which starts with

    require 'vendor/autoload.php';
    use Kapelner\BartMachine\{Bart, CvOptions, DataTable, Model, Options, Plots, Response};

## What BART is

Bayesian Additive Regression Trees (Chipman, George and McCulloch 2010) model a response as a sum of many small regression trees plus
noise. A prior keeps every tree weak, so that no single tree explains much, and the trees are fitted together by Markov chain Monte Carlo.
What comes out is not one fit but draws from the posterior distribution of the sum of trees: their average is the prediction, and their
spread says how sure the model is. BART finds nonlinear effects and interactions by itself, needs little tuning, and for classification
models the probability of a class with a probit link. bartMachine (Kapelner and Bleich 2016) is an implementation with missing values handled
inside the trees, variable selection and tests of the predictors. Its engine is written in C++; this package calls it through PHP's FFI
extension.

## Installing

```sh
composer require kapelner/bartmachine
```

PHP 8.1 or later with the extension `ffi`. The engine is a C library, which the package looks for in this order: the file that the environment
variable `BARTMACHINE_LIBRARY` names, `lib/<os>-<arch>/` in the package, the library path of the system. `vendor/bin/bartmachine-build`
compiles it into the package (it needs CMake and a C++17 compiler).

On the command line FFI works as it is. **On a web server it is allowed in preloaded files only**, unless `ffi.enable=1`:
[web-servers.md](web-servers.md) says how to set that up. [stopping.md](stopping.md) is about time limits and progress functions.

```php
echo 'engine ', Bart::engineVersion(), "\n";
```

```text
engine 2.4.0
```

## A regression

The data of this guide are simulated (Friedman 1991): ten predictors between 0 and 1, of which five matter, and noise with standard
deviation 1.

```php
mt_srand(1);
$uniform = static fn (): float => mt_rand() / mt_getrandmax();
$n = 300;
$columns = [];
$y = [];
for ($i = 0; $i < $n; $i++) {
    for ($j = 1; $j <= 10; $j++) {
        $columns["x$j"][$i] = $uniform();
    }
    // a normal deviate from two uniform ones
    $noise = sqrt(-2 * log(1 - 0.999999 * $uniform())) * cos(2 * M_PI * $uniform());
    $y[$i] = 10 * sin(M_PI * $columns['x1'][$i] * $columns['x2'][$i]) + 20 * ($columns['x3'][$i] - 0.5) ** 2 + 10 * $columns['x4'][$i]
        + 5 * $columns['x5'][$i] + $noise;
}
// the first 200 rows to build the model, the last 100 to try it
$x = DataTable::fromColumns(array_map(static fn (array $c): array => array_slice($c, 0, 200), $columns));
$xNew = DataTable::fromColumns(array_map(static fn (array $c): array => array_slice($c, 200), $columns));
$yTrain = array_slice($y, 0, 200);
$yNew = array_slice($y, 200);
echo $x->rows, ' rows, columns ', implode(', ', $x->names()), "\n";
```

```text
200 rows, columns x1, x2, x3, x4, x5, x6, x7, x8, x9, x10
```

A model needs the data, the response and its settings. The defaults of the settings are the engine's; here only the number of chains and a
seed are set, which make the result the same on every machine and for any number of threads.

```php
$options = new Options(numChains: 4, seed: 1);
$model = Bart::bartMachine($x, $yTrain, $options);
echo $model, "\n";

$predicted = $model->predict($xNew);
printf("RMSE on the held-out rows: %.3f\n", Bart::regressionErrors($yNew, $predicted)->rmse);
```

```text
BartModel[regression, 50 trees, 1000 draws, 10 features]
RMSE on the held-out rows: 1.590
```

`summary()` gives the text of R's `summary(model)` and `print(model)`, line for line: the settings, how long the build took, the estimates of sigma^2,
R-hat, and how well the model fits its training data (`echo $model` is the one line above). Optional arguments name the classes of a classification
model and set the probability of its confusion matrix.

`predict()` gives the posterior mean. Two kinds of intervals come with it. A credible interval is for the expected response at a row, and
says how well the model knows it. A prediction interval is for a new response, with its noise, so it is wider.

```php
$credible = $model->calcCredibleIntervals($xNew, 0.95);
$prediction = $model->calcPredictionIntervals($xNew, 0.95);
$covered = 0;
foreach ($yNew as $i => $value) {
    $covered += $prediction->lower[$i] <= $value && $value <= $prediction->upper[$i] ? 1 : 0;
}
printf("first held-out row: predicted %.2f, credible [%.2f, %.2f], prediction [%.2f, %.2f], observed %.2f\n", $predicted[0],
    $credible->lower[0], $credible->upper[0], $prediction->lower[0], $prediction->upper[0], $yNew[0]);
echo "$covered of 100 prediction intervals hold the observed response\n";
```

```text
first held-out row: predicted 17.97, credible [15.36, 20.19], prediction [14.89, 20.93], observed 17.68
92 of 100 prediction intervals hold the observed response
```

All draws are there too, as a `Matrix` with a row per row of the data and a column per draw, and the draws of the error variance:

```php
$draws = $model->bartMachineGetPosterior($xNew);
printf("%d x %d, the first draws of the first row: %s\n", $draws->rows, $draws->columns,
    implode(', ', array_map(static fn (float $v): string => sprintf('%.3f', $v), array_slice($draws->row(0), 0, 3))));
printf("posterior mean of sigma: %.3f (the data were made with 1)\n", Bart::mean(array_map(sqrt(...), $model->getSigsqs())));
```

```text
100 x 1000, the first draws of the first row: 17.615, 18.015, 17.739
posterior mean of sigma: 0.908 (the data were made with 1)
```

### Did the chains converge?

`convergence()` compares the chains. R-hat near 1 (below 1.01, or 1.05 for a rough look) says that they agree; the effective sample sizes
say how many independent draws the correlated ones are worth.

```php
$c = $model->convergence();
printf("R-hat %.3f, effective sample size %.0f (bulk) and %.0f (tail) of %d draws\n", $c->rhat, $c->essBulk, $c->essTail, $model->numDraws);
```

```text
R-hat 1.340, effective sample size 10 (bulk) and 31 (tail) of 1000 draws
```

`bartMachineConvergenceDiagnostics($x)` gives all of R's `bart_machine_convergence_diagnostics()`, with its printed text: the same for the number of leaves and for
the predictions at 50 training rows (a model does not keep its data, so they are given), and Geweke's z-scores of every chain:

```php
echo $model->bartMachineConvergenceDiagnostics($x);
```

```text
bartMachine convergence diagnostics (rank-normalised split R-hat, bulk / tail ESS; Vehtari et al. 2021)
4 chains of 250 post burn-in draws each, all started from stumps
  sigsq        R-hat   1.340  ESS bulk      10  ESS tail      31  Geweke max|z|  5.19  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  num_leaves   R-hat   1.114  ESS bulk      29  ESS tail      45  Geweke max|z|  2.84  <-- R-hat > 1.01  <-- Geweke |z| > 1.96
  f(x) at 50 training rows (response scale; 4 chains of 250 draws):
    R-hat: median 1.181, max 1.736;  ESS bulk: min 6;  ESS tail: min 32
    50 of 50 rows with R-hat > 1.01: 196 (1.736), 90 (1.469), 135 (1.453), 192 (1.450), 159 (1.379), 119 (1.336), 115 (1.300), 176 (1.280), 200 (1.279), 111 (1.270), ...
    Geweke max|z|: median 4.59, max 10.45;  48 of 50 rows with |z| > 1.96
Geweke z (within each chain, mean of the first 10% vs the last 50% of the draws): 50 of 52 quantities with max|z| > 1.96 (with many chains and quantities some flags occur by chance).
WARNING: R-hat > 1.01: the chains do not agree. BART chains mix slowly, and a longer burn-in can predict better or worse:
  compare settings by their held-out error (k_fold_cv() or test data), not by R-hat.
```

Such numbers are common for BART, whose chains mix slowly: with 200 rows and the default burn-in of 250 iterations, the chains of sigma^2 have not
settled, and the four chains disagree. That is no reason by itself for a longer burn-in (`numBurnIn`), which can predict better or worse: compare settings by their error
on held-out data, which `summary(newData: ..., newY: ...)` and `kFoldCv` give. Here a longer burn-in and keeping only every tenth draw (`thin`) bring R-hat down
somewhat, though it is still above 1.05, and the predictions change by about as much as the noise:

```php
$settled = Bart::bartMachine($x, $yTrain, $options->with(numBurnIn: 2000, thin: 10));
$s = $settled->convergence();
$difference = max(array_map(static fn (float $a, float $b): float => abs($a - $b), $settled->predict($xNew), $predicted));
printf("burn-in 2000, every 10th draw: R-hat %.3f, effective sample size %.0f (bulk) and %.0f (tail)\n", $s->rhat, $s->essBulk, $s->essTail);
printf("largest change of a prediction: %.2f\n", $difference);
```

```text
burn-in 2000, every 10th draw: R-hat 1.096, effective sample size 33 (bulk) and 62 (tail)
largest change of a prediction: 1.84
```

On data like these the level of sigma^2 also keeps falling as the chains run longer (to about half its true value after 5000 iterations), in
R's bartMachine just the same: it is the sampler's behaviour, not this package's. So check the diagnostics before you rely on intervals. The
section "Length of the burn-in" of the help of R's `bartMachine()` has more about this.

### Is the model right?

R's checks of fitted models are methods of every class of models. They predict every row by a model of the other folds (`kFolds`), or predict new data. `checkCalibration()` asks whether the
responses are where their predictive distributions have them; small p-values speak against it. `checkPosteriorPredictive()` compares statistics of the responses, also functions of yours, with
those of responses that the model simulates. `checkSystematicErrorRegions()` looks for regions where the predictions are too low or too high on average, `checkExtrapolation()` for new rows
that are unlike the training data, and `logPredictiveDensity()` compares models. `checkSurvivalPredictions()` and `checkCausalAssumptions()` are for models of survival and of causal effects.
`echo` prints a check as R does; its tables are lists of rows, and `figure` is R's plot.

The tests but `coverage` are averages over the records: prediction intervals that are too wide for small predictions and too narrow for large
ones can pass them. `coverage` and the table `coverageByPrediction` look at groups of records by the size of the prediction. If the 90% intervals do
not hold in each, fit a heteroskedastic model, whose intervals follow the noise.

```php
echo $model->checkCalibration($x, seed: 1, numThreads: 4);
$spread = static fn (array $y): float => max($y) - min($y);
foreach ($model->checkPosteriorPredictive($x, ['skewness', 'spread' => $spread], seed: 1, numThreads: 4)->table as $row) {
    printf("%s: %.2f, simulated %.2f to %.2f\n", $row['statistic'], $row['observed'], $row['lower'], $row['upper']);
}
```

```text
      test   statistic df   p_value   n
1 location -0.06808145 NA 0.9457208 200
2   spread -0.58396414 NA 0.5592444 200
3 skewness  0.36635143 NA 0.7141029 200
4  omnibus  0.47986257  3 0.9232927 200
5 coverage  2.22222222  3 0.5275846 200

share of the responses in the 90% prediction interval, by the size of the prediction:
 from   to  n coverage lower upper
  3.1 11.9 50     0.92 0.812 0.968
 11.9 14.3 50     0.88 0.762 0.944
 14.3 17.1 50     0.94 0.838 0.979
 17.1 24.2 50     0.86 0.738 0.930
skewness: -0.18, simulated -0.31 to -0.03
spread: 23.43, simulated 21.40 to 25.67
```

## Classification

A response with two classes makes a classification model. Its predictions are the probability of the second class in sorted order, or of
the one that `Response::classes($values, $positive)` names.

```php
$labels = array_map(static fn (float $v): string => $v > 14 ? 'high' : 'low', $yTrain);
$classifier = Bart::bartMachine($x, Response::classes($labels, 'high'), $options);
$probability = $classifier->predict($xNew);
$counts = Bart::classificationErrors(array_map(static fn (float $v): float => $v > 14 ? 1.0 : 0.0, $yNew), $probability)->counts; // 0 = 'high'
$right = $counts[0][0] + $counts[1][1];
echo 'the other class and the predicted one: ', implode(', ', $classifier->classLabels), "\n";
printf("P(high) of the first held-out row: %.3f; %d of 100 held-out rows are classified rightly\n", $probability[0], $right);
```

```text
the other class and the predicted one: low, high
P(high) of the first held-out row: 0.984; 90 of 100 held-out rows are classified rightly
```

## Missing values

`null` and `NAN` are missing values. With `useMissingData`, a split sends them to the side that fits better, so rows with missing values are
used as they are and can be predicted (Kapelner and Bleich 2015). `missingIndicators` adds a feature per column that says whether the value
is missing, for when that carries information itself. Without `useMissingData`, missing values are an error.

A column whose values are numbers (or null) is one of numbers, one of texts (or null) a factor; `DataTable::builder()` says it explicitly.
`DataTable::fromRows()` takes rows as a database gives them.

```php
$first = array_map(static fn (array $c): array => array_slice($c, 0, 200), array_slice($columns, 0, 5));
$regions = ['north', 'south', 'west'];
foreach (range(0, 199) as $i) {
    $first['region'][$i] = $i % 17 === 0 ? null : $regions[$i % 3];
    if ($i % 10 === 0) {
        $first['x1'][$i] = null;
    }
}
$xHoles = DataTable::fromColumns($first);
try {
    Bart::bartMachine($xHoles, $yTrain, $options);
} catch (InvalidArgumentException $e) {
    echo 'refused: ', $e->getMessage(), "\n";
}
$m = Bart::bartMachine($xHoles, $yTrain, $options->with(useMissingData: true, missingIndicators: true));
echo implode(', ', $m->featureNames), "\n";
$one = DataTable::builder()->numbers('x1', [null])->factor('region', [null])->numbers('x2', [0.5])->numbers('x3', [0.5])
    ->numbers('x4', [0.5])->numbers('x5', [0.5])->build();
printf("a row without x1 and region: %.3f\n", $m->predict($one)[0]);
```

```text
refused: the data have missing values: set use_missing_data
x1, x2, x3, x4, x5, region_north, region_south, region_west, M_x1, M_region_north, M_region_south, M_region_west
a row without x1 and region: 12.312
```

A factor becomes an indicator per level (`region_north`, ...). Levels are sorted by their bytes, as `strcmp()` does and as in every language of
bartMachine. A level in new data that the training data did not have is none of the known levels; that is not the same as a missing value.

## Which predictors matter

The inclusion proportions are the shares of the predictors among all splits of the model:

```php
foreach ($model->getVarPropsOverChain() as $feature => $share) {
    printf("%-4s %.3f\n", $feature, $share);
}
```

```text
x1   0.304
x2   0.299
x3   0.119
x4   0.136
x5   0.123
x6   0.002
x7   0.001
x8   0.003
x9   0.010
x10  0.003
```

They vary from model to model. `Bart::investigateVarImportance()` builds several models and gives the shares of each, and `Bart::varSelectionByPermute()`
asks which shares are larger than they would be if the response had nothing to do with the predictors, by building models of a permuted
response (Bleich et al. 2014). Its three rules differ in how strict they are. R's defaults are 10 models to average, 100 permutations and 20
trees; the numbers here are smaller to keep the guide fast.

```php
$selection = Bart::varSelectionByPermute($x, $yTrain, $options, numReplicates: 5, numPermutations: 40, numTrees: 20, alpha: 0.05);
echo 'local:      ', implode(', ', $selection->local), "\n";
echo 'global SE:  ', implode(', ', $selection->globalSe), "\n";
echo 'global max: ', implode(', ', $selection->globalMax), "\n";
```

```text
local:      x1, x2, x3, x4
global SE:  x1, x2, x3, x4
global max: x1, x2, x3, x4
```

`Bart::covImportanceTest()` tests whether a group of columns helps to predict the response at all, by comparing the fit of the model with the
fits of models in which the rows of these columns are permuted:

```php
$useless = Bart::covImportanceTest($x, $yTrain, $options, ['x6', 'x7', 'x8', 'x9', 'x10'], 20);
$useful = Bart::covImportanceTest($x, $yTrain, $options, ['x4'], 20);
printf("x6 to x10: p = %.3f; x4: p = %.3f (the smallest possible with 20 permutations is %.3f)\n", $useless->pValue, $useful->pValue, 1 / 21);
```

```text
x6 to x10: p = 0.905; x4: p = 0.048 (the smallest possible with 20 permutations is 0.048)
```

## Cross-validation

`Bart::kFoldCv()` predicts every row by models that did not see it, for every combination of the values of a grid, and gives the
error of each. Build the final model with the best settings.

```php
$cv = Bart::kFoldCv($x, $yTrain, $options, ['k' => [2, 3, 5], 'numTrees' => [20, 50]], kFolds: 5);
foreach ($cv->points as $g => $at) {
    printf("k = %d, %2d trees: RMSE %.3f%s\n", $at->k, $at->numTrees, $cv->errors[$g], $g === $cv->best ? '  <- best' : '');
}
$best = Bart::bartMachine($x, $yTrain, $cv->points[$cv->best]);
echo $best->numTrees, " trees in the final model\n";
```

```text
k = 2, 20 trees: RMSE 1.581
k = 2, 50 trees: RMSE 1.512  <- best
k = 3, 20 trees: RMSE 1.573
k = 3, 50 trees: RMSE 1.513
k = 5, 20 trees: RMSE 1.671
k = 5, 50 trees: RMSE 1.622
50 trees in the final model
```

`Bart::bartMachineCV()`, R's `bartMachineCV()`, does both: it tries the settings and builds the model of all rows with the best one. Its `CvOptions` can
also search between the values given instead of trying them all (`search`), and `verbose` prints what R prints:

```php
$tries = new CvOptions(numTreesCvs: [20, 50], kCvs: [2, 3], nuQCvs: [[3, 0.9]], kFolds: 3);
$tuned = Bart::bartMachineCV($x, $yTrain, $options, $tries, verbose: true);
printf("RMSE %.3f with %d trees\n", $tuned->cvStats['oos_error'][0], $tuned->model->numTrees);
```

```text
  bartMachine CV try: k: 2 nu, q: 3, 0.9 m: 20 
  bartMachine CV try: k: 2 nu, q: 3, 0.9 m: 50 
  bartMachine CV try: k: 3 nu, q: 3, 0.9 m: 20 
  bartMachine CV try: k: 3 nu, q: 3, 0.9 m: 50 
  bartMachine CV win: k: 3 nu, q: 3, 0.9 m: 50 
bartMachine initializing with 50 trees...
bartMachine vars checked...
bartMachine factors created...
bartMachine before preprocess...
bartMachine after preprocess... 10 total features...
bartMachine sigsq estimated...
Now building bartMachine for regression...
RMSE 1.573 with 50 trees
```

For classification the Brier score chooses, as in R, unless `lossFunction` names another error. `Bart::varSelectionByPermuteCv()` chooses among the three rules
of variable selection by cross-validation.

## Partial dependence

How does the prediction depend on one predictor, averaged over the others? `pdPlot()` sets the feature to each of some values in
all rows and averages the predictions, once per posterior draw, so the curve comes with its uncertainty; `figure` of the result is R's plot of it. x3 enters the simulated response as
`20 (x3 - 0.5)^2`, a parabola with its lowest point at 0.5:

```php
$values = [0.1, 0.3, 0.5, 0.7, 0.9];
$dependence = $model->pdPlot($x, 'x3', $values);
foreach ($dependence->averages->rowMeans() as $v => $average) {
    printf("x3 = %.1f: %.2f\n", $values[$v], $average);
}
```

```text
x3 = 0.1: 15.83
x3 = 0.3: 13.06
x3 = 0.5: 12.88
x3 = 0.7: 13.80
x3 = 0.9: 16.30
```

## Plots

The plots of the R package are drawn by the engine: `Plots` makes a `Figure`, which becomes a PNG file, a `GdImage` if the extension gd is
there (`image()`), the raw pixels (`rgba()`), or a description in JSON for programs that draw themselves.

```php
$folder = sys_get_temp_dir() . '/bartmachine-guide-' . bin2hex(random_bytes(4));
mkdir($folder);
Plots::plotYVsYhat($model, $x, $yTrain, Plots::PREDICTION)->savePng("$folder/fit.png", 800, 600);
$dependence->figure->savePng("$folder/x3.png", 800, 600);
$trace = Plots::plotConvergenceDiagnostics($model)->sigsqs;
$pixels = $trace->rgba(800, 600);
$panels = json_decode(Plots::varSelectionByPermute($selection)->json(), true)['panels'];
printf("%d bytes of pixels; the description of the selection plot has %d panels; %s\n", strlen($pixels), count($panels),
    extension_loaded('gd') ? 'gd is there' : 'gd is not installed here, so image() was not called');
echo implode(', ', array_map(basename(...), glob("$folder/*.png"))), "\n";
```

```text
1920000 bytes of pixels; the description of the selection plot has 2 panels; gd is there
fit.png, x3.png
```

`Plots` has the residual plots (`checkAssumptionErrorNormality()`, `checkAssumptionHomoskedasticity()`; the model's methods of the same names draw them with their tests), the four plots of the sampler
(`plotConvergenceDiagnostics()`), `plotYVsYhat()`, `sigsqsHistogram()`, `investigateVarImportance()`, `interactionInvestigator()`, `rmseByNumTrees()`, `covImportanceTest()` and
`varSelectionByPermute()`; that of the partial dependence is the `figure` of `pdPlot()`. In a web application, send `$figure->png(...)` with the header `Content-Type: image/png`.

## Saving a model, and sharing it with other languages

`bartMachineSave()` writes a file that the packages of bartMachine for every language read (Python, R through `bart_machine_load()`, Java, C#, Swift,
...), and that gives the same predictions there, to the last bit. The file holds the trees, not the training data. It has the names
of the classes of a classification model (`$model->classLabels`). PHP's own `serialize()` works too,
so a model can go into a cache or a session as it is. Neither holds the record of the sampler, which
`Plots::plotConvergenceDiagnostics()` draws. `bartMachineSave($file, 1)` and `toBytes(1)` write version 1 of the file, the layout of bartMachine 2.2, for programs that
read only that; it has no names of classes: give them to `Bart::bartMachineLoad()`.

```php
$file = "$folder/model.bart";
$model->bartMachineSave($file);
printf("%d bytes; the same predictions: %s\n", filesize($file), var_export(Bart::bartMachineLoad($file)->predict($xNew) === $predicted, true));
$bytes = $classifier->toBytes();
echo implode(', ', Model::fromBytes($bytes)->classLabels), "\n";
echo Model::fromBytes($bytes)->predictClass($xNew)[0], ' and ', unserialize(serialize($classifier))->predictClass($xNew)[0], "\n";
```

```text
1354623 bytes; the same predictions: true
low, high
high and high
```

## The models built on the fits: causal effects, survival, recurrent events, hurdle, counts

`WrapperModel` holds the models of bartMachine 2.3.0 that are built on BART fits, as R's `bart_machine_causal()`,
`bart_machine_survival()`, `bart_machine_competing_risks()`, `bart_machine_recurrent()`, `bart_machine_hurdle()` and `bart_machine_count()`: `Bart::bartMachineCausal()`,
`Bart::bartMachineSurvival()`, `Bart::bartMachineCompetingRisks()`, `Bart::bartMachineRecurrent()`, `Bart::bartMachineHurdle()` and `Bart::bartMachineCount()`. Each takes the covariates as a `DataTable`, its responses, the
`Options` of its fits and a `WrapperOptions` (the propensity score, the overlap rule, the grid of times, the log scale of a hurdle model,
...; the defaults are the engine's), and the threads, progress function and time limit of a plain fit. Results are `Results`: arrays by R's
names, `$results['cate_mean']` a list of floats for a vector and a `Matrix` for a matrix; `bart.h` lists every name. `summaryValues()` is what R's
`print()` and `$estimates` show and `summary()` the text of R's `print()`, line for line; `fitResults()` is what only fitting gives. Predictions take the model's `confLevel` unless given another.

A causal model of a treatment `z` that helps more when `w1` is large:

```php
mt_srand(2);
$nc = 300;
$w1 = $w2 = $z = $outcome = [];
for ($i = 0; $i < $nc; $i++) {
    $w1[] = $uniform();
    $w2[] = $uniform();
    $z[] = $uniform() < 0.3 + 0.4 * $w1[$i] ? 1 : 0;
    $outcome[] = 2 * $w2[$i] + $z[$i] * (1 + $w1[$i]) + $uniform() - 0.5;
}
$w = DataTable::fromColumns(['w1' => $w1, 'w2' => $w2]);
$small = new Options(numTrees: 50, numChains: 2, seed: 7);
$causal = Bart::bartMachineCausal($w, $z, $outcome, $small, numThreads: 2);
echo $causal->kind->label(), ', forests ', implode(', ', $causal->roles()), "\n";
$estimates = $causal->summaryValues()['estimates']; // ATE, ATT, ATC by mean, sd, lower, upper
foreach (['ATE', 'ATT', 'ATC'] as $i => $name) {
    printf("%s %.3f [%.3f, %.3f]\n", $name, $estimates->get($i, 0), $estimates->get($i, 2), $estimates->get($i, 3));
}
$two = DataTable::fromColumns(['w1' => [0.1, 0.9], 'w2' => [0.5, 0.5]]);
$cate = $causal->predictCausal($two, numThreads: 2)['cate_mean'];
printf("CATE at w1 = 0.1 and 0.9: %.3f %.3f\n", $cate[0], $cate[1]);
```

```text
causal, forests outcome, propensity
ATE 1.499 [1.428, 1.576]
ATT 1.543 [1.465, 1.620]
ATC 1.455 [1.377, 1.537]
CATE at w1 = 0.1 and 0.9: 1.040 1.913
```

A survival model on a grid of 10 times; `predictSurvival()` gives the curves, the restricted mean survival time and the median survival time
(`INF` where a curve stays above 1/2), and `bartMachineHazardRatio()` compares the hazards of two sets of rows:

```php
$time = $events = [];
for ($i = 0; $i < $nc; $i++) {
    $time[] = -log(1 - 0.999999 * $uniform()) / exp($w1[$i]) + 0.01;
    $events[] = $uniform() < 0.7 ? 1 : 0;
}
$survival = Bart::bartMachineSurvival($w, $time, $events, $small, new WrapperOptions(numTimePoints: 10), numThreads: 2);
$curves = $survival->predictSurvival($two, numThreads: 2);
echo count($curves), ' results, such as ', implode(', ', array_slice($curves->names(), 0, 4)), "\n";
$s = $curves['survival_mean']; // times x rows
$rmst = $curves['rmst_mean'];
printf("S(t) at the last of %d times: %.3f and %.3f; RMST %.3f and %.3f\n", $s->rows, $s->get($s->rows - 1, 0), $s->get($s->rows - 1, 1),
    $rmst[0], $rmst[1]);
$ratio = $survival->bartMachineHazardRatio(DataTable::fromColumns(['w1' => [0.9], 'w2' => [0.5]]), DataTable::fromColumns(['w1' => [0.1], 'w2' => [0.5]]),
    numThreads: 2)['mean'];
printf("hazard ratio of w1 = 0.9 to 0.1, over all times: %.3f\n", end($ratio));
```

```text
24 results, such as times, survival_mean, survival_lower, survival_upper
S(t) at the last of 10 times: 0.048 and 0.020; RMST 1.575 and 1.014
hazard ratio of w1 = 0.9 to 0.1, over all times: 1.331
```

`Bart::bartMachineRecurrent()` takes the event times of every subject as an array of arrays, `Bart::bartMachineCompetingRisks()` event codes 1, 2, ... (0 for
censoring), `Bart::bartMachineHurdle()` a response with many zeros, and `Bart::bartMachineCount()` counts, Poisson or negative binomial, with the exposures of the
rows (`family` and `exposure` of `WrapperOptions`); `predictCount()` gives the expected count, the prediction interval of a new count and the probability that it is 0. These models are saved as version 3 of the model file, which R's
`bart_machine_load()` and every other package read; `serialize()` works too. `Bart::bartMachineLoad()` reads a file of any kind and returns a `Model`
or a `WrapperModel`.

```php
$causal->bartMachineSave("$folder/causal.bart");
$loaded = Bart::bartMachineLoad("$folder/causal.bart");
echo get_class($loaded), ': ', $loaded->kind->label(), ', fit results after loading: ', count($loaded->fitResults()), "\n";
printf("CATE at w1 = 0.9 again: %.3f\n", $loaded->predictCausal($two, numThreads: 2)['cate_mean'][1]);
```

```text
Kapelner\BartMachine\WrapperModel: causal, fit results after loading: 0
CATE at w1 = 0.9 again: 1.913
```

## Three or more classes

A response of more than two classes makes a `MulticlassModel`, as a factor of more than two levels does in R's `bartMachine()`:
`Bart::bartMachine()` makes one, and so does `Bart::bartMachineMulticlass()`, which also takes a `MulticlassOptions` (the method: `probit_independent`, R's
default, `sequential`, `probit` or `logit`, multinomial logistic regression, and its settings). The file of such a model holds its class labels.

```php
$labels = array_map(static fn (float $a, float $b): string => $a + 0.5 * $b < 0.5 ? 'low' : ($a + 0.5 * $b < 0.9 ? 'mid' : 'high'), $w1, $w2);
$multi = Bart::bartMachine($w, Response::classes($labels), $small, numThreads: 2);
echo get_class($multi), ': ', $multi->method, ', classes ', implode(', ', $multi->classLabels), "\n";
$p = $multi->predict($two, numThreads: 2); // a row per row, a column per class
printf("P(high | w1 = 0.9) = %.3f; classes of the two rows: %s\n", $p->get(1, 0), implode(', ', $multi->predictClass($two)));
printf("in-sample misclassified: %.3f\n", $multi->fitResults()->scalar('misclassified'));
$multi->bartMachineSave("$folder/multi.bart");
echo implode(', ', Bart::bartMachineLoad("$folder/multi.bart")->classLabels), "\n";
```

```text
Kapelner\BartMachine\MulticlassModel: probit_independent, classes high, low, mid
P(high | w1 = 0.9) = 0.987; classes of the two rows: low, high
in-sample misclassified: 0.030
high, low, mid
```

## Speed, threads and memory

- `numThreads` is 1 unless you say otherwise: a web server has many requests at once. The chains run in parallel, at most one per thread, so
  on the command line give as many threads as `numChains`.
- **A process that was forked after the library was loaded uses one thread**, whatever `numThreads` says. That is so in PHP-FPM and Apache with
  preloading, where the library is loaded before the workers are forked.
- With `seed` and `numChains` set, the result does not depend on the number of threads. With `numChains` 0 (the default) there is one chain
  per thread, so the result depends on `numThreads`.
- A model's memory is the engine's: `memory_limit` does not count it. It is freed when the object goes away, or by `close()`.
- Arrays of PHP are converted for every call; a `DataTable` holds its numbers in the engine's form, so build it once and use it often.

```php
$one = Bart::bartMachine($x, $yTrain, $options, numThreads: 1);
$four = Bart::bartMachine($x, $yTrain, $options, numThreads: 4);
echo '1 and 4 threads give the same model: ', var_export($one->toBytes() === $four->toBytes(), true), "\n";
try {
    Bart::bartMachine($x, $yTrain, $options->with(numBurnIn: 300_000), timeLimit: 0.5);
} catch (Kapelner\BartMachine\InterruptedException $e) {
    echo $e->getMessage(), "\n";
}
```

```text
1 and 4 threads give the same model: true
the time limit of 0.5 seconds is over
```

## How to cite

Kapelner, A. and Bleich, J. (2016). bartMachine: Machine Learning with Bayesian Additive Regression Trees. *Journal of Statistical
Software*, 70(4), 1-40. doi:10.18637/jss.v070.i04

- Chipman, H. A., George, E. I. and McCulloch, R. E. (2010). BART: Bayesian additive regression trees. *The Annals of Applied Statistics*,
  4(1), 266-298.
- Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian Journal of
  Statistics*, 43(2), 224-239.
- Bleich, J., Kapelner, A., George, E. I. and Jensen, S. T. (2014). Variable selection for BART: an application to gene regulation. *The
  Annals of Applied Statistics*, 8(3), 1750-1781.
