# bartMachine recipes in PHP (`kapelner/bartmachine`, 2.4.0)

The PHP package runs the engine of R's bartMachine: for the same data, options and seed it gives R's numbers bit for bit, and its model
files are those of R's `bart_machine_save()`. Names follow `bindings/LANGUAGES.md`: R's statistical names in camel case, `probRuleClass` for
`prob_rule_class`, and `numThreads` (1 by default) on each call instead of `set_bart_machine_num_cores()`. Rows, folds and features count
from 0. It needs the extension `ffi`; on a web server it must be preloaded (`php/docs/web-servers.md`). Every block below is run, in order,
as one script that starts with `require 'vendor/autoload.php'`, by `scripts/dev/run test-lang php`.

## 0. Setup and example data

```php
use Kapelner\BartMachine\{Bart, BcfModel, CountType, CvOptions, DataTable, ExtendedModel, ExtendedOptions, Model, MulticlassModel, Options, Response, ResponseTransform,
    WrapperModel, WrapperOptions};

mt_srand(1);
$uniform = static fn (): float => mt_rand() / (mt_getrandmax() + 1);
$normal = static fn (): float => sqrt(-2 * log(1 - $uniform())) * cos(2 * M_PI * $uniform());
$check = static fn (bool $holds): bool => $holds ?: throw new LogicException('a recipe does not hold');
$n = 200;
$columns = ['x1' => [], 'x2' => [], 'x3' => [], 'g' => []];
$y = [];
for ($i = 0; $i < $n; $i++) {
    [$x1, $x2, $x3] = [$columns['x1'][], $columns['x2'][], $columns['x3'][]] = [$uniform(), $uniform(), $uniform()];
    $columns['g'][] = ['a', 'b', 'c'][mt_rand(0, 2)];                            // texts are a factor, as in R
    $y[] = 10 * sin(M_PI * $x1 * $x2) + 20 * ($x3 - 0.5) ** 2 + $normal();
}
$rows = static fn (int $from, int $count): DataTable =>
    DataTable::fromColumns(array_map(static fn (array $c): array => array_slice($c, $from, $count), $columns));
[$x, $train, $test] = [$rows(0, $n), $rows(0, 150), $rows(150, 50)];
[$yTrain, $yTest] = [array_slice($y, 0, 150), array_slice($y, 150)];
```

## 1. Regression: fit, predict, intervals

```php
$options = new Options(seed: 1, numChains: 2);                                   // defaults: 50 trees, 250 burn-in, 1000 samples
$model = Bart::bartMachine($train, $yTrain, $options, numThreads: 2);
echo $model->summary();                                                          // R's print(), line for line
$yHat = $model->predict($test);
$ci = $model->calcCredibleIntervals($test, 0.95);                                    // of f(x)
$pi = $model->calcPredictionIntervals($test, 0.95);                                  // of a new y
foreach ($yHat as $i => $_) {
    $check($pi->lower[$i] <= $ci->lower[$i] && $ci->upper[$i] <= $pi->upper[$i]);
}
printf("test RMSE %.3f\n", Bart::regressionErrors($yTest, $yHat)->rmse);
```

## 2. Classification

```php
$label = array_map(static fn (float $v): string => $v + 0.2 * $normal() > 0.5 ? 'high' : 'low', $columns['x1']);
$classes = Response::classes(array_slice($label, 0, 150), positive: 'high');     // the class whose probability predict() gives
$classifier = Bart::bartMachine($train, $classes, $options, numThreads: 2);
$pHigh = $classifier->predict($test);
$check(min($pHigh) >= 0 && max($pHigh) <= 1 && array_diff($classifier->predictClass($test, probRuleClass: 0.5), ['high', 'low']) === []);
// three or more classes: a multiclass model, a column of probabilities per class; its multiclass method logit is multinomial logistic regression
$level = array_map(static fn (float $v): string => $v < 1 / 3 ? 'low' : ($v < 2 / 3 ? 'mid' : 'high'), array_slice($columns['x1'], 0, 150));
$multi = Bart::bartMachineMulticlass($train, $level, $options->with(numTrees: 20), numThreads: 2);
$check(abs(array_sum($multi->predict($test)->row(0)) - 1) < 1e-9);
$check($multi->pdPlot($train, 'x1', [0.1, 0.5, 0.9])->averages['low']->rows === 3);   // its figure has a panel per class
$check(count($multi->investigateVarImportance()->mean) === count($multi->featureNames));     // the average share over the forests
$check(Bart::covImportanceTest($train, Response::classes($level), $options, ['x1'], 4, numThreads: 2)->pValue > 0);
```

## 3. Tuning by cross-validation

```php
$cv = Bart::kFoldCv($train, $yTrain, $options, ['k' => [2, 3], 'numTrees' => [20, 50]], kFolds: 5, numThreads: 2);   // R's k_fold_cv()
echo 'RMSE ', implode(', ', $cv->rmse), '; best k ', $cv->points[$cv->best]->k, "\n";
```

For two classes it gives the confusion matrices, the misclassification error, the Brier score and the log loss, and the Brier score decides
unless another `lossFunction` is given (`'log'`, `'misclassification'`). R's `bartMachineCV()` also builds the model with the best setting, and can
search between the values instead of trying them all:

```php
$tries = new CvOptions(numTreesCvs: [20, 50], kCvs: [2, 3], nuQCvs: [[3, 0.9]], kFolds: 3);
$tuned = Bart::bartMachineCV($train, $yTrain, $options, $tries, numThreads: 2);
echo 'errors, best first: ', implode(', ', $tuned->cvStats['oos_error']), "\n";
$check($tuned->model->numTrees === (int) $tuned->cvStats['num_trees'][0]);       // $tuned->model is a model of all rows, like any other
$search = new CvOptions(numTreesCvs: [20, 50], kCvs: [2, 5], kFolds: 3, search: 'random', searchBudget: 4);
$searched = Bart::bartMachineCV($train, $yTrain, $options, $search, numThreads: 2);
echo 'tried k: ', implode(', ', $searched->cvTrials['k']), "\n";                 // also search: 'halving' and 'bayesopt'
// choose by the whole predictive distribution, not by the mean alone: is the noise constant (heteroskedastic), and should k be drawn with the trees (sample_k)?
$density = new CvOptions(numTreesCvs: [20], kCvs: [2], nuQCvs: [[3, 0.9]], sampleKCvs: [false, true], heteroskedasticCvs: [false, true], lossFunction: 'log_density', kFolds: 3);
$byDensity = Bart::bartMachineCV($train, $yTrain, $options, $density, numThreads: 2);
echo 'heteroskedastic, best first: ', implode(', ', $byDensity->cvStats['heteroskedastic']), "\n";   // for prediction intervals: its RMSE can be worse
$check($byDensity->model instanceof ExtendedModel || $byDensity->model instanceof Model);            // an ExtendedModel if it is heteroskedastic
```

## 4. Which predictors matter

Three questions. What do the trees split on most: `investigateVarImportance`, shares and no test, in which a factor's share is spread over its dummies. Which few predictors stand out from noise:
`varSelectionByPermute`, a strict rule, so that *not selected does not mean unimportant*. Does this column matter, given the others: `covImportanceTest`, which permutes a factor as a whole. Use the last before
you drop a column or say that it has no effect, and compare the held-out error without it.

```php
$importance = Bart::investigateVarImportance($train, $yTrain, $options, numReplicates: 5, numThreads: 2);   // R's investigate_var_importance
print_r(array_combine($importance->featureNames, $importance->mean()));
$selection = Bart::varSelectionByPermute($train, $yTrain, $options, numReplicates: 5, numPermutations: 20, numTrees: 20, numThreads: 2);
echo 'selected (local rule): ', implode(', ', $selection->local), "\n";
$x3Test = Bart::covImportanceTest($train, $yTrain, $options, ['x3'], numPermutations: 20, numThreads: 2);   // R's cov_importance_test
echo "p-value for x3: $x3Test->pValue\n";
```

Which of the three rules to trust, by cross-validation; the share of the trees (not splits) that use a feature; the sparse prior's split
probabilities:

```php
$byCv = Bart::varSelectionByPermuteCv($train, $yTrain, $options, kFolds: 3, numReplicates: 2, numPermutations: 20, numThreads: 2);
echo $byCv->bestMethod, ': ', implode(', ', $byCv->importantVars), "\n";         // R's var_selection_by_permute_cv
print_r($model->getVarPropsOverChain(CountType::Trees));
print_r($model->splitProbabilities());
```

## 5. Convergence

```php
$chains = Bart::bartMachine($train, $yTrain, $options->with(numChains: 4), numThreads: 2);
echo $chains->summary(newData: $test, newY: $yTest);                    // R's summary(): the largest R-hat of f(x), often above 1.01, and the held-out error, which decides
echo $chains->bartMachineConvergenceDiagnostics($train);                                    // R's text; a MulticlassModel has it too
printf("rmse %.2f, pseudo-R^2 %.2f\n", $chains->glance()->rmse, $chains->glance()->rSquared);   // R's glance(); summaryValues(): its summary() list
foreach ($chains->checkAssumptionHomoskedasticity($train, numPermutations: 19, seed: 1)->tests as $t) {   // constant variance? ->figure is the plot
    printf("%s p = %.3f\n", $t->test, $t->pValue);                                // small ones: ExtendedOptions(heteroskedastic: true)
}
$time = range(1, $train->rows);                                                  // rows in time; also groups: and coordinates:
printf("ljung_box p = %.3f\n", $chains->checkAssumptionIndependence(order: $time, tests: ['ljung_box'])->tests[0]->pValue);
$check($chains->checkAssumptionErrorNormality()->test('shapiro_wilk')->pValue <= 1);
```

## 6. Partial dependence

```php
$values = [0.1, 0.3, 0.5, 0.7, 0.9];
$dependence = $model->pdPlot($train, 'x1', $values);                  // averages: a row per value, a column per draw; figure: R's plot
$check(count($dependence->averages->rowMeans()) === count($values));
```

## 7. R's messages and warnings

```php
Bart::bartMachine($train, $yTrain, $options, numThreads: 2, verbose: true);             // prints what R prints before the sampler starts
$warnings = [];
set_error_handler(static function (int $level, string $message) use (&$warnings): bool {
    $warnings[] = $message;
    return true;
}, E_USER_WARNING);
$model->predict(DataTable::fromColumns(['x1' => [0.5], 'x2' => [0.5], 'x3' => [0.5], 'g' => ['d']]), verbose: true);   // a new level
restore_error_handler();
$check(count($warnings) === 1 && str_contains($warnings[0], 'g_d'));             // an E_USER_WARNING with R's text
```

## 8. Saving and loading (the file R and every other language reads)

```php
$path = tempnam(sys_get_temp_dir(), 'bart');
$model->bartMachineSave($path);                                                             // in R: bart_machine_load(path)
$check(Bart::bartMachineLoad($path)->predict($test) === $yHat);
unlink($path);
```

## 9. Causal effects of a binary treatment

```php
$z = array_map(static fn (float $v): int => $uniform() < 1 / (1 + exp(-3 * ($v - 0.5))) ? 1 : 0, $columns['x1']);   // likelier when x1 is large
$yObserved = array_map(static fn (float $v, int $t, float $x2): float => $v + $t * (1 + 2 * $x2), $y, $z, $columns['x2']);   // average effect 2
$causal = Bart::bartMachineCausal($x, $z, $yObserved, $options, numThreads: 2);
echo $causal->summary();                                                     // R's print(): ATE, ATT, ATC with intervals
$check(count($causal->predictCausal($test)['cate_mean']) === $test->rows);       // effects at new rows
// many covariates of which few matter, numeric response, not a randomized trial: the sparse prior, but not for the treatment
echo Bart::bartMachineCausal($x, $z, $yObserved, $options, new WrapperOptions(sparseCovariatesOnly: true), numThreads: 2)->summary();
```

## 10. Survival, competing risks and recurrent events

```php
$time = $event = $cause = $endTime = $eventTimes = [];
foreach ($columns['x1'] as $i => $v) {
    $failure = ceil(-log(1 - $uniform()) / exp(-2 + $v) * 10);
    $censored = mt_rand(5, 59);
    $time[] = min($failure, $censored);
    $event[] = $failure <= $censored ? 1 : 0;
    $cause[] = $event[$i] === 0 ? 0 : ($columns['x2'][$i] > 0.5 ? 1 : 2);
    $endTime[] = mt_rand(10, 29);
    $eventTimes[] = array_values(array_filter(range(1, $endTime[$i]), static fn (int $t): bool => $uniform() < 0.05 + 0.2 * $v));
}
$points = new WrapperOptions(numTimePoints: 15);
$survival = Bart::bartMachineSurvival($x, $time, $event, $options, $points, numThreads: 2);
echo implode(', ', $survival->predictSurvival($test)->names()), "\n";                // survival_mean (times x rows), rmst_mean, ...
$ratio = $survival->bartMachineHazardRatio($rows(150, 25), $rows(175, 25))['mean'];   // of two groups of rows: by time, and at last overall
echo end($ratio), "\n";
$risks = Bart::bartMachineCompetingRisks($x, $time, $cause, $options, $points, numThreads: 2);
$everyTime = new WrapperOptions(numTimePoints: 0);                               // a coarser grid needs at most one event per interval
$recurrent = Bart::bartMachineRecurrent($x, $eventTimes, $endTime, $options, $everyTime, numThreads: 2);
$expected = $recurrent->predictRecurrent($test, array_slice($eventTimes, 150), array_slice($endTime, 150));   // new rows need their histories
$check(count($expected['expected_mean']) === $test->rows);
```

## 11. Zeros and positive values: hurdle models

```php
$amount = array_map(static fn (float $v, float $w): float => $uniform() < 1 / (1 + exp(-2 * (2 * $v - 1))) ? exp(1 + $w + 0.5 * $normal()) : 0.0,
    array_slice($columns['x1'], 0, 150), array_slice($columns['x2'], 0, 150));
$hurdle = Bart::bartMachineHurdle($train, $amount, $options, numThreads: 2);
$h = $hurdle->predictHurdle($test);                                                     // mean = E(y | x) with intervals, prob_zero, positive_mean
$check(min($h['prob_zero']) >= 0 && max($h['prob_zero']) <= 1);
```

## 12. Groups, linear terms, censored and ordinal responses, noise that varies

`pdPlot` refuses these models, but the ordinal ones, and the functions of recipe 4 and `interactionInvestigator` don't take these options either: use models without them there.
The printed summary of a model of varying noise gives the range and the median of the noise's standard deviation over the training rows.
Whether the noise varies: compare both models by `heteroskedasticCvs` (recipe 3) or by the coverage in recipe 15. Not for a response with many equal values, such as zeros, and the RMSE can be worse.
Its size at a row is in the draws of the standard deviation below, not in the `sigsq` of the summary.

```php
$parts = new ExtendedOptions(linearCovariates: ['x3'], randomIntercepts: 'g');   // the trees split on neither
$mixed = Bart::bartMachineExtended($train, $yTrain, $options, $parts, numThreads: 2);
$at = $mixed->predict($test);                                                    // mean, lower, upper, prediction_lower, prediction_upper, sd_mean
$slope = $mixed->getLinearPart()['beta']->columnMeans()[0];                         // of x3; random_intercepts are by $mixed->groups
echo implode(', ', $mixed->groups), ": $slope; noise {$at['sd_mean'][0]}\n";
$censoring = new ExtendedOptions(censored: array_map(static fn (int $e): bool => $e === 0, $event));
$aft = Bart::bartMachineExtended($x, array_map(log(...), $time), $options, $censoring, numThreads: 2);   // an accelerated failure time model; yUpper: intervals
$curves = $aft->bartMachineAftSurvival($test, [5, 10, 20], logScale: true);                 // names as predictSurvival()
$varying = new ExtendedOptions(heteroskedastic: true);                            // variancePriorSd: 0.75 (default 1.5) lets the noise vary less
$noisy = Bart::bartMachineExtended($train, $yTrain, $options, $varying, numThreads: 2);
$check($noisy->bartMachineGetSdPosterior($test)->rows === $test->rows);           // the draws of the noise's standard deviation at each row
$free = Bart::bartMachineExtended($train, $yTrain, $options->with(nonparametricErrors: true), new ExtendedOptions(), numThreads: 2);   // errors of any distribution
$check(count($free->getErrorDensity()['density']) === 201);                        // at ['grid']; the prediction intervals are of the same mixture
$ordinal = Bart::bartMachineOrdinal($train, $level, ['low', 'mid', 'high'], $options, numThreads: 2);
$check(count($ordinal->predictClass($test)) === $test->rows && $curves['survival_mean']->rows === 3);   // also $ordinal->getCutpoints()
$q90 = Bart::bartMachineExtended($train, $yTrain, $options->with(quantile: 0.9), new ExtendedOptions(), numThreads: 2);   // not the mean of y; k is 5 by default here
$check($q90->bartPredictForTestData($test, $yTest)->errors->checkLoss > 0);        // instead of the RMSE; no prediction intervals:
// models of two quantiles give an interval for a new y, but check its coverage on held-out rows: with few rows it can be well below
```

## 13. A Bayesian causal forest

R's `bart_machine_bcf()`: a forest for the response and a smaller one, more strongly shrunk, for the effect of the treatment.

```php
$muOptions = BcfModel::defaultOptions()->with(numTrees: 50, seed: 1, numChains: 2);   // R's defaults, not those of a plain model
$bcf = Bart::bartMachineBcf($x, $z, $yObserved, $muOptions, numThreads: 2);
echo $bcf->summary();                                                        // R's print()
$estimates = $bcf->summaryValues()['estimates'];                                       // ATE, ATT, ATC by mean, sd, lower, upper
$check(count($bcf->bcfEffects($test)['cate_mean']) === $test->rows && $estimates->get(0, 2) < $estimates->get(0, 3));
```

## 14. Counts: Poisson and negative binomial models

```php
$years = array_map(static fn (): float => 1 + 3 * $uniform(), range(1, 150));                 // the exposure: the time, or the population, of a count
$claims = array_map(static fn (float $t, float $v, float $w): float => floor($t * exp($v + $w) + $uniform()),
    $years, array_slice($columns['x1'], 0, 150), array_slice($columns['x2'], 0, 150));
$counts = Bart::bartMachineCount($train, $claims, $options, new WrapperOptions(family: 'negative_binomial', exposure: $years), numThreads: 2);
$c = $counts->predictCount($test, exposure: 10.0);                                      // of a new count over 10 years: mean, lower, upper, pi_lower, ...
$check($c['mean'][0] <= $c['pi_upper'][0]);
```

## 15. Checking a model before its numbers are reported

Before probabilities, intervals or effects are reported. R's checks of fitted models, of any kind of model; they predict out of fold, or new data (`newData:`, `newY:`, with `null` for the training data):

A passed `checkCalibration` is an average over the rows: intervals of constant noise can be too wide where the predictions are small and too narrow where they are large, and pass. So look at the
coverage by quarter of the prediction too, with enough rows in each. If it is uneven, compare with a model of noise that varies (`heteroskedastic: true`, recipe 12).

```php
$calibration = $chains->checkCalibration($train, kFolds: 3, seed: 1, numThreads: 2);    // small p-values speak against the predictive distributions
echo $calibration;                                                                      // R's text; ->table has the rows, ->figure R's plot
$largest = fn (array $y): float => max($y);                                             // a statistic of your own
foreach ($chains->checkPosteriorPredictive($train, ['variance', 'largest' => $largest], seed: 1, numThreads: 2)->table as $row) {
    printf("%s: %.2f, simulated %.2f to %.2f\n", $row['statistic'], $row['observed'], $row['lower'], $row['upper']);
}
$regions = $chains->checkSystematicErrorRegions($train, kFolds: 3, seed: 1, numThreads: 2);
echo $regions;                                                                          // where the predictions are too low or too high
$lowestFirst = array_map(static fn (float $v, float $error): float => $v - $error, $yTrain, $regions->errors);   // the predictions of the folds (the same seed: the same folds)
asort($lowestFirst);
foreach (array_chunk(array_keys($lowestFirst), 38) as $quarter) {                        // the share of y inside its 90% interval, by quarter of the prediction, from the lowest
    printf('%.2f ', count(array_filter($quarter, static fn (int $i): bool => abs($calibration->pit[$i] - 0.5) <= 0.45)) / count($quarter));
}
echo "\n";
$unlike = array_filter($chains->checkExtrapolation($train, $test)->table, fn (array $row): bool => $row['flagged'] === true);    // new rows unlike the training data
echo count($unlike), ' ', $chains->logPredictiveDensity(null, $test, $yTest)->table[0]['mean'], "\n";
echo $survival->checkSurvivalPredictions($x, kFolds: 3, seed: 1, numThreads: 2);            // concordance, Brier score, observed and expected events by group of risk
echo $causal->checkCausalAssumptions($x, seed: 1, numThreads: 2);                       // overlap, balance, and how strong a confounder would explain the effect away
$check($calibration->table[0]['p_value'] >= 0 && $calibration->figure !== null);
```

## 16. Building in the background: progress, and stopping early

For a fit of minutes or hours: `wait: false` gives a build at once, threads of the engine work on it, and your program goes on. The model is the one that waiting
gives. After `bartMachineStop` it has the draws made until then, as a shorter run with the same seed; stopped in the burn-in there is none, and `bartMachineWait` fails.
The other functions that build a model have it too. Here 1,000,000 draws are asked for, and the build is stopped once there are 1,000.
A build ends with the script or the request: it does not outlive a web page.

```php
$build = Bart::bartMachine($train, $yTrain, $options->with(numSamples: 1000000), numThreads: 2, wait: false);
while ($build->bartMachineProgress(convergence: false)->numSamplesCompleted < 1000) {    // without the convergence, which takes longer
    usleep(10000);                                                               // or other work
}
echo $build, "\n";                                                               // how far it is, as text
$soFar = $build->bartMachineProgress();                                          // also timeRemainingEstimate (minutes), convergence (R-hat so far), done
printf("%.4f done, sampling error %.4f\n", $soFar->progress, $soFar->samplingError);
$build->bartMachineStop();                                                       // enough; leave it out for all draws
$early = $build->bartMachineWait();                                              // waits for the end, and gives the model
$check($early->numDraws > 0 && $early->numDraws < 1000000 && count($early->predict($test)) === 50);
```

## 17. Missing predictor values: no imputation needed

Don't impute and don't drop rows: a split sends missing values to one side, or splits on whether a value is missing. Without `useMissingData` a missing value is an error, but in
`bartMachineBcf`, which has no such option and predicts missing covariates from the others by default.
`missingIndicators` adds a column per predictor with missing values, for when being missing may itself say something about the response.

```php
$holed = $columns;
$holed['x1'] = array_map(static fn (float $v): ?float => $uniform() < 0.2 ? null : $v, $columns['x1']);    // null and NAN are missing, also in a factor
$holedRows = static fn (int $from, int $count): DataTable =>
    DataTable::fromColumns(array_map(static fn (array $c): array => array_slice($c, $from, $count), $holed));
$ofMissing = Bart::bartMachine($holedRows(0, 150), $yTrain, $options->with(useMissingData: true, missingIndicators: true), numThreads: 2);
echo implode(', ', $ofMissing->featureNames), "\n";                              // M_x1 is the indicator
$check(count(array_filter($ofMissing->predict($holedRows(150, 50)), is_finite(...))) === 50);    // new data may have missing values too
```

## 18. A positive response with multiplicative effects: a model of its logarithm

For prices, costs or durations, where effects and noise are percentages. `responseTransform: ResponseTransform::Log` models `log(y)`, and predictions and intervals are of `y` itself: don't take
`exp` of them, and don't model `log(y)` yourself and take `exp` of the prediction, which is no mean of `y`. Where effects add up it predicts worse, so compare.

```php
$price = array_map(static fn (float $x1, float $x2): float => exp(1 + 2 * $x1 + $x2 + 0.3 * $normal()), $columns['x1'], $columns['x2']);
$ofLog = $options->with(responseTransform: ResponseTransform::Log);
$logModel = Bart::bartMachineExtended($train, array_slice($price, 0, 150), $ofLog, new ExtendedOptions(), numThreads: 2);
$ofPrice = $logModel->predict($test);                                            // mean (of price, not of its logarithm), lower, upper, prediction_lower, ...
$check(min($ofPrice['mean']) > 0 && min($ofPrice['prediction_lower']) > 0);
foreach ([$ofLog, $options] as $o) {                                             // both errors are on the scale of price
    echo $o->responseTransform->name, ': ', Bart::kFoldCv($x, $price, $o, [], kFolds: 3, numThreads: 2)->rmse[0], "\n";
}
$priceMedian = $logModel->predict($test, numThreads: 2, summarizePosteriorVia: 'median')['y_hat'];
// with heteroskedastic: true as well always take the median of the draws, also in kFoldCv and bartPredictForTestData: a few extreme draws can make the mean far too large
```

## 19. Interactions, constraints on them, and whether a linear model is enough

Constraints and weights are for what you know before you see the data (an additive model, a predictor that must not interact), not for what a first fit suggested.

```php
$pairs = Bart::interactionInvestigator($train, $yTrain, $options, numReplicates: 3, numThreads: 2);   // mean: features x features, the upper triangle
$counts = [];
foreach ($pairs->featureNames as $i => $a) {
    foreach (array_slice($pairs->featureNames, $i, null, true) as $j => $b) {
        $counts["$a and $b"] = $pairs->mean->get($i, $j);
    }
}
arsort($counts);
print_r(array_slice($counts, 0, 3));                                             // the pairs that are split on together most often. Counts, no test
// x1 and x2 may interact, the others only add up; a group per column gives an additive model
$constrained = $options->with(interactionConstraints: [['x1', 'x2'], ['x3'], ['g']]);
// prior weights of the predictors in the splits, one per column of the data; the dummies of a factor share its weight (in R: one per dummy). By
// default the data change them (sparse: true); sparse: false keeps them as they are
$weighted = $options->with(covPriorVec: [3, 3, 1, 1], sparse: false);
foreach ([$constrained, $weighted] as $o) {
    echo 'test RMSE ', Bart::bartMachine($train, $yTrain, $o, numThreads: 2)->bartPredictForTestData($test, $yTest)->regressionErrors->rmse, "\n";
}
$linear = Bart::linearityTest($train, $yTrain, $options, numPermutations: 20, numThreads: 2);
echo $linear->pValue, "\n";                                                      // small: y depends on x in a way that a linear model misses. Large: a linear model may do
$check($linear->pValue > 0 && $linear->pValue <= 1);
```

## 20. Posterior draws, averages of several models, and the training rows behind a prediction

The draws answer what the intervals do not: an interval for a difference, or the probability that one row's mean is larger than another's. Don't subtract the ends of two intervals.

```php
$draws = $model->bartMachineGetPosterior($test);                                 // rows x draws of f(x)
$difference = array_map(static fn (float $a, float $b): float => $a - $b, $draws->row(0), $draws->row(1));
sort($difference);
$size = count($difference);
echo $difference[(int) (0.025 * $size)], ' ', $difference[(int) (0.975 * $size)], "\n";    // a credible interval of f(row 0) - f(row 1)
echo count(array_filter($difference, static fn (float $v): bool => $v > 0)) / $size, "\n"; // the posterior probability that f(row 0) is the larger
$several = Bart::bartMachineArr($train, $yTrain, $options, numModels: 3, numThreads: 2);   // 3 models of the same data: predictions that depend less on the seed
$averaged = Bart::predictBartMachineArr($several, $test);                        // for intervals use numChains: 4 instead: more draws of one model
$weights = $model->getProjectionWeights($train, newData: $rows(150, 3));         // new rows x training rows: how much each training row counts in a prediction
$ofFirst = $weights->row(0);
arsort($ofFirst);
echo implode(', ', array_slice(array_keys($ofFirst), 0, 5)), "\n";               // the training rows that the prediction of the first row leans on most
$check($draws->rows === 50 && count($averaged) === 50 && $weights->rows === 3 && $weights->columns === 150);
```

## 21. Predicting on a GPU

Only for predictions (also draws and credible intervals) of many rows: below 1,000 the CPU does it, and models are always fitted on the CPU. It needs a library that is not part of the
package: `gpu/README.md` of the repository says how to build it, and the environment variable `BARTMACHINE_GPU_LIBRARY` is its path, set before the program starts. Whenever the GPU
cannot be used, the CPU predicts and no error says so: look at the status.

```php
Bart::setBartMachineGpu('auto');                                                 // or 'nvidia', 'amd', 'intel', 'apple'; for all models of the process
print_r(Bart::bartMachineGpuDevices());                                          // the GPUs found: empty without the library
$yHatGpu = $model->predict($test);
echo Bart::bartMachineGpuStatus(), "\n";                                         // the GPU that the last prediction used, or "CPU" and why: no library, no GPU, too few rows ...
Bart::setBartMachineGpu('off');                                                  // the default
$check(max(array_map(static fn (float $a, float $b): float => abs($a - $b), $yHatGpu, $model->predict($test))) < 1e-4);
```
