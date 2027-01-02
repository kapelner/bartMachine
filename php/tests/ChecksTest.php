<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\AssumptionChecks;
use Kapelner\BartMachine\AverageEffect;
use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BcfModel;
use Kapelner\BartMachine\CountType;
use Kapelner\BartMachine\ExtendedModel;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\FeatureUse;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Intervals;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\MulticlassModel;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Plots;
use Kapelner\BartMachine\SummaryValues;
use Kapelner\BartMachine\WrapperModel;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/**
 * The checks of the assumptions about the noise, the list of summary(), glance(), tidy() and augment() against bindings/reference/checks
 * (make_checks_reference.R): every number equal, but the p-values of R's own shapiro.test() and t.test().
 */
final class ChecksTest extends TestCase
{
    private const TESTS = ['breusch_pagan', 'white', 'bart', 'ljung_box', 'durbin_watson', 'bart_order', 'groups', 'bart_groups', 'morans_i', 'bart_coordinates',
        'shapiro_wilk', 't_test_mean_zero'];
    private const QUICK = ['numPermutations' => 19, 'numTrees' => 5, 'seed' => 3];

    /** @return array<string, list<float>> */
    private static function numbers(string $name): array
    {
        return NodesTest::numbersOf(dirname(__DIR__, 2) . "/bindings/reference/checks/$name.txt");
    }

    private static function near(array $want, array $got): void
    {
        foreach ($want as $i => $v) {
            self::assertEqualsWithDelta($v, $got[$i], 1e-9 * abs($v));
        }
    }

    private static function same(array $want, string $name, AssumptionChecks $got, bool $near = false): void
    {
        $of = static fn (string $what): array => array_map(static fn ($t): float => (float) $t->$what, $got->tests);
        NodesTest::same($want, "$name.test", array_map(static fn ($t): float => (float) array_search($t->test, self::TESTS, true), $got->tests));
        if ($near) {
            self::near($want["$name.statistic"], $of('statistic'));
            self::near($want["$name.p_value"], $of('pValue'));
            self::assertNan($got->tests[0]->df);
        } else {
            NodesTest::same($want, "$name.statistic", $of('statistic'));
            NodesTest::same($want, "$name.p_value", $of('pValue'));
            NodesTest::same($want, "$name.df", $of('df'));
        }
        NodesTest::same($want, "$name.n", $of('n'));
        NodesTest::same($want, "$name.residuals", $got->residuals);
    }

    /** Every number of the reference is there, and nothing else is but the time of the build and, of a loaded model, the threads. */
    private static function sameSummary(array $want, string $name, SummaryValues $got): void
    {
        $names = [];
        foreach ($want as $key => $values) {
            if (str_starts_with($key, "$name.")) {
                $names[] = $what = substr($key, strlen($name) + 1);
                str_ends_with($what, '_p_val') ? self::near($values, $got->values->values($what)) : NodesTest::same($want, $key, $got->values->values($what));
            }
        }
        self::assertNotSame([], $names);
        self::assertSame([], array_values(array_diff($got->values->names(), $names, ['time_to_build', 'num_cores'])));
        self::assertSame(Bart::engineVersion(), $got->version);
    }

    public function testTheChecksAreRs(): void
    {
        $want = self::numbers('regression');
        $r = new Reference('regression');
        $model = $r->fit(2);
        $places = array_map(null, Reference::numbers($r->raw['x1']), Reference::numbers($r->raw['x2']));
        $given = ['order' => $want['order'], 'groups' => $r->raw['group'], 'coordinates' => $places, 'numPermutations' => 99, 'bartPermutations' => 19,
            'numTrees' => 5, 'seed' => 4];
        foreach ([1, 3] as $threads) {
            $shares = [];
            $progress = static function (float $share) use (&$shares): void {
                $shares[] = $share;
            };
            $h = $model->checkAssumptionHomoskedasticity($r->data, ...self::QUICK, numThreads: $threads, progress: $progress);
            self::same($want, 'homoskedasticity', $h);
            foreach ($r->response->values as $i => $y) {
                self::assertEqualsWithDelta($y, $h->fitted[$i] + $h->residuals[$i], 1e-12);
            }
            $outOfFold = ['residuals' => 'out_of_fold', 'kFolds' => 4, 'numThreads' => $threads];
            $folds = $model->checkAssumptionHomoskedasticity($r->data, ...self::QUICK, ...$outOfFold);
            self::same($want, 'homoskedasticity_folds', $folds);
            // the plot has the residuals that were tested, against their fitted values or the response
            self::assertSame(Plots::checkAssumptionHomoskedasticity($h->fitted, $h->residuals)->json(), $h->figure->json());
            self::assertSame(Plots::checkAssumptionHomoskedasticity($folds->fitted, $folds->residuals)->json(), $folds->figure->json());
            self::assertFalse($h->figure->json() === $folds->figure->json());
            $sum = array_map(static fn (float $a, float $b): float => $a + $b, $folds->fitted, $folds->residuals);
            self::assertSame(Plots::checkAssumptionHomoskedasticity($sum, $folds->residuals, false)->json(),
                $model->checkAssumptionHomoskedasticity($r->data, ...self::QUICK, ...$outOfFold, heteroPlot: 'ys')->figure->json());
            self::same($want, 'independence', $model->checkAssumptionIndependence(...$given, numThreads: $threads, progress: $progress));
            self::assertNotSame([], $shares);
        }
        $white = $model->checkAssumptionHomoskedasticity($r->data, ['white']);
        self::assertSame([$white->test('white')], $white->tests);
        StudiesTest::refused('was not run', static fn () => $white->test('bart'), \OutOfBoundsException::class);
        $some = $model->checkAssumptionIndependence(...$given, tests: ['morans_i', 'ljung_box'], maxLag: 3, kNeighbors: 4);
        self::same($want, 'independence_some', $some);
        self::assertSame(['order', 'coordinates'], array_column($some->tests, 'structure'));
        self::assertNull($some->fitted);
        $numbers = array_map(static fn (string $g): int => ['blue' => -5, 'green' => 2, 'red' => 10][$g], $r->raw['group']);
        $byNumber = $model->checkAssumptionIndependence(groups: $numbers, numPermutations: 99, bartPermutations: 19, numTrees: 5, seed: 4);
        self::assertSame(array_slice($want['independence.p_value'], 3, 2), array_column($byNumber->tests, 'pValue'));
        self::same($want, 'normality', $model->checkAssumptionErrorNormality(), true);

        PlotsTest::check($model->checkAssumptionErrorNormality()->figure, 'Assessment of Normality');
        $noFigure = $model->checkAssumptionErrorNormality(plot: false);
        self::assertNull($noFigure->figure);
        self::same($want, 'normality', $noFigure, true);
        PlotsTest::check($white->figure, 'Fitted Values');
        PlotsTest::check($model->checkAssumptionHomoskedasticity($r->data, ['white'], heteroPlot: 'ys')->figure, 'Actual Values');
        $plain = $model->checkAssumptionHomoskedasticity($r->data, ...self::QUICK, plot: false);
        self::assertNull($plain->figure);
        self::same($want, 'homoskedasticity', $plain);
        self::assertNull($some->figure);
        StudiesTest::refused('yhats', static fn () => $model->checkAssumptionHomoskedasticity($r->data, heteroPlot: 'x'));
        StudiesTest::refused('out_of_fold', static fn () => $model->checkAssumptionHomoskedasticity($r->data, residuals: 'x'));
        StudiesTest::refused('kFolds', static fn () => $model->checkAssumptionHomoskedasticity($r->data, residuals: 'out_of_fold', kFolds: 1));

        StudiesTest::refused('there is no test', static fn () => $model->checkAssumptionHomoskedasticity($r->data, ['levene']));
        StudiesTest::refused('ljung_box', static fn () => $model->checkAssumptionHomoskedasticity($r->data, ['ljung_box']));
        StudiesTest::refused('structure', static fn () => $model->checkAssumptionIndependence());
        StudiesTest::refused('per training row', static fn () => $model->checkAssumptionIndependence(order: [1, 2]));
        StudiesTest::refused('interrupted', static fn () => $model->checkAssumptionHomoskedasticity($r->data, progress: static fn (): bool => false),
            InterruptedException::class);
        $loaded = Model::fromBytes($model->toBytes());
        StudiesTest::refused('loaded model', static fn () => $loaded->checkAssumptionErrorNormality());
        StudiesTest::refused('loaded model', static fn () => $loaded->checkAssumptionIndependence(...$given));
    }

    /** @return list<array{string}> */
    public static function names(): array
    {
        return [['regression'], ['classification']];
    }

    #[DataProvider('names')]
    public function testSummaryGlanceAndTidyAreRs(string $name): void
    {
        $want = self::numbers($name);
        $model = (new Reference($name))->fit(2);
        $loaded = Model::fromBytes($model->toBytes());
        $summary = $model->summaryValues();
        self::sameSummary($want, 'summary', $summary);
        self::assertSame([$name, 'f(x)'], [$summary->predType, $summary->rhatOf]);
        self::assertGreaterThanOrEqual(0, $summary->values->scalar('time_to_build'));
        self::sameSummary($want, 'summary_loaded', $loaded->summaryValues());
        $g = $model->glance();
        foreach (['nobs' => $g->nobs, 'num_predictors' => $g->numPredictors, 'num_trees' => $g->numTrees, 'num_samples' => $g->numSamples,
            'num_chains' => $g->numChains, 'rhat' => $g->rhat, 'sigma' => $g->sigma, 'rmse' => $g->rmse, 'r.squared' => $g->rSquared,
            'misclassification_error' => $g->misclassificationError] as $what => $value) {
            self::assertSame($want["glance.$what"][0] ?? null, $value === null ? null : (float) $value, $what);
        }
        self::assertSame([null, null, null], [$loaded->glance()->nobs, $loaded->glance()->rmse, $loaded->glance()->misclassificationError]);
        foreach (['tidy' => CountType::Splits, 'tidy_trees' => CountType::Trees] as $of => $type) {
            $tidy = $model->tidy($type);
            NodesTest::same($want, "$of.term", array_map(static fn (FeatureUse $f): float => (float) array_search($f->term, $model->featureNames, true), $tidy));
            NodesTest::same($want, "$of.inclusion_proportion", array_column($tidy, 'inclusionProportion'));
            NodesTest::same($want, "$of.count", array_map(static fn (FeatureUse $f): float => (float) $f->count, $tidy));
        }
        $r = new Reference($name);
        $tested = $model->bartPredictForTestData($r->data, $name === 'regression' ? $r->response->values : $r->raw['y'], numThreads: 2); // the training rows
        if ($name === 'regression') {
            self::assertSame($model->predict($r->data), $tested->yHat);
            self::assertSame([null, null, null], [$tested->yHatLabels, $tested->pHat, $tested->classificationErrors]);
            self::assertSame(array_map(static fn (float $y, float $p): float => $y - $p, $r->response->values, $tested->yHat), $tested->e);
            foreach (['L1_err' => 'l1', 'L2_err' => 'l2', 'rmse' => 'rmse', 'PseudoRsq' => 'pseudoRsq'] as $what => $error) {
                self::near($want["summary.$what"], [$tested->regressionErrors->$error]);
            }
        } else {
            self::assertSame($model->predict($r->data), $tested->pHat);
            self::assertSame($model->predictClass($r->data), $tested->yHatLabels);
            self::assertSame([null, null, null], [$tested->yHat, $tested->e, $tested->regressionErrors]);
            self::assertEqualsWithDelta($want['glance.misclassification_error'][0], $tested->classificationErrors->misclassified, 5e-4);
            $strict = $model->bartPredictForTestData($r->data, $r->raw['y'], 0.7);
            self::assertSame($model->predictClass($r->data, 0.7), $strict->yHatLabels);
            self::assertEquals(Bart::classificationErrors($r->response->values, $tested->pHat, 0.7), $strict->classificationErrors);
            StudiesTest::refused('new_y has levels the model was not trained on: x', static fn () => $model->bartPredictForTestData($r->data, array_fill(0, $r->data->rows, 'x')));
            self::assertSame($tested->yHatLabels, $loaded->bartPredictForTestData($r->data, $r->raw['y'])->yHatLabels);
            $unnamed = Model::fromBytes($model->toBytes(2));
            StudiesTest::refused('names of its classes', static fn () => $unnamed->bartPredictForTestData($r->data, $r->raw['y']), \LogicException::class);
        }
        StudiesTest::refused('newY has 1 values', static fn () => $model->bartPredictForTestData($r->data, [1]));
        if ($name === 'classification') {
            StudiesTest::refused('regression', static fn () => $model->checkAssumptionErrorNormality());
            StudiesTest::refused('prob_rule', static fn () => $model->summaryValues(1.0));
        }
    }

    public function testTidyAndAugmentOfACausalModelAreRs(): void
    {
        $want = self::numbers('causal');
        $wrappers = dirname(__DIR__, 2) . '/bindings/reference/wrappers';
        $loaded = Bart::bartMachineLoad("$wrappers/causal.bart");
        foreach (['tidy' => null, 'tidy_80' => 0.8] as $name => $level) {
            $t = $loaded->tidy($level);
            self::assertSame(['ATE', 'ATT', 'ATC'], array_column($t, 'term'));
            foreach (['estimate' => 'estimate', 'std.error' => 'stdError', 'conf.low' => 'confLow', 'conf.high' => 'confHigh'] as $what => $property) {
                NodesTest::same($want, "$name.$what", array_column($t, $property));
            }
            NodesTest::same($want, "$name.n", array_map(static fn (AverageEffect $e): float => (float) $e->n, $t));
        }
        ExtendedTest::setUpBeforeClass();
        $z = ExtendedTest::numbers('treatment');
        $options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $fitted = Bart::bartMachineCausal(ExtendedTest::everyRow(), $z, ExtendedTest::numbers('y'), $options, numThreads: 2);
        $fit = $fitted->fitResults();
        $columns = $fitted->augment($z);
        self::assertSame(['treatment', 'fitted', 'mu_0', 'mu_1', 'cate', 'cate_sd', 'cate_lower', 'cate_upper', 'flagged'], array_keys($columns));
        self::assertSame($fit['cate_mean'], $columns['cate']);
        foreach ($z as $i => $t) {
            self::assertSame($fit[$t === 1.0 ? 'mu_1' : 'mu_0'][$i], $columns['fitted'][$i]);
        }
        StudiesTest::refused('training rows', static fn () => $loaded->augment($z));
        StudiesTest::refused('1 values', static fn () => $fitted->augment([1]));
        StudiesTest::refused('causal', static fn () => Bart::bartMachineLoad("$wrappers/hurdle.bart")->tidy());
    }

    /** The held-out errors of data given as test data, in the list and in the text. */
    private static function sameErrors(array $want, string $name, Model|ExtendedModel|MulticlassModel $model, \Kapelner\BartMachine\DataTable $x, array $y): string
    {
        $given = ['newData' => $x, 'newY' => array_reverse($y), 'numThreads' => 2];
        $list = $model->summaryValues(...$given)->values;
        $names = array_values(array_diff($list->names(), $model->summaryValues()->values->names(), ['unreliable_means']));
        self::assertSame($name === 'errors_of_log', isset($list['unreliable_means']));
        $expected = array_values(array_filter(array_keys($want), static fn (string $key): bool => str_starts_with($key, "$name.")));
        self::assertCount(3, $expected);
        self::assertEqualsCanonicalizing($expected, array_map(static fn (string $what): string => "$name.$what", $names));
        foreach ($names as $what) {
            NodesTest::same($want, "$name.$what", $list->values($what));
        }
        $text = $model->summary(...$given);
        self::assertStringContainsString('held-out statistics (n = ' . count($y), $text);
        self::assertStringNotContainsString('held-out error:', $text);
        self::assertStringContainsString('held-out error:', $model->summary());
        return $text;
    }

    #[DataProvider('names')]
    public function testTheHeldOutErrorsAreRs(string $name): void
    {
        $r = new Reference($name);
        $model = $r->fit(2);
        $text = self::sameErrors(self::numbers($name), 'errors', $model, $r->data, $name === 'regression' ? $r->response->values : $r->raw['y']);
        $lines = static fn (string $text): array => array_values(array_filter(explode("\n", $text), static fn (string $line): bool => !str_starts_with($line, 'built in')));
        self::assertSame($lines((string) file_get_contents(dirname(__DIR__, 2) . "/bindings/reference/$name/summary_held_out.txt")), $lines($text));
        StudiesTest::refused('both newData and newY', static fn () => $model->summary(newData: $r->data));
        StudiesTest::refused('newY has 1 values', static fn () => $model->summary(newData: $r->data, newY: [1]));
    }

    public function testTheHeldOutErrorsOfTheExtendedModelsAreRs(): void
    {
        ExtendedTest::setUpBeforeClass();
        $y = ExtendedTest::numbers('y');
        foreach (['mixed' => $y, 'mixed_class' => array_map(static fn (float $e): string => (string) (int) $e, ExtendedTest::numbers('event')),
            'ordinal' => array_map(static fn (float $v): string => $v <= 0.8 ? 'low' : ($v <= 1.6 ? 'mid' : 'high'), $y), 'heteroskedastic' => $y,
            'of_log' => ExtendedTest::numbers('time')] as $name => $response) {
            $text = self::sameErrors(self::numbers('extended'), "errors_$name", ExtendedTest::fit($name, 2), ExtendedTest::everyRow(), $response);
            self::assertSame($name === 'of_log', str_contains($text, 'on the scale of y'));
        }
        $censored = ExtendedTest::fit('censored', 2);
        self::assertStringNotContainsString('held-out error:', $censored->summary());
        StudiesTest::refused('censored', static fn () => $censored->summary(ExtendedTest::everyRow(), $y));
    }

    public function testTheOtherModelsSummariesAreRs(): void
    {
        $want = self::numbers('extended');
        $texts = StudiesTest::textsOf(dirname(__DIR__, 2) . '/bindings/reference/checks/messages.txt');
        ExtendedTest::setUpBeforeClass();
        foreach (['mixed' => 'regression', 'mixed_class' => 'classification', 'censored' => 'regression', 'ordinal' => 'ordinal',
            'heteroskedastic' => 'regression'] as $name => $predType) {
            $model = null;
            [$text, $warnings] = StudiesTest::printed(static function () use ($name, &$model): void {
                $model = ExtendedTest::fit($name, 2, verbose: true);
            });
            self::assertSame($texts[$name], explode("\n", rtrim($text, "\n")), $name);
            self::assertSame([], $warnings);
            self::assertSame(['', []], StudiesTest::printed(static fn () => ExtendedTest::fit($name, 2)));
            self::sameSummary($want, "summary_$name", $model->summaryValues());
            self::assertSame([$predType, 80], [$model->glance()->predType, $model->glance()->nobs]);
            if ($name === 'mixed') { // R's plot_y_vs_yhat() of such a model
                $at = $model->predict(ExtendedTest::everyRow());
                $figure = Plots::plotYVsYhatOf(ExtendedTest::numbers('y'), $at['mean'], new Intervals($at['prediction_lower'], $at['prediction_upper']), Plots::PREDICTION);
                self::assertGreaterThan(1000, strlen($figure->png(300, 200)));
            }
            if ($predType === 'regression') {
                $normality = $model->checkAssumptionErrorNormality();
                PlotsTest::check($normality->figure, 'Assessment of Normality');
                self::assertNull($model->checkAssumptionErrorNormality(plot: false)->figure);
                self::assertSame(['shapiro_wilk', 't_test_mean_zero'], array_column($normality->tests, 'test'));
                NodesTest::same($want, "normality_$name.n", array_map(floatval(...), array_column($normality->tests, 'n')));
                self::near($want["normality_$name.statistic"], array_column($normality->tests, 'statistic'));
                self::near($want["normality_$name.p_value"], array_column($normality->tests, 'pValue'));
                self::assertEqualsWithDelta($want["normality_$name.residuals"], $normality->residuals, 1e-12);
                StudiesTest::refused('linear part', static fn () => $model->trees()->checkAssumptionHomoskedasticity(ExtendedTest::everyRow()));
            } else {
                StudiesTest::refused('regression', static fn () => $model->checkAssumptionErrorNormality());
            }
        }
    }

    public function testTheMessagesOfTheOtherAdditionsAreRs(): void
    {
        $texts = StudiesTest::textsOf(dirname(__DIR__, 2) . '/bindings/reference/checks/messages.txt');
        ExtendedTest::setUpBeforeClass();
        foreach (['interval', 'ordinal_cloglog'] as $name) {
            [$text, $warnings] = StudiesTest::printed(static fn () => ExtendedTest::fit($name, 2, verbose: true));
            self::assertSame($texts[$name], explode("\n", rtrim($text, "\n")), $name);
            self::assertSame([], $warnings);
            self::assertSame(['', []], StudiesTest::printed(static fn () => ExtendedTest::fit($name, 2)));
        }
        // the options that have a message, and a response of integers
        $options = new Options(numTrees: 7, numBurnIn: 5, numSamples: 10, numChains: 2, seed: 7, dispersedStarts: true, thin: 2, numCuts: 20, sigSqEst: 2.0,
            useMissingData: true, missingIndicators: true);
        $y = array_map(static fn (float $v): int => (int) round(10 * $v), ExtendedTest::numbers('y'));
        [$text, $warnings] = StudiesTest::printed(static fn () => Bart::bartMachineExtended(ExtendedTest::everyRow(), $y, $options,
            new ExtendedOptions(randomIntercepts: 'g'), 2, verbose: true));
        self::assertSame($texts['mixed_options'], explode("\n", rtrim($text, "\n")));
        self::assertSame([], $warnings);
    }

    public function testMulticlassSummariesAreRs(): void
    {
        MulticlassTest::setUpBeforeClass();
        foreach (['sequential', 'probit_independent', 'probit'] as $method) {
            $model = MulticlassTest::fitted($method);
            $summary = $model->summaryValues();
            self::sameSummary(self::numbers('multiclass'), "summary_$method", $summary);
            self::assertSame(['multiclass', $method, ['hi', 'lo', 'mid']], [$summary->predType, $summary->multiclassMethod, $summary->classes]);
            self::sameErrors(self::numbers('multiclass'), "errors_$method", $model, ...MulticlassTest::everyRow());
        }
    }

    public function testTheNamesAreRs(): void
    {
        $before = ['checkHomoskedasticity', 'checkIndependence', 'checkErrorNormality', 'fit', 'fitCv', 'fitOrdinal', 'fitCausal', 'load', 'save', 'classify', 'posterior',
            'probabilities', 'probabilityDraws', 'credibleIntervals', 'predictionIntervals', 'partialDependence', 'sigsqs', 'splitCounts', 'inclusionProportions',
            'scaledProjectionWeights', 'convergenceDiagnostics', 'causalEffects', 'eventCurves', 'hazardRatio', 'results', 'summaryText'];
        foreach ([Bart::class, Model::class, MulticlassModel::class, ExtendedModel::class, WrapperModel::class, BcfModel::class] as $class) {
            $public = array_map(static fn (\ReflectionMethod $m): string => $m->getName(), (new \ReflectionClass($class))->getMethods(\ReflectionMethod::IS_PUBLIC));
            self::assertSame([], array_values(array_intersect($before, $public)), $class);
        }
        foreach (['residuals', 'partialDependence', 'yVsYhat'] as $name) {
            self::assertFalse(method_exists(Plots::class, $name), $name);
        }
        foreach (['sigsqs', 'acceptance', 'treeNumNodes', 'treeDepths'] as $name) {
            self::assertTrue((new \ReflectionMethod(Plots::class, $name))->isPrivate(), $name);
        }
    }

    public function testTheBuildOfTheLibrary(): void
    {
        $info = Bart::bartMachineBuildInfo();
        self::assertSame(['version', 'compiler', 'openmp', 'kernels', 'fast_math'], array_keys($info));
        self::assertSame(Bart::engineVersion(), $info['version']);
    }

    public function testTheChoiceOfAGpu(): void
    {
        try {
            Bart::setBartMachineGpu('off');
            self::assertSame('CPU (no GPU was asked for)', Bart::bartMachineGpuStatus());
            Bart::setBartMachineGpu();
            self::assertNotSame('', Bart::bartMachineGpuStatus());
            foreach (Bart::bartMachineGpuDevices() as $gpu) {
                self::assertGreaterThan(0, $gpu['memory']);
            }
            $this->expectExceptionMessage('gpu must be auto, off');
            Bart::setBartMachineGpu('cuda');
        } finally {
            Bart::setBartMachineGpu('off');
        }
    }
}
