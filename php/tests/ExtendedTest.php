<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BcfModel;
use Kapelner\BartMachine\BcfOptions;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\ConvergenceDiagnostics;
use Kapelner\BartMachine\CvOptions;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedModel;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use Kapelner\BartMachine\WrapperModel;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/**
 * The models whose sampler does more than the trees and the causal forests against bindings/reference/extended (make_extended_reference.R): the same files,
 * numbers and texts, as cpp_tests/test_extended.py checks through the C interface.
 */
final class ExtendedTest extends TestCase
{
    private const LABELS = ['low', 'mid', 'high'];
    private static string $folder;
    private static Options $options;
    /** @var array<string, list<string>> */
    private static array $columns;
    /** @var list<float> */
    private static array $y;

    public static function setUpBeforeClass(): void
    {
        $reference = dirname(__DIR__, 2) . '/bindings/reference';
        self::$folder = "$reference/extended";
        self::$options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $lines = array_map(static fn (string $l): array => explode(',', $l), file("$reference/wrappers/data.csv", FILE_IGNORE_NEW_LINES));
        $names = array_shift($lines);
        self::$columns = array_combine($names, array_map(static fn (int $j): array => array_column($lines, $j), array_keys($names)));
        self::$y = self::numbers('y');
    }

    /** @return list<float> */
    public static function numbers(string $name): array
    {
        return array_map(floatval(...), self::$columns[$name]);
    }

    /** The rows given; the last one in the group given, if any, which the training data may not have. */
    private static function table(array $rows, ?string $lastGroup = null): DataTable
    {
        $at = static fn (array $c): array => array_map(static fn (int $i): mixed => $c[$i], $rows);
        $g = $at(self::$columns['g']);
        $g[count($g) - 1] = $lastGroup ?? end($g);
        return DataTable::fromColumns(['x1' => $at(self::numbers('x1')), 'x2' => $at(self::numbers('x2')), 'g' => $g]);
    }

    public static function everyRow(): DataTable
    {
        return self::table(array_keys(self::$y));
    }

    private static function extra(): DataTable
    {
        return DataTable::fromColumns(['x1' => [0.5], 'x2' => [0.5], 'g' => ['a'], 'extra' => [0]]);
    }

    private static function sameText(string $name, string $text): void
    {
        $masked = preg_replace('/built in [0-9.e-]+ secs on [0-9]+ cores?,/', 'built in <time> secs on 2 cores,', $text);
        self::assertSame(StudiesTest::textsOf(self::$folder . '/messages.txt')[$name], explode("\n", substr($masked, 0, -1)), $name);
    }

    public static function fit(string $name, int $numThreads, ?callable $progress = null, bool $verbose = false): ExtendedModel
    {
        $of = static fn (Response|array $response, ExtendedOptions $e, ?ResponseTransform $transform = null): ExtendedModel =>
            Bart::bartMachineExtended(self::everyRow(), $response, self::$options->with(responseTransform: $transform), $e, $numThreads, $progress, verbose: $verbose);
        $levels = array_map(static fn (float $v): string => $v <= 0.8 ? 'low' : ($v <= 1.6 ? 'mid' : 'high'), self::$y);
        $ordinal = static fn (ExtendedOptions $e): ExtendedModel =>
            Bart::bartMachineOrdinal(self::everyRow(), $levels, self::LABELS, self::$options, $e, $numThreads, $progress, verbose: $verbose);
        return match ($name) {
            'mixed' => $of(self::$y, new ExtendedOptions(linearCovariates: ['x2'], randomIntercepts: 'g')),
            'mixed_class' => $of(Response::classes(self::$columns['event']), new ExtendedOptions(randomIntercepts: 'g')),
            'censored' => $of(NodesTest::numbersOf(self::$folder . '/censored_response.txt')['log_time'], new ExtendedOptions(censored: self::censored())),
            'interval' => $of(self::$y, new ExtendedOptions(linearCovariates: ['x2'],
                yUpper: array_map(static fn (float $v, int $i): float => $v + ($i % 3 === 0 ? 0.5 : 0), self::$y, array_keys(self::$y)))),
            'ordinal' => $ordinal(new ExtendedOptions(linearCovariates: ['x2'])),
            'ordinal_cloglog' => $ordinal(new ExtendedOptions(ordinalLink: 'cloglog')),
            'heteroskedastic' => $of(self::$y, new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5)),
            'heteroskedastic_prior' => $of(self::$y, new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: 0.5)),
            'of_log' => $of(self::numbers('time'), new ExtendedOptions(), ResponseTransform::Log),
            'of_log_mixed' => $of(self::numbers('time'), new ExtendedOptions(linearCovariates: ['x2'], randomIntercepts: 'g', heteroskedastic: true, numVarianceTrees: 5),
                ResponseTransform::Log),
        };
    }

    /** @return list<bool> */
    private static function censored(): array
    {
        return array_map(static fn (float $e): bool => $e === 0.0, self::numbers('event'));
    }

    public static function models(): array
    {
        return [['mixed', ModelKind::RandomIntercepts], ['mixed_class', ModelKind::RandomIntercepts], ['censored', ModelKind::Censored],
            ['interval', ModelKind::LinearPart], ['ordinal', ModelKind::Ordinal], ['ordinal_cloglog', ModelKind::Ordinal],
            ['heteroskedastic', ModelKind::Heteroskedastic], ['heteroskedastic_prior', ModelKind::Heteroskedastic], ['of_log', ModelKind::LogResponse], ['of_log_mixed', ModelKind::LogResponse]];
    }

    public function testThePriorOfTheVarianceForest(): void
    {
        $of = static fn (float $sd): ExtendedModel => Bart::bartMachineExtended(self::everyRow(), self::$y, self::$options,
            new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: $sd), 2);
        self::assertSame(1.5, (new ExtendedOptions())->variancePriorSd);
        self::assertTrue($of(1.5)->toBytes() === file_get_contents(self::$folder . '/heteroskedastic.bart'));
        self::assertStringNotContainsString('Prior of the noise', $of(1.5)->summary());
        self::assertStringContainsString('Prior of the noise: standard deviation of log s^2(x) = 0.5', $of(0.5)->summary());
        $model = $of(1.5);
        $values = $model->summaryValues()->values;  // the numbers are checked against R's with the summaries
        $glance = $model->glance();
        self::assertNan($values->scalar('sigsq_mean'));
        self::assertNull($glance->sigma);
        self::assertSame([$values->scalar('noise_sd_min'), $values->scalar('noise_sd_median'), $values->scalar('noise_sd_max')],
            [$glance->noiseSdMin, $glance->noiseSdMedian, $glance->noiseSdMax]);
        self::assertTrue($glance->noiseSdMin < $glance->noiseSdMedian && $glance->noiseSdMedian < $glance->noiseSdMax);
        self::assertNull(ExtendedModel::fromBytes($model->toBytes())->glance()->noiseSdMin);
        $prior = new ExtendedOptions(randomIntercepts: 'g', variancePriorSd: 0.5);
        $alone = new ExtendedOptions(variancePriorSd: 0.5);
        $cases = [...array_map(static fn (float $sd): array => ['between 0.01 and 10', static fn () => $of($sd)], [0.0, 0.001, 11.0, NAN]),
            ['needs heteroskedastic', static fn () => Bart::bartMachineExtended(self::everyRow(), self::$y, self::$options, $prior)],
            ['needs heteroskedastic', static fn () => Bart::kFoldCv(self::everyRow(), self::$y, self::$options, [], 3, extendedOptions: $alone)],
            ['needs heteroskedastic', static fn () => Bart::bartMachineCV(self::everyRow(), self::$y, self::$options, extendedOptions: $alone)]];
        foreach ($cases as [$says, $call]) {
            try {
                $call();
                self::fail("no error: $says");
            } catch (\InvalidArgumentException $e) {
                self::assertStringContainsString($says, $e->getMessage());
            }
        }
    }

    private static function sameDiagnostics(string $name, ConvergenceDiagnostics $d): void
    {
        $values = [];
        foreach (NodesTest::numbersOf(self::$folder . '/convergence.txt') as $key => $numbers) {
            if (str_starts_with($key, "$name.")) {
                $values[substr($key, strlen($name) + 1)] = $numbers;
            }
        }
        ConvergenceTest::checkValues($values, $name, $d);
        self::assertSame(StudiesTest::textsOf(self::$folder . '/convergence_messages.txt')[$name], explode("\n", substr($d->text, 0, -1)), $name);
    }

    #[DataProvider('models')]
    public function testTheConvergenceDiagnosticsAreOfTheWholeModel(string $name, ModelKind $kind): void
    {
        $model = self::fit($name, 2);
        self::sameDiagnostics($name, $model->bartMachineConvergenceDiagnostics(self::everyRow(), numThreads: 2));
        self::assertSame([$kind === ModelKind::LogResponse ? 1.0 : 0.0], $model->bartMachineConvergenceDiagnostics()->values->values('log_response'));
        if (in_array($name, ['mixed', 'ordinal', 'of_log'], true)) {
            $loaded = Bart::bartMachineLoad(self::$folder . "/$name.bart");
            self::assertInstanceOf(ExtendedModel::class, $loaded);
            self::sameDiagnostics("{$name}_loaded", $loaded->bartMachineConvergenceDiagnostics());
        }
        if ($name === 'mixed') {
            self::sameDiagnostics('mixed_rows', $model->bartMachineConvergenceDiagnostics(self::everyRow(), rows: [4, 0, 59, 21, 36], rhatThreshold: 1.05,
                gewekeFrac1: 0.2, gewekeFrac2: 0.4, gewekeZThreshold: 1.0, maxRowsShown: 1));
            $this->expectException(\InvalidArgumentException::class);
            $this->expectExceptionMessage('x2');
            $model->bartMachineConvergenceDiagnostics(DataTable::fromColumns(['x1' => self::numbers('x1')]));
        }
    }

    #[DataProvider('models')]
    public function testTheExtendedModelsAreRs(string $name, ModelKind $kind): void
    {
        $want = NodesTest::numbersOf(self::$folder . "/$name.txt");
        $file = file_get_contents(self::$folder . "/$name.bart");
        $shares = [];
        $progress = static function (float $share) use (&$shares): void {
            $shares[] = $share;
        };
        self::assertTrue(self::fit($name, 1, $progress)->toBytes() === $file);
        self::assertNotEmpty($shares);
        self::assertTrue(min($shares) >= 0 && max($shares) <= 1);
        $mixed = str_contains($name, 'mixed');
        $ofLog = $kind === ModelKind::LogResponse;
        $at = self::table([0, 1, 2, 3, 4, 5, 6, 7, 8, 0], $mixed ? 'd' : null);
        $fitted = self::fit($name, 2);
        $loaded = Bart::fromBytes($file);
        self::assertInstanceOf(ExtendedModel::class, $loaded);
        foreach (['fit' => $fitted, 'loaded' => $loaded] as $state => $m) {
            self::assertTrue($m->toBytes() === $file);
            self::assertSame([$kind, 100, $name === 'mixed_class'], [$m->kind, $m->numDraws, $m->isClassification]);
            self::assertSame([$name === 'censored' || $name === 'interval', $kind === ModelKind::Heteroskedastic || $name === 'of_log_mixed', $ofLog],
                [$m->isCensored, $m->isHeteroskedastic, $m->isLogResponse]);
            self::assertSame($kind === ModelKind::Ordinal ? self::LABELS : ($m->isClassification ? ['1', '0'] : []), $m->labels);
            self::assertSame($mixed ? 'g' : null, $m->randomIntercepts);
            self::assertSame($mixed ? ['a', 'b', 'c'] : [], $m->groups);
            self::assertSame(isset($want['beta']) ? ['x2'] : [], $m->linearCovariates);
            $got = $m->predict($at, 0.95, true, 2);
            foreach (['mean', 'lower', 'upper', 'draws', 'prediction_lower', 'prediction_upper', 'sd_mean', 'sd_draws', 'class_probs', 'class'] as $key) {
                self::assertSame(isset($want[$key]), isset($got[$key]), $key);
                if (isset($want[$key])) {
                    NodesTest::same($want, $key, $got->values($key));
                }
            }
            self::assertFalse(isset($m->predict($at)['draws']));
            if (isset($want['beta']) || isset($want['tau_sq'])) {
                $part = $m->getLinearPart();
                self::assertEqualsCanonicalizing(array_values(array_filter(['beta', 'random_intercepts', 'tau_sq'],
                    static fn (string $k): bool => isset($want[$k]))), $part->names());
                foreach ($part->names() as $key) {
                    NodesTest::same($want, $key, $part->values($key));
                }
            } else {
                StudiesTest::refused('neither', static fn () => $m->getLinearPart());
            }
            if ($kind === ModelKind::Ordinal) {
                NodesTest::same($want, 'cutpoints', StudiesTest::flat($m->getCutpoints()));
                self::assertSame(array_map(static fn (float $c): string => self::LABELS[(int) $c], $want['class']), $m->predictClass($at, 2));
            } else {
                StudiesTest::refused('ordinal', static fn () => $m->getCutpoints());
                StudiesTest::refused('ordinal', static fn () => $m->predictClass($at), \LogicException::class);
            }
            if ($name === 'censored') {
                $aft = $m->bartMachineAftSurvival($at, [0.5, 1, 2], keepDraws: true, numThreads: 2);
                $keys = array_filter(array_keys($want), static fn (string $k): bool => str_starts_with($k, 'aft.'));
                self::assertNotEmpty($keys);
                foreach ($keys as $key) {
                    NodesTest::same($want, $key, $aft->values(substr($key, 4)));
                }
            } elseif (!$m->isCensored) {
                StudiesTest::refused('censor', static fn () => $m->bartMachineAftSurvival($at, [1]));
            }
            if ($m->isHeteroskedastic) {
                $draws = $m->bartMachineGetSdPosterior($at, 2);
                self::assertSame([10, 100], [$draws->rows, $draws->columns]);
                NodesTest::same($want, 'sd_draws', StudiesTest::flat($draws));
                self::assertEqualsWithDelta($want['sd_mean'], $draws->rowMeans(), 1e-12); // R's sd_hat
            } else {
                StudiesTest::refused('This model was not built with heteroskedastic', static fn () => $m->bartMachineGetSdPosterior($at), \LogicException::class);
            }
            self::sameText("$name.$state", $m->summary());
            $trees = $m->trees();
            self::assertCount(3 - count($m->linearCovariates) - ($m->randomIntercepts === null ? 0 : 1), $trees->trainingColumns);
            self::assertGreaterThan(0, array_sum(array_map(array_sum(...), $trees->getVarCountsOverChain())));
        }
        foreach (array_map(null, $fitted->fitResults()['in_sample_mean'], $fitted->predict(self::everyRow())['mean']) as [$a, $b]) {
            if ($ofLog) { // that of the fit is on the scale of log(y), and the mean of y is above exp() of it
                self::assertGreaterThan(exp($a), $b);
            } else {
                self::assertEqualsWithDelta($a, $b, 1e-11);
            }
        }
        self::assertSame([], $loaded->fitResults()->names());
        self::assertStringContainsString('    extra', StudiesTest::printed(static fn () => $fitted->predict(self::extra(), verbose: true))[1][0]);
        self::assertSame(['', []], StudiesTest::printed(static fn () => $fitted->predict(self::extra())));
        [$said, $warned] = StudiesTest::printed(static fn () => $fitted->predict(self::everyRow(), verbose: true));
        self::assertSame('', $said);
        self::assertCount($name === 'of_log_mixed' ? 1 : 0, $warned);
        if ($warned !== []) {
            self::assertStringContainsString('The predictions of 2 of the 80 rows are posterior means that a few extreme draws rule', $warned[0]);
        }
    }

    public function testTheCrossValidationOfALogResponseIsRs(): void
    {
        $want = NodesTest::numbersOf(self::$folder . '/of_log_cv.txt');
        $time = self::numbers('time');
        $folds = array_map(static fn (int $i): int => $i % 3, array_keys($time));
        self::assertSame(ResponseTransform::None, self::$options->responseTransform);
        $options = self::$options->with(responseTransform: ResponseTransform::Log);
        foreach ([1, 3] as $threads) {
            $cv = Bart::kFoldCv(self::everyRow(), $time, $options, [], numThreads: $threads, foldsVec: $folds);
            NodesTest::same($want, 'cv.y_hat', StudiesTest::flat($cv->predictions));
            foreach (['L1_err' => $cv->l1Err, 'L2_err' => $cv->l2Err, 'rmse' => $cv->rmse, 'PseudoRsq' => $cv->pseudoRsq] as $name => $values) {
                NodesTest::same($want, "cv.$name", $values);
            }
        }
        $grid = new CvOptions(numTreesCvs: [5, 10], kCvs: [2, 3], nuQCvs: [[3, 0.9]], foldsVec: $folds);
        $tuned = Bart::bartMachineExtendedCV(self::everyRow(), $time, $options, $grid, 2);
        NodesTest::same($want, 'tuned.stats', array_merge(...array_map($tuned->cvStats->values(...), ['k', 'nu', 'q', 'num_trees', 'oos_error', 'alpha'])));
        self::assertInstanceOf(ExtendedModel::class, $tuned->model);
        self::assertTrue($tuned->model->isLogResponse);
        self::assertSame($folds, $tuned->folds);
        NodesTest::same($want, 'tuned.mean', $tuned->model->predict(self::table(range(0, 8)))->values('mean'));

        $cv = Bart::kFoldCv(self::everyRow(), $time, $options, [], numThreads: 2, lossFunction: 'log_density', foldsVec: $folds,
            extendedOptions: new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5));
        foreach (['y_hat' => StudiesTest::flat($cv->predictions), 'L1_err' => $cv->l1Err, 'L2_err' => $cv->l2Err, 'rmse' => $cv->rmse, 'PseudoRsq' => $cv->pseudoRsq,
            'log_density' => $cv->logDensity, 'pointwise_log_density' => StudiesTest::flat($cv->pointwiseLogDensity)] as $name => $values) {
            NodesTest::same($want, "cv_hetero.$name", $values);
        }
        $grid = new CvOptions(numTreesCvs: [5, 10], kCvs: [2, 3], nuQCvs: [[3, 0.9]], foldsVec: $folds, heteroskedasticCvs: [false, true]);
        $forest = new ExtendedOptions(numVarianceTrees: 5);
        $tuned = Bart::bartMachineExtendedCV(self::everyRow(), $time, $options, $grid, 2, extendedOptions: $forest);
        NodesTest::same($want, 'tuned_hetero.stats',
            array_merge(...array_map($tuned->cvStats->values(...), ['k', 'nu', 'q', 'num_trees', 'oos_error', 'alpha', 'heteroskedastic'])));
        self::assertTrue($tuned->model->isLogResponse);
        self::assertSame($tuned->cvStats['heteroskedastic'][0] === 1.0, $tuned->model->isHeteroskedastic);
        NodesTest::same($want, 'tuned_hetero.mean', $tuned->model->predict(self::table(range(0, 8)))->values('mean'));
        $same = Bart::bartMachineCV(self::everyRow(), $time, $options, $grid, 2, extendedOptions: $forest);
        self::assertSame($tuned->model->toBytes(), $same->model->toBytes());
    }

    public function testWhatALogResponseCannotDo(): void
    {
        $options = self::$options->with(responseTransform: ResponseTransform::Log);
        $time = self::numbers('time');
        $fit = static fn (Response|array $y, ExtendedOptions $e = new ExtendedOptions()) => static fn () => Bart::bartMachineExtended(self::everyRow(), $y, $options, $e);
        StudiesTest::refused('needs y > 0', $fit([0.0, ...array_slice($time, 1)]));
        StudiesTest::refused('for regression', $fit(Response::classes(self::$columns['event'])));
        StudiesTest::refused('does not support censored', $fit($time, new ExtendedOptions(censored: self::censored())));
        StudiesTest::refused('bart_machine_extended', static fn () => Bart::bartMachine(self::everyRow(), $time, $options));
        StudiesTest::refused('bart_machine_extended', static fn () => Bart::bartMachineCV(self::everyRow(), $time, $options));
        StudiesTest::refused('response_transform', static fn () => Bart::bartMachineExtendedCV(self::everyRow(), $time, self::$options));
        $whole = array_map(static fn (float $v): int => (int) ceil($v), $time);
        [$printed] = StudiesTest::printed(static fn () => Bart::bartMachineExtended(self::everyRow(), $whole, $options, new ExtendedOptions(), verbose: true));
        self::assertStringContainsString('Now building bartMachine for regression', $printed);
        self::assertStringNotContainsString('integer', $printed);
    }

    #[DataProvider('forests')]
    public function testTheCausalForestsAreRs(string $name): void
    {
        $want = NodesTest::numbersOf(self::$folder . "/$name.txt");
        $defaults = BcfModel::defaultOptions();
        self::assertSame([200, 500, 1000, 50], [$defaults->numTrees, $defaults->numBurnIn, $defaults->numSamples, (new BcfOptions())->numEffectTrees]);
        $options = $defaults->with(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $scores = $name === 'bcf' ? null : array_map(static fn (float $v): float => 0.3 + 0.4 * $v, self::numbers('x1'));
        $bcfOptions = new BcfOptions(numEffectTrees: 5, propensity: $scores);
        $z = self::numbers('treatment');
        $nine = self::table(range(0, 8));
        $file = Bart::bartMachineBcf(self::everyRow(), $z, self::$y, $options, $bcfOptions)->toBytes();
        if ($scores === null) { // R's file is too large to keep: its MD5 sum
            self::assertSame(StudiesTest::textsOf(self::$folder . '/messages.txt')['bcf.md5'][0], md5($file));
        } else {
            self::assertTrue(file_get_contents(self::$folder . "/$name.bart") === $file);
        }
        $fitted = Bart::bartMachineBcf(self::everyRow(), $z, self::$y, $options, $bcfOptions, 2);
        $loaded = Bart::fromBytes($file);
        self::assertInstanceOf(BcfModel::class, $loaded);
        foreach (['fit' => $fitted, 'loaded' => $loaded] as $state => $m) {
            self::assertTrue($m->toBytes() === $file);
            self::assertSame([ModelKind::Bcf, 100, 10, 5, $scores === null], [$m->kind, $m->numDraws, $m->numTrees, $m->numEffectTrees, $m->estimatedPropensity]);
            self::assertSame(['x1', 'x2', 'g'], array_map(static fn ($c): string => $c->name, $m->trainingColumns));
            self::assertSame(['a', 'b', 'c'], $m->trainingColumns[2]->levels);
            $got = $m->bcfEffects($nine, $scores === null ? null : array_slice($scores, 0, 9), 0.95, 2);
            foreach (['ate_draws', 'cate_mean', 'cate_draws', 'cate_lower', 'cate_upper', 'mu_0', 'mu_1'] as $key) {
                NodesTest::same($want, $key, $got->values($key));
            }
            NodesTest::same($want, 'ate_draws_training', $m->summaryValues()['ate_draws']);
            self::assertSame([(float) count($z), array_sum($z)], [$m->summaryValues()->scalar('num_units'), $m->summaryValues()->scalar('num_treated')]);
            self::sameText("$name.$state", $m->summary());
        }
        [$results, $fit] = [$fitted->summaryValues(), $fitted->fitResults()];
        foreach (array_keys($want) as $key) {
            if (str_starts_with($key, 'causal.')) {
                $bare = substr($key, 7);
                NodesTest::same($want, $key, (isset($results[$bare]) ? $results : $fit)->values($bare));
            }
        }
        NodesTest::same($want, 'propensity', $fit['propensity']);
        $effects = $fitted->tidy(); // R's estimates, column by column
        NodesTest::same($want, 'causal.estimates', array_merge(...array_map(static fn (string $c): array => array_column($effects, $c),
            ['estimate', 'stdError', 'confLow', 'confHigh'])));
        NodesTest::same($want, 'causal.num_averaged', array_map(floatval(...), array_column($effects, 'n')));
        $units = $fitted->augment($z);
        self::assertSame($fit['cate_mean'], $units['cate']);
        self::assertSame(array_map(static fn (float $t, float $a, float $b): float => $t === 1.0 ? $b : $a, $z, $fit['mu_0'], $fit['mu_1']), $units['fitted']);
        StudiesTest::refused('fitted in this script', static fn () => $loaded->tidy());
        StudiesTest::refused('training rows', static fn () => $loaded->augment($z));
        self::assertSame([], $loaded->fitResults()->names());
        if ($scores !== null) {
            StudiesTest::refused('propensity scores', static fn () => $fitted->bcfEffects($nine));
            StudiesTest::refused('1 propensity scores', static fn () => $fitted->bcfEffects($nine, [0.5]));
        }
        $half = $scores === null ? null : [0.5];
        self::assertStringContainsString('    extra', StudiesTest::printed(static fn () => $loaded->bcfEffects(self::extra(), $half, verbose: true))[1][0]);
        self::assertSame(['', []], StudiesTest::printed(static fn () => $loaded->bcfEffects(self::extra(), $half)));
    }

    public static function forests(): array
    {
        return [['bcf'], ['bcf_given']];
    }

    public function testFilesOfEveryKind(): void
    {
        [$mixed, $bcf] = [file_get_contents(self::$folder . '/mixed.bart'), file_get_contents(self::$folder . '/bcf_given.bart')];
        $path = tempnam(sys_get_temp_dir(), 'bart');
        Bart::bartMachineLoad(self::$folder . '/mixed.bart')->bartMachineSave($path);
        self::assertTrue(file_get_contents($path) === $mixed);
        Bart::bartMachineLoad(self::$folder . '/bcf_given.bart')->bartMachineSave($path);
        self::assertSame('bcf', Bart::bartMachineLoad($path)->kind->label());
        unlink($path);
        self::assertSame(['linear_part', 'random_intercepts', 'ordinal', 'heteroskedastic', 'bcf', 'censored'],
            array_map(static fn (int $code): string => ModelKind::of($code)->label(), range(30, 35)));
        $invalid = \InvalidArgumentException::class;
        StudiesTest::refused('', static fn () => ExtendedModel::fromBytes($bcf), $invalid);
        StudiesTest::refused('', static fn () => BcfModel::fromBytes($mixed), $invalid);
        StudiesTest::refused('', static fn () => WrapperModel::fromBytes($bcf), $invalid);
        StudiesTest::refused('', static fn () => Model::fromBytes($mixed), $invalid);
        StudiesTest::refused('', static fn () => ExtendedModel::fromBytes(substr($mixed, 0, -1)), $invalid);
        foreach ([ExtendedModel::fromBytes($mixed), BcfModel::fromBytes($bcf)] as $model) {
            $copy = unserialize(serialize($model));
            self::assertTrue($copy->toBytes() === $model->toBytes());
            StudiesTest::refused('cloned', static fn () => clone $model, \LogicException::class);
            $model->close();
            $model->close();
            StudiesTest::refused('closed', static fn () => $model->toBytes(), ClosedModelException::class);
        }
    }

    public function testRefusalsAndStopping(): void
    {
        $all = self::everyRow();
        $y = self::$y;
        $fit = static fn (ExtendedOptions $e) => Bart::bartMachineExtended($all, $y, self::$options, $e);
        StudiesTest::refused('none of the parts', static fn () => $fit(new ExtendedOptions()));
        StudiesTest::refused('x9', static fn () => $fit(new ExtendedOptions(linearCovariates: ['x9'])));
        StudiesTest::refused('numbers', static fn () => $fit(new ExtendedOptions(linearCovariates: ['g'])));
        StudiesTest::refused('twice', static fn () => $fit(new ExtendedOptions(linearCovariates: ['x1', 'x1'])));
        StudiesTest::refused('factor', static fn () => $fit(new ExtendedOptions(randomIntercepts: 'x1')));
        StudiesTest::refused('below y', static fn () => $fit(new ExtendedOptions(yUpper: array_map(static fn (float $v): float => $v - 1, $y))));
        StudiesTest::refused('at least one predictor', static fn () => $fit(new ExtendedOptions(linearCovariates: ['x1', 'x2'], randomIntercepts: 'g')));
        StudiesTest::refused('not both', static fn () => new ExtendedOptions(censored: self::censored(), yUpper: $y));
        StudiesTest::refused('ordinalLink', static fn () => new ExtendedOptions(ordinalLink: 'logit'));
        StudiesTest::refused('1 values', static fn () => $fit(new ExtendedOptions(yUpper: [1])));
        StudiesTest::refused('1 values', static fn () => $fit(new ExtendedOptions(censored: [true])));
        $two = array_map(static fn (int $i): string => $i % 2 === 0 ? 'a' : 'b', array_keys($y));
        StudiesTest::refused('every level', static fn () => Bart::bartMachineOrdinal($all, $two, ['a', 'b', 'c'], self::$options));
        StudiesTest::refused('not one of the labels', static fn () => Bart::bartMachineOrdinal($all, $two, ['a', 'c', 'd'], self::$options));
        StudiesTest::refused('needs a regression', static fn () => Bart::bartMachineOrdinal($all, $two, ['a', 'b', 'c'], self::$options,
            new ExtendedOptions(censored: self::censored())));
        $z = self::numbers('treatment');
        StudiesTest::refused('both values', static fn () => Bart::bartMachineBcf($all, array_fill(0, count($y), 1), $y));
        StudiesTest::refused('2 propensity scores', static fn () => Bart::bartMachineBcf($all, $z, $y, null, new BcfOptions(propensity: [0.5, 0.5])));
        StudiesTest::refused('interrupted', static fn () => Bart::bartMachineExtended($all, $y, self::$options, new ExtendedOptions(heteroskedastic: true),
            progress: static fn (): bool => false), InterruptedException::class);
        StudiesTest::refused('interrupted', static fn () => Bart::bartMachineBcf($all, $z, $y, progress: static fn (): bool => false), InterruptedException::class);
        self::assertSame(['', []], StudiesTest::printed(static fn () => self::fit('mixed', 2)));
        $stop = static fn (): bool => false; // a stopped fit prints first too
        $estimating = implode("\n", StudiesTest::textsOf(dirname(self::$folder) . '/checks/messages.txt')['bcf']) . "\n";
        self::assertSame(['', []], StudiesTest::printed(static fn () => StudiesTest::refused('interrupted',
            static fn () => Bart::bartMachineBcf($all, $z, $y, progress: $stop), InterruptedException::class)));
        self::assertSame([$estimating, []], StudiesTest::printed(static fn () => StudiesTest::refused('interrupted',
            static fn () => Bart::bartMachineBcf($all, $z, $y, progress: $stop, verbose: true), InterruptedException::class)));
        $given = new BcfOptions(propensity: array_fill(0, count($y), 0.5));
        self::assertSame(['', []], StudiesTest::printed(static fn () => StudiesTest::refused('interrupted',
            static fn () => Bart::bartMachineBcf($all, $z, $y, null, $given, progress: $stop, verbose: true), InterruptedException::class)));
        self::assertSame(['', []], StudiesTest::printed(static fn () => Bart::bartMachineCausal($all, $z, $y, self::$options, verbose: true)));
    }

    /** tidy() where flagged units are left out of the averages, against bindings/reference/checks/causal.txt */
    public function testTheTidyEffectsWithoutFlaggedUnitsAreRs(): void
    {
        $want = NodesTest::numbersOf(dirname(self::$folder) . '/checks/causal.txt');
        $scores = array_map(static fn (float $v): float => 0.3 + 0.4 * $v, self::numbers('x1'));
        $options = BcfModel::defaultOptions()->with(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $model = Bart::bartMachineBcf(self::everyRow(), self::numbers('treatment'), self::$y, $options,
            new BcfOptions(numEffectTrees: 5, propensity: $scores, overlapCut: 0.1, excludeFlagged: true), numThreads: 2);
        foreach (['forest' => 0.95, 'forest_80' => 0.8] as $name => $level) {
            $effects = $model->tidy($level);
            foreach (['estimate' => 'estimate', 'std.error' => 'stdError', 'conf.low' => 'confLow', 'conf.high' => 'confHigh', 'n' => 'n'] as $of => $property) {
                NodesTest::same($want, "$name.$of", array_map(floatval(...), array_column($effects, $property)));
            }
        }
    }

    public function testTheOtherSettingsReachTheEngine(): void
    {
        $small = BcfModel::defaultOptions()->with(numTrees: 5, numBurnIn: 20, numSamples: 40, numChains: 1, seed: 1);
        $fit = static fn (BcfOptions $b): BcfModel => Bart::bartMachineBcf(self::everyRow(), self::numbers('treatment'), self::$y, $small, $b);
        $plainModel = $fit(new BcfOptions(numEffectTrees: 4));
        $plain = $plainModel->summaryValues();
        $otherModel = $fit(new BcfOptions(numEffectTrees: 4, effectAlpha: 0.5, effectBeta: 2, effectK: 1, overlapRule: 'chisq', overlapCut: 0.5,
            excludeFlagged: true, confLevel: 0.5));
        $other = $otherModel->summaryValues();
        self::assertGreaterThan(0, $other->scalar('num_flagged')); // the ATE is then without them, and so are its draws
        foreach ([[$plainModel, 0.95], [$otherModel, 0.5]] as [$model, $level]) {
            $effects = $model->tidy($level);
            NodesTest::same(['estimates' => $model->summaryValues()->values('estimates')], 'estimates', array_merge(...array_map(static fn (string $c): array => array_column($effects, $c),
                ['estimate', 'stdError', 'confLow', 'confHigh'])));
        }
        self::assertNotSame($plain['ate_draws'], $other['ate_draws']);
        $half = $fit(new BcfOptions(numEffectTrees: 4, confLevel: 0.5))->summaryValues();
        self::assertSame($plain['ate_draws'], $half['ate_draws']);
        [$a, $b] = [$plain['estimates'], $half['estimates']];
        self::assertLessThan($a->get(0, 3) - $a->get(0, 2), $b->get(0, 3) - $b->get(0, 2)); // the 50% interval of the ATE is shorter
    }
}
