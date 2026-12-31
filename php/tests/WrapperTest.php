<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Results;
use Kapelner\BartMachine\WrapperModel;
use Kapelner\BartMachine\WrapperOptions;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** The models built on the fits against bindings/reference/wrappers: the same bytes and every number, exactly (assertSame on floats is ===). */
final class WrapperTest extends TestCase
{
    private static string $dir;
    /** @var array<string, list<string>> */
    private static array $data;
    /** @var list<string> */
    private static array $levels;
    private static Options $options;
    private static int $numTimePoints;
    /** @var list<list<float>> */
    private static array $histories;

    public static function setUpBeforeClass(): void
    {
        self::$dir = dirname(__DIR__, 2) . '/bindings/reference/wrappers';
        self::$data = self::csv('data.csv');
        $levels = array_values(array_unique(self::$data['g']));
        sort($levels, SORT_STRING);
        self::$levels = $levels;
        $settings = [];
        foreach (file(self::$dir . '/options.txt', FILE_IGNORE_NEW_LINES) as $line) {
            [$key, $value] = explode('=', explode(' ', $line)[0]);
            match ($key) {
                'num_trees' => $settings['numTrees'] = (int) $value,
                'num_burn_in' => $settings['numBurnIn'] = (int) $value,
                'num_samples' => $settings['numSamples'] = (int) $value,
                'num_chains' => $settings['numChains'] = (int) $value,
                'seed' => $settings['seed'] = (int) $value,
                'sparse' => $settings['sparse'] = $value !== '0',
                'sample_k' => $settings['sampleK'] = (int) $value < 0 ? null : $value !== '0',
                'num_time_points' => self::$numTimePoints = (int) $value,
            };
        }
        self::$options = new Options(...$settings);
        $histories = array_fill(0, self::rows(), []);
        $events = self::csv('event_times.csv');
        foreach ($events['subject'] as $k => $subject) {
            $histories[(int) $subject - 1][] = (float) $events['time'][$k];
        }
        self::$histories = $histories;
    }

    /** @return array<string, list<string>> */
    private static function csv(string $file): array
    {
        $lines = file(self::$dir . "/$file", FILE_IGNORE_NEW_LINES);
        $names = explode(',', array_shift($lines));
        $out = array_fill_keys($names, []);
        foreach ($lines as $line) {
            foreach (explode(',', $line) as $j => $field) {
                $out[$names[$j]][] = $field;
            }
        }
        return $out;
    }

    private static function rows(): int
    {
        return count(self::$data['x1']);
    }

    /** @return list<float> */
    private static function numbers(string $name, int $from, int $to): array
    {
        return array_map(floatval(...), array_slice(self::$data[$name], $from, $to - $from));
    }

    /** @return list<int> */
    private static function codes(string $name): array
    {
        return array_map(intval(...), self::$data[$name]);
    }

    private static function table(int $from, int $to): DataTable
    {
        return DataTable::builder()->numbers('x1', self::numbers('x1', $from, $to))->numbers('x2', self::numbers('x2', $from, $to))
            ->factor('g', array_slice(self::$data['g'], $from, $to - $from), self::$levels)->build();
    }

    private static function parse(string $v): float
    {
        return match ($v) {
            'inf' => INF,
            '-inf' => -INF,
            'nan' => NAN,
            default => (float) $v,
        };
    }

    private static function optionsOf(string $kind): WrapperOptions
    {
        return in_array($kind, ['survival', 'competing_risks'], true) ? new WrapperOptions(numTimePoints: self::$numTimePoints) : new WrapperOptions();
    }

    private static function fit(string $kind, Options $options, WrapperOptions $w, int $numThreads, ?callable $progress = null): WrapperModel
    {
        $n = self::rows();
        $x = self::table(0, $n);
        return match ($kind) {
            'causal' => Bart::bartMachineCausal($x, self::numbers('treatment', 0, $n), self::numbers('y', 0, $n), $options, $w, $numThreads, $progress),
            'survival' => Bart::bartMachineSurvival($x, self::numbers('time', 0, $n), self::codes('event'), $options, $w, $numThreads, $progress),
            'competing_risks' => Bart::bartMachineCompetingRisks($x, self::numbers('time', 0, $n), self::codes('cause'), $options, $w, $numThreads,
                $progress),
            'recurrent' => Bart::bartMachineRecurrent($x, self::$histories, self::numbers('end_time', 0, $n), $options, $w, $numThreads, $progress),
            'hurdle' => Bart::bartMachineHurdle($x, self::numbers('y_hurdle', 0, $n), $options, $w, $numThreads, $progress),
        };
    }

    /** @return array<string, Results> */
    private static function predict(WrapperModel $model, int $numThreads): array
    {
        $first = self::table(0, 10);
        return match ($model->kind) {
            ModelKind::Causal => ['effects' => $model->predictCausal($first, null, 0.95, $numThreads)],
            ModelKind::Survival, ModelKind::CompetingRisks => [
                'curves' => $model->predictSurvival($first, null, 0.95, $numThreads),
                'hazard_ratio' => $model->bartMachineHazardRatio($first, self::table(10, 20), 1, 0.95, $numThreads),
            ],
            ModelKind::Recurrent => ['recurrent' => $model->predictRecurrent($first, array_slice(self::$histories, 0, 10), self::numbers('end_time', 0, 10),
                0.95, $numThreads)],
            ModelKind::Hurdle => ['hurdle' => $model->predictHurdle($first, 0.95, null, false, $numThreads)],
        };
    }

    private static function checkPredictions(string $kind, WrapperModel $model, int $numThreads): void
    {
        $expected = [];
        foreach (file(self::$dir . "/{$kind}_predictions.txt", FILE_IGNORE_NEW_LINES) as $line) {
            $fields = explode(' ', $line);
            $label = array_shift($fields);
            $expected[$label] = array_map(self::parse(...), $fields);
            if (str_ends_with($label, '.record_time')) {
                // the reference files hold record_time as the C interface gives it, from 1; the package gives it from 0
                $expected[$label] = array_map(static fn (float $v): float => $v - 1, $expected[$label]);
            }
        }
        $seen = [];
        foreach (self::predict($model, $numThreads) as $label => $results) {
            foreach ($results->names() as $name) {
                self::assertArrayHasKey("$label.$name", $expected);
                self::assertSame($expected["$label.$name"], $results->values($name), "$label.$name");
                $seen[] = "$label.$name";
            }
        }
        self::assertSame(array_keys($expected), $seen);
    }

    public function testSparseIsOffByDefaultForCausalEffectsOnly(): void
    {
        self::assertNull((new Options())->sparse);
        $o = self::$options;
        $bytes = static fn (string $kind, ?bool $sparse): string => self::fit($kind, new Options(numTrees: $o->numTrees, numBurnIn: $o->numBurnIn,
            numSamples: $o->numSamples, numChains: $o->numChains, seed: $o->seed, sparse: $sparse), self::optionsOf($kind), 1)->toBytes();
        foreach (['causal' => false, 'hurdle' => true] as $kind => $byDefault) {
            self::assertSame(file_get_contents(self::$dir . "/$kind.bart"), $bytes($kind, true));
            self::assertSame($bytes($kind, $byDefault), $bytes($kind, null));
            self::assertNotSame($bytes($kind, !$byDefault), $bytes($kind, null));
        }
    }

    public function testTheSparsePriorForTheCovariatesOnly(): void
    {
        self::assertFalse((new WrapperOptions())->sparseCovariatesOnly);
        $only = new WrapperOptions(sparseCovariatesOnly: true);
        $file = self::$dir . '/causal_sparse_covariates_only.bart';
        $expected = file_get_contents($file);
        foreach ([1, 4] as $threads) {
            self::assertTrue($expected === self::fit('causal', self::$options, $only, $threads)->toBytes());
        }
        self::checkPredictions('causal_sparse_covariates_only', Bart::bartMachineLoad($file), 1);
        $o = self::$options;
        $with = static fn (?bool $sparse): Options => new Options(numTrees: $o->numTrees, numBurnIn: $o->numBurnIn, numSamples: $o->numSamples,
            numChains: $o->numChains, seed: $o->seed, sparse: $sparse);
        self::assertTrue($expected === self::fit('causal', $with(null), $only, 1)->toBytes()); // sparse need not be given
        $message = static function (callable $f): string {
            try {
                $f();
            } catch (\InvalidArgumentException $e) {
                return $e->getMessage();
            }
            return 'no error';
        };
        self::assertStringContainsString('cannot be combined with sparse = FALSE', $message(static fn () => self::fit('causal', $with(false), $only, 1)));
        self::assertStringContainsString('of the covariates only', $message(static fn () => self::fit('causal',
            self::$options->with(covPriorVec: [1.0, 1.0, 1.0]), new WrapperOptions(addedWeights: [1.0, 1.0], sparseCovariatesOnly: true), 1)));
    }

    public static function fits(): array
    {
        $out = [];
        foreach (['causal', 'survival', 'competing_risks', 'recurrent', 'hurdle'] as $kind) {
            $out["$kind 1"] = [$kind, 1];
            $out["$kind 4"] = [$kind, 4];
        }
        return $out;
    }

    #[DataProvider('fits')]
    public function testAFitIsTheReference(string $kind, int $numThreads): void
    {
        $calls = 0;
        $model = self::fit($kind, self::$options, self::optionsOf($kind), $numThreads, function (float $share) use (&$calls): bool {
            $calls++;
            return true;
        });
        self::assertGreaterThan(0, $calls);
        self::assertSame($kind, $model->kind->label());
        $expected = file_get_contents(self::$dir . "/$kind.bart");
        self::assertTrue($expected === $model->toBytes());
        $file = sys_get_temp_dir() . '/modèle-' . bin2hex(random_bytes(6)) . '.bart';
        try {
            $model->bartMachineSave($file);
            self::assertTrue($expected === file_get_contents($file));
        } finally {
            @unlink($file);
        }
        self::assertStringEqualsFile(self::$dir . "/summary_{$kind}_fit.txt", $model->summary());
        $fitted = $model->fitResults();
        self::assertSame($kind === 'hurdle', count($fitted) === 0);
        if ($kind === 'causal') {
            self::assertSame([self::rows(), 100], $fitted->dims('cate_draws'));
            self::assertInstanceOf(Matrix::class, $fitted['cate_draws']);
            self::assertSame(self::rows(), $fitted->matrix('cate_draws')->rows);
        } elseif ($kind !== 'hurdle') {
            self::assertTrue(isset($fitted['record_subject']));
            self::assertSame(0.0, $fitted->values('record_time')[0]); // the first record of the first subject is at times[0]
        }
    }

    public static function kinds(): array
    {
        return ['causal' => ['causal'], 'survival' => ['survival'], 'competing_risks' => ['competing_risks'], 'recurrent' => ['recurrent'],
            'hurdle' => ['hurdle']];
    }

    #[DataProvider('kinds')]
    public function testTheFileOfTheReferenceGivesEveryNumber(string $kind): void
    {
        $file = self::$dir . "/$kind.bart";
        self::assertSame($kind, Bart::kindOf(file_get_contents($file))->label());
        $model = Bart::bartMachineLoad($file);
        self::assertInstanceOf(WrapperModel::class, $model);
        self::checkPredictions($kind, $model, 1);
        self::checkPredictions($kind, $model, 4);
        self::assertTrue(file_get_contents($file) === $model->toBytes());
        self::assertCount(0, $model->fitResults());
        self::assertStringEqualsFile(self::$dir . "/summary_{$kind}_loaded.txt", $model->summary());
        self::assertSame(0.95, $model->summaryValues()->scalar('conf_level'));
        self::assertSame(0.95, $model->confLevel);
        self::assertSame(['x1', 'x2', 'g'], array_map(static fn ($c) => $c->name, $model->trainingColumns));
        self::assertSame(self::$levels, $model->trainingColumns[2]->levels);
        self::assertSame(['x1', 'x2', 'g_a', 'g_b', 'g_c'], $model->featureNames);
        self::assertSame(100, $model->numDraws);
        self::assertFalse($model->useMissingData);
        self::assertSame(10, $model->numTrees[$model->roles()[0]]);
        self::assertNull($model->eventLevel);
        if ($kind === 'survival' || $kind === 'competing_risks') {
            self::assertSame($model->predictSurvival(self::table(0, 10), null, 0.95)->values('rmst_mean'),
                $model->predictSurvival(self::table(0, 10))->values('rmst_mean'));
        }
        $copy = unserialize(serialize($model));
        self::assertTrue($copy->toBytes() === $model->toBytes());
    }

    public function testTheSummaryOfACausalModel(): void
    {
        $model = Bart::bartMachineLoad(self::$dir . '/causal.bart');
        $summary = $model->summaryValues();
        self::assertSame(['outcome', 'propensity'], $model->roles());
        $estimates = $summary['estimates'];
        self::assertInstanceOf(Matrix::class, $estimates);
        self::assertSame([3, 4], [$estimates->rows, $estimates->columns]);
        self::assertCount(100, $summary['ate_draws']);
        self::assertSame($summary->names(), array_keys(iterator_to_array($summary)));
        $this->expectException(\OutOfBoundsException::class);
        $summary->values('nothing');
    }

    /** @param callable(): mixed $call */
    private static function refused(string $class, callable $call): void
    {
        try {
            $call();
        } catch (\Throwable $e) {
            self::assertInstanceOf($class, $e, $e->getMessage());
            return;
        }
        self::fail("no $class");
    }

    public function testRefusals(): void
    {
        $n = self::rows();
        $causal = Bart::bartMachineLoad(self::$dir . '/causal.bart');
        self::refused(\InvalidArgumentException::class, fn () => $causal->predictHurdle(self::table(0, 10), 0.95));
        self::refused(\InvalidArgumentException::class, fn () => $causal->predictSurvival(self::table(0, 10)));
        $without = DataTable::builder()->numbers('x1', self::numbers('x1', 0, 10))->numbers('x2', self::numbers('x2', 0, 10))->build();
        self::refused(\InvalidArgumentException::class, fn () => $causal->predictCausal($without));
        $summary = $causal->summaryValues();
        self::refused(\LogicException::class, function () use ($summary): void {
            $summary['x'] = [1.0];
        });
        $causal->close();
        self::refused(ClosedModelException::class, fn () => $causal->summaryValues());
        self::refused(ClosedModelException::class, fn () => $causal->summary());
        $causal->close();
        $survival = Bart::bartMachineLoad(self::$dir . '/survival.bart');
        self::refused(\InvalidArgumentException::class, fn () => $survival->bartMachineHazardRatio(self::table(0, 10), self::table(10, 20), 3));
        $regression = file_get_contents(dirname(self::$dir) . '/regression/model.bart');
        self::refused(\InvalidArgumentException::class, fn () => WrapperModel::fromBytes($regression));
        self::refused(\InvalidArgumentException::class, fn () => Model::fromBytes(file_get_contents(self::$dir . '/hurdle.bart')));
        self::assertInstanceOf(Model::class, Bart::fromBytes($regression));
        $hurdle = file_get_contents(self::$dir . '/hurdle.bart');
        self::refused(\InvalidArgumentException::class, fn () => WrapperModel::fromBytes(substr($hurdle, 0, -1)));
        // a missing value without useMissingData
        $x1 = self::numbers('x1', 0, $n);
        $x1[3] = NAN;
        $missing = DataTable::builder()->numbers('x1', $x1)->numbers('x2', self::numbers('x2', 0, $n))->factor('g', self::$data['g'], self::$levels)->build();
        self::refused(\InvalidArgumentException::class, fn () => Bart::bartMachineHurdle($missing, self::numbers('y_hurdle', 0, $n), self::$options));
        // bad options
        self::refused(\InvalidArgumentException::class, fn () => self::fit('survival', self::$options, new WrapperOptions(numTimePoints: 1), 1));
        self::refused(\InvalidArgumentException::class, fn () => self::fit('causal', self::$options, new WrapperOptions(confLevel: 2.0), 1));
        self::refused(\InvalidArgumentException::class, fn () => self::fit('causal', self::$options, new WrapperOptions(propensity: 7), 1));
        self::refused(\InvalidArgumentException::class, fn () => new WrapperOptions(overlapRule: 'max'));
        self::refused(\InvalidArgumentException::class, fn () => self::fit('hurdle', self::$options->with(numTrees: 0), new WrapperOptions(), 1));
        // event codes, as R checks them
        self::refused(\InvalidArgumentException::class, fn () => Bart::bartMachineSurvival(self::table(0, $n), self::numbers('time', 0, $n),
            self::codes('cause'), self::$options));
        self::refused(\InvalidArgumentException::class, fn () => Bart::bartMachineCompetingRisks(self::table(0, $n), self::numbers('time', 0, $n),
            self::codes('event'), self::$options));
        self::refused(\InvalidArgumentException::class, fn () => Bart::bartMachineHurdle(self::table(0, $n), self::numbers('y_hurdle', 0, 10),
            self::$options));
    }

    public function testAProgressFunctionStopsAFit(): void
    {
        $this->expectException(InterruptedException::class);
        self::fit('hurdle', self::$options, new WrapperOptions(), 1, static fn (float $share): bool => false);
    }

    public function testTheOptionsReachTheEngine(): void
    {
        $reference = self::fit('causal', self::$options, new WrapperOptions(), 1)->toBytes();
        $n = self::rows();
        $scores = array_fill(0, $n, 0.5);
        foreach ([new WrapperOptions(propensity: WrapperOptions::PROPENSITY_NONE), new WrapperOptions(propensityScores: $scores),
            new WrapperOptions(overlapRule: 'chisq', overlapCut: 0.1, excludeFlagged: true), new WrapperOptions(confLevel: 0.9)] as $w) {
            self::assertFalse($reference === self::fit('causal', self::$options, $w, 1)->toBytes());
        }
        $weighted = self::$options->with(covPriorVec: [1.0, 1.0, 1.0]);
        self::assertFalse(self::fit('causal', $weighted, new WrapperOptions(), 1)->toBytes()
            === self::fit('causal', $weighted, new WrapperOptions(addedWeights: [5.0, 1.0]), 1)->toBytes());
        $given = self::fit('causal', self::$options, new WrapperOptions(propensityScores: $scores), 1);
        self::assertSame(['outcome'], $given->roles());
        self::assertCount(10, $given->predictCausal(self::table(0, 10), array_slice($scores, 0, 10))['cate_mean']);
        $constrained = self::fit('causal', self::$options->with(interactionConstraints: [['x1', 'treatment'], ['x2', 'g']]), new WrapperOptions(), 1);
        self::assertFalse($reference === $constrained->toBytes());
        $binary = array_map(static fn (float $v): float => $v > 1 ? 1.0 : 0.0, self::numbers('y', 0, $n));
        $model = Bart::bartMachineCausal(self::table(0, $n), self::numbers('treatment', 0, $n), $binary, self::$options,
            new WrapperOptions(binary: true, eventLevel: 'high'));
        self::assertSame('high', $model->eventLevel);
        $plain = self::fit('hurdle', self::$options, new WrapperOptions(), 1);
        $model = self::fit('hurdle', self::$options, new WrapperOptions(logTransform: false), 1);
        self::assertFalse($plain->toBytes() === $model->toBytes());
        $draws = $model->predictHurdle(self::table(0, 10), 0.9, 3, true, 1);
        self::assertSame([10, 100], $draws->dims('predictive_draws'));
        self::assertSame($draws->values('predictive_draws'), $model->predictHurdle(self::table(0, 10), 0.9, 3, true, 4)->values('predictive_draws'));
        self::assertCount(5, self::fit('survival', self::$options, new WrapperOptions(numTimePoints: 5), 1)->summaryValues()['times']);
        self::assertSame(10, (new WrapperOptions(numTimePoints: 7))->with(numTimePoints: 10)->numTimePoints);
    }
}
