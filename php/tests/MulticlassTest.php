<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\MulticlassModel;
use Kapelner\BartMachine\MulticlassOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** Multiclass models against bindings/reference/multiclass: the same bytes and every number, exactly. */
final class MulticlassTest extends TestCase
{
    private static string $dir;
    /** @var array<string, list<string>> */
    private static array $data;
    private static Options $options;
    /** @var list<string> */
    private static array $levels;

    public static function setUpBeforeClass(): void
    {
        self::$dir = dirname(__DIR__, 2) . '/bindings/reference/multiclass';
        $lines = file(self::$dir . '/data.csv', FILE_IGNORE_NEW_LINES);
        $names = explode(',', array_shift($lines));
        self::$data = array_fill_keys($names, []);
        foreach ($lines as $line) {
            foreach (explode(',', $line) as $j => $field) {
                self::$data[$names[$j]][] = $field;
            }
        }
        $levels = array_values(array_unique(self::$data['g']));
        sort($levels, SORT_STRING);
        self::$levels = $levels;
        $settings = [];
        foreach (file(self::$dir . '/options.txt', FILE_IGNORE_NEW_LINES) as $line) {
            if (!str_contains($line, '=')) {
                continue; // the notes on the classes, which the tests below set
            }
            [$key, $value] = explode('=', $line);
            match ($key) {
                'num_trees' => $settings['numTrees'] = (int) $value,
                'num_burn_in' => $settings['numBurnIn'] = (int) $value,
                'num_samples' => $settings['numSamples'] = (int) $value,
                'num_chains' => $settings['numChains'] = (int) $value,
                'seed' => $settings['seed'] = (int) $value,
                'sparse' => $settings['sparse'] = $value !== '0',
                'sample_k' => $settings['sampleK'] = (int) $value < 0 ? null : $value !== '0',
            };
        }
        self::$options = new Options(...$settings);
    }

    private static function table(int $from, int $to): DataTable
    {
        $numbers = static fn (string $name): array => array_map(floatval(...), array_slice(self::$data[$name], $from, $to - $from));
        return DataTable::builder()->numbers('x1', $numbers('x1'))->numbers('x2', $numbers('x2'))
            ->factor('g', array_slice(self::$data['g'], $from, $to - $from), self::$levels)->build();
    }

    private static function multiclassOptions(string $method): MulticlassOptions
    {
        return match ($method) {
            'sequential' => new MulticlassOptions(method: 'sequential', classOrder: ['lo', 'mid', 'hi']),
            'probit' => new MulticlassOptions(method: 'probit', referenceClass: 'lo'),
            default => new MulticlassOptions(method: $method),
        };
    }

    /** @return array<string, list<float>> */
    private static function expected(string $method): array
    {
        $out = [];
        foreach (file(self::$dir . "/{$method}_predictions.txt", FILE_IGNORE_NEW_LINES) as $line) {
            $fields = explode(' ', $line);
            $out[array_shift($fields)] = array_map(floatval(...), $fields);
        }
        return $out;
    }

    public static function fits(): array
    {
        $out = [];
        foreach (['sequential', 'probit_independent', 'probit'] as $method) {
            $out["$method 1"] = [$method, 1];
            $out["$method 4"] = [$method, 4];
        }
        return $out;
    }

    #[DataProvider('fits')]
    public function testAFitIsTheReference(string $method, int $numThreads): void
    {
        $calls = 0;
        $model = MulticlassModel::fit(self::table(0, count(self::$data['y'])), self::$data['y'], self::$options, self::multiclassOptions($method),
            $numThreads, function () use (&$calls): bool {
                $calls++;
                return true;
            });
        self::assertGreaterThan(0, $calls);
        self::assertTrue(file_get_contents(self::$dir . "/$method.bart") === $model->toBytes());
        $expected = self::expected($method);
        self::assertSame(ReferenceTest::masked((string) file_get_contents(self::$dir . "/summary_{$method}_fit.txt")),
            ReferenceTest::masked($model->summary()));
        $fit = $model->fitResults();
        foreach (['p_hat_train', 'counts', 'misclassified', 'brier', 'log_loss'] as $name) {
            self::assertSame($expected["fit.$name"], $fit->values($name), $name);
        }
        // the errors of the in-sample probabilities, computed again
        $errors = MulticlassModel::errors(self::$data['y'], $fit['p_hat_train'], $model->classLabels);
        self::assertSame($expected['fit.brier'], $errors->values('brier'));
        self::assertSame($expected['fit.counts'], $errors->values('counts'));
    }

    public static function methods(): array
    {
        return ['sequential' => ['sequential'], 'probit_independent' => ['probit_independent'], 'probit' => ['probit']];
    }

    #[DataProvider('methods')]
    public function testTheFileOfTheReferenceGivesEveryNumber(string $method): void
    {
        $file = self::$dir . "/$method.bart";
        self::assertSame("multiclass_$method", Bart::kindOf(file_get_contents($file))->label());
        $model = Bart::load($file);
        self::assertInstanceOf(MulticlassModel::class, $model);
        self::assertSame($method, $model->method);
        self::assertSame(['hi', 'lo', 'mid'], $model->classLabels);
        $expected = self::expected($method);
        $first = self::table(0, 10);
        foreach ([1, 4] as $threads) {
            $mean = $model->probabilities($first, $threads);
            self::assertSame([10, 3], [$mean->rows, $mean->columns]);
            self::assertSame($expected['probabilities.mean'], array_merge($mean->column(0), $mean->column(1), $mean->column(2)));
            $draws = [];
            foreach ($model->probabilityDraws($first, $threads) as $matrix) {
                for ($s = 0; $s < $matrix->columns; $s++) {
                    array_push($draws, ...$matrix->column($s));
                }
            }
            self::assertSame($expected['probabilities.draws'], $draws);
            $intervals = [];
            foreach ($model->credibleIntervals($first, 0.95, $threads) as $i) {
                array_push($intervals, ...$i->lower, ...$i->upper);
            }
            self::assertSame($expected['credible_intervals'], $intervals);
        }
        self::assertCount(0, $model->fitResults());
        self::assertStringEqualsFile(self::$dir . "/summary_{$method}_loaded.txt", $model->summary());
        self::assertSame(100, $model->numDraws);
        self::assertSame(10, $model->numTrees);
        self::assertSame(['x1', 'x2', 'g'], array_map(static fn ($c) => $c->name, $model->trainingColumns));
        if ($method === 'sequential') {
            self::assertSame(['lo', 'mid', 'hi'], $model->classOrder);
        }
        if ($method === 'probit') {
            self::assertSame('lo', $model->referenceClass);
            $covariances = $model->covariances();
            self::assertCount(100, $covariances);
            self::assertSame([2, 2], [$covariances[0]->rows, $covariances[0]->columns]);
        } else {
            self::assertNull($model->referenceClass);
        }
        self::assertCount(10, $model->classify($first));
        self::assertTrue(unserialize(serialize($model))->toBytes() === $model->toBytes());
    }

    public function testPlainFitsOfMoreClassesAreMulticlass(): void
    {
        $n = count(self::$data['y']);
        $model = Bart::fit(self::table(0, $n), Response::classes(self::$data['y']), self::$options);
        self::assertInstanceOf(MulticlassModel::class, $model);
        self::assertSame('probit_independent', (new MulticlassOptions())->method);
        self::assertTrue(file_get_contents(self::$dir . '/probit_independent.bart') === $model->toBytes());
        self::assertInstanceOf(Model::class, Bart::fit(self::table(0, $n), array_map(floatval(...), self::$data['x1']), self::$options));
        try {
            Model::fit(self::table(0, $n), Response::classes(self::$data['y']), self::$options);
            self::fail('a plain model of three classes');
        } catch (\InvalidArgumentException $e) {
            self::assertStringContainsString('MulticlassModel', $e->getMessage());
        }
    }

    public function testRefusals(): void
    {
        $n = count(self::$data['y']);
        $refused = function (callable $call): void {
            try {
                $call();
                self::fail('not refused');
            } catch (\InvalidArgumentException) {
                self::assertTrue(true);
            }
        };
        $refused(fn () => MulticlassModel::fit(self::table(0, $n), array_slice(self::$data['y'], 0, 10), self::$options));
        $refused(fn () => MulticlassModel::fit(self::table(0, $n), array_map(static fn ($v) => $v === 'hi' ? 'a' : 'b', self::$data['y']), self::$options));
        $refused(fn () => MulticlassModel::fit(self::table(0, $n), self::$data['y'], self::$options, new MulticlassOptions(referenceClass: 'none')));
        $refused(fn () => new MulticlassOptions(method: 'logit'));
        $refused(fn () => MulticlassModel::fit(self::table(0, $n), self::$data['y'], self::$options->with(numTrees: 0)));
        $refused(fn () => MulticlassModel::fromBytes(file_get_contents(dirname(self::$dir) . '/regression/model.bart')));
        $refused(fn () => Model::fromBytes(file_get_contents(self::$dir . '/probit.bart')));
        $refused(fn () => MulticlassModel::load(self::$dir . '/sequential.bart')->covariances());
        $refused(fn () => Response::classes(self::$data['y'], 'hi'));
        $model = MulticlassModel::load(self::$dir . '/sequential.bart');
        $model->close();
        $this->expectException(ClosedModelException::class);
        $model->probabilities(self::table(0, 10));
    }
}
