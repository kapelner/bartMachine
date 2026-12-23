<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\CountType;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\MulticlassModel;
use Kapelner\BartMachine\MulticlassOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\PermutationTest;
use Kapelner\BartMachine\Plots;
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

    /** The three classes, by method */
    public static function fitted(string $method): MulticlassModel
    {
        return Bart::bartMachineMulticlass(self::table(0, count(self::$data['y'])), Response::classes(self::$data['y']), self::$options, self::multiclassOptions($method), 2);
    }

    /** @return array{DataTable, list<string>} */
    public static function everyRow(): array
    {
        return [self::table(0, count(self::$data['y'])), self::$data['y']];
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
            'sequential' => new MulticlassOptions(multiclassMethod: 'sequential', classOrder: ['lo', 'mid', 'hi']),
            'probit' => new MulticlassOptions(multiclassMethod: 'probit', referenceClass: 'lo'),
            default => new MulticlassOptions(multiclassMethod: $method),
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
        $model = Bart::bartMachineMulticlass(self::table(0, count(self::$data['y'])), self::$data['y'], self::$options, self::multiclassOptions($method),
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
        $model = Bart::bartMachineLoad($file);
        self::assertInstanceOf(MulticlassModel::class, $model);
        self::assertSame($method, $model->method);
        self::assertSame(['hi', 'lo', 'mid'], $model->classLabels);
        $expected = self::expected($method);
        $first = self::table(0, 10);
        foreach ([1, 4] as $threads) {
            $mean = $model->predict($first, $threads);
            self::assertSame([10, 3], [$mean->rows, $mean->columns]);
            self::assertSame($expected['probabilities.mean'], array_merge($mean->column(0), $mean->column(1), $mean->column(2)));
            $draws = [];
            foreach ($model->bartMachineGetPosterior($first, $threads) as $matrix) {
                for ($s = 0; $s < $matrix->columns; $s++) {
                    array_push($draws, ...$matrix->column($s));
                }
            }
            self::assertSame($expected['probabilities.draws'], $draws);
            $intervals = [];
            foreach ($model->calcCredibleIntervals($first, 0.95, $threads) as $i) {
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
        self::assertCount(10, $model->predictClass($first));
        self::assertTrue(unserialize(serialize($model))->toBytes() === $model->toBytes());
    }

    /** pd_plot(), investigate_var_importance() and cov_importance_test() of a multiclass model, against bindings/reference/checks/multiclass.txt */
    public function testTheStudiesAreRs(): void
    {
        $want = NodesTest::numbersOf(dirname(self::$dir) . '/checks/multiclass.txt');
        $data = self::table(0, count(self::$data['y']));
        $y = self::$data['y'];
        foreach (['sequential' => ['lo vs later', 'mid vs later'], 'probit_independent' => ['hi', 'lo', 'mid'], 'probit' => ['hi', 'mid']] as $method => $forests) {
            $values = $want["pd_$method.values"];
            $model = self::fitted($method);
            foreach ([1 => $model, 3 => MulticlassModel::fromBytes($model->toBytes())] as $threads => $m) {
                $pd = $m->pdPlot($data, 'x1', $values, 0.9, numThreads: $threads);
                PlotsTest::check($pd->figure, 'mid');
                self::assertSame($values, $pd->values);
                $averages = $pd->averages;
                self::assertSame(['hi', 'lo', 'mid'], array_keys($averages));
                NodesTest::same($want, "pd_$method.draws", array_values(unpack('d*', implode('', array_map(static fn (Matrix $a): string => $a->bytes(), $averages)))));
                foreach (["importance_$method" => CountType::Splits, "importance_trees_$method" => CountType::Trees] as $name => $type) {
                    $importance = $m->investigateVarImportance($type);
                    $order = array_map(intval(...), $want["$name.term"]);
                    self::assertCount(count($importance->featureNames), $order);
                    NodesTest::same($want, "$name.mean", array_map(static fn (int $j): float => $importance->mean[$j], $order));
                    NodesTest::same($want, "$name.by_forest", array_merge(...array_map($importance->byForest->column(...), $order)));
                    self::assertSame($forests, $importance->forests);
                    PlotsTest::check(Plots::variableImportance($importance, 2), $importance->featureNames[$order[0]]);
                }
            }
            self::assertNull($model->pdPlot($data, 'x1', $values, plot: false)->figure);
            $tested = $model->bartPredictForTestData($data, $y, 2);
            self::assertSame($model->predictClass($data), $tested->yHat);
            self::assertSame($model->predict($data)->bytes(), $tested->pHat->bytes());
            $inSample = $model->fitResults(); // the same rows
            foreach (['counts', 'misclassified', 'brier', 'log_loss'] as $error) {
                self::assertEqualsWithDelta($inSample->values($error), $tested->errors->values($error), 1e-12, $error);
            }
            StudiesTest::refused('newY has 1 values', static fn () => $model->bartPredictForTestData($data, ['hi']));
            StudiesTest::refused('new_y has levels the model was not trained on: x', static fn () => $model->bartPredictForTestData($data, array_fill(0, count($y), 'x')));
            StudiesTest::refused('no feature', static fn () => $model->pdPlot($data, 'x9', $values));
            StudiesTest::refused('a row of averages', static fn () => Plots::multiclassPartialDependence([1.0], $pd->averages, 'x1'));
            $sameTest = static function (string $name, PermutationTest $got) use ($want): void {
                NodesTest::same($want, "$name.fit", [$got->fit]);
                NodesTest::same($want, "$name.permuted_fits", $got->permutedFits);
                NodesTest::same($want, "$name.p_value", [$got->pValue]);
            };
            $one = MulticlassModel::covImportanceTest($data, Response::classes($y), self::$options, self::multiclassOptions($method), ['g'], 7, 2);
            $sameTest("test_g_$method", $one);
            $sameTest("test_all_$method", MulticlassModel::covImportanceTest($data, Response::classes($y), self::$options, self::multiclassOptions($method), [], 7));
            if ($method === 'probit_independent') { // the default method
                $sameTest("test_g_$method", Bart::covImportanceTest($data, Response::classes($y), self::$options, ['g'], 7, 2));
                StudiesTest::refused('early stop', static fn () => Bart::covImportanceTest($data, Response::classes($y), self::$options, ['g'], 7, 2, stopAlpha: 0.05));
            }
            PlotsTest::check(Plots::multiclassPermutationTest($one, 'a test of g'), 'a test of g');
        }
    }

    public function testPlainFitsOfMoreClassesAreMulticlass(): void
    {
        $n = count(self::$data['y']);
        $model = Bart::bartMachine(self::table(0, $n), Response::classes(self::$data['y']), self::$options);
        self::assertInstanceOf(MulticlassModel::class, $model);
        self::assertSame('probit_independent', (new MulticlassOptions())->multiclassMethod);
        self::assertTrue(file_get_contents(self::$dir . '/probit_independent.bart') === $model->toBytes());
        self::assertInstanceOf(Model::class, Bart::bartMachine(self::table(0, $n), array_map(floatval(...), self::$data['x1']), self::$options));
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
        $refused(fn () => Bart::bartMachineMulticlass(self::table(0, $n), array_slice(self::$data['y'], 0, 10), self::$options));
        $refused(fn () => Bart::bartMachineMulticlass(self::table(0, $n), array_map(static fn ($v) => $v === 'hi' ? 'a' : 'b', self::$data['y']), self::$options));
        $refused(fn () => Bart::bartMachineMulticlass(self::table(0, $n), self::$data['y'], self::$options, new MulticlassOptions(referenceClass: 'none')));
        $refused(fn () => new MulticlassOptions(multiclassMethod: 'logit'));
        $refused(fn () => Bart::bartMachineMulticlass(self::table(0, $n), self::$data['y'], self::$options->with(numTrees: 0)));
        $refused(fn () => MulticlassModel::fromBytes(file_get_contents(dirname(self::$dir) . '/regression/model.bart')));
        $refused(fn () => Model::fromBytes(file_get_contents(self::$dir . '/probit.bart')));
        $refused(fn () => Bart::bartMachineLoad(self::$dir . '/sequential.bart')->covariances());
        $refused(fn () => Response::classes(self::$data['y'], 'hi'));
        $model = Bart::bartMachineLoad(self::$dir . '/sequential.bart');
        $model->close();
        $this->expectException(ClosedModelException::class);
        $model->predict(self::table(0, 10));
    }
}
