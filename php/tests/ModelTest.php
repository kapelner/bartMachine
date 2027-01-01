<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BartException;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Library;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\Timer;
use Kapelner\BartMachine\VarianceEstimate;
use PHPUnit\Framework\TestCase;

final class ModelTest extends TestCase
{
    private static Reference $regression;
    private static Reference $classification;
    private static Model $model;
    private static Model $classifier;

    public static function setUpBeforeClass(): void
    {
        self::$regression = new Reference('regression');
        self::$classification = new Reference('classification');
        self::$model = self::$regression->fit(1);
        self::$classifier = self::$classification->fit(1);
    }

    private static function small(): Options
    {
        return new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 1);
    }

    /** About 20 seconds */
    private static function long(): Options
    {
        return self::small()->with(numTrees: 50, numBurnIn: 300_000);
    }

    private function assertThrows(string $class, string $message, callable $call): \Throwable
    {
        try {
            $call();
        } catch (\Throwable $e) {
            self::assertInstanceOf($class, $e, $e->getMessage());
            if ($message !== '') {
                self::assertStringContainsString($message, $e->getMessage());
            }
            return $e;
        }
        self::fail("no $class was thrown");
    }

    private static function x1(): array
    {
        return Reference::numbers(self::$regression->raw['x1']);
    }

    private static function x2(): array
    {
        return Reference::numbers(self::$regression->raw['x2']);
    }

    public function testTheEngineHasAVersion(): void
    {
        self::assertMatchesRegularExpression('/^\d+\.\d+\.\d+/', Bart::engineVersion());
    }

    public function testTheHeaderIsTheEngines(): void
    {
        self::assertFileEquals(dirname(__DIR__, 2) . '/bindings/c/bart.h', dirname(__DIR__) . '/resources/bart.h');
    }

    public function testTheDefaultsAreTheEngines(): void
    {
        $o = new Options();
        self::assertSame(50, $o->numTrees);
        self::assertSame(0.95, $o->alpha);
        self::assertSame([null, null], [$o->k, $o->quantile]);
        self::assertNull($o->seed);
        self::assertNull($o->sigSqEst);
        self::assertSame(VarianceEstimate::Ols, $o->varianceEstimate);
        self::assertCount(3, $o->mhProbSteps);
        $this->assertThrows(\InvalidArgumentException::class, 'no option "trees"', static fn () => $o->with(trees: 3));
    }

    /** Every option reaches its place in the struct: each is read back, and changes the model. */
    public function testEveryOptionReachesTheEngine(): void
    {
        $all = (new Options(
            numTrees: 1,
            numBurnIn: 2,
            numSamples: 3,
            numChains: 9,
            thin: 10,
            seed: -15,
            alpha: 0.4,
            beta: 5,
            k: 6,
            q: 0.7,
            nu: 8,
            mhProbSteps: [1, 2, 3],
            numCuts: 11,
            dispersedStarts: true,
            changeAnyNode: true,
            sampleK: true,
            sparse: false,
            numWarmStart: 12,
            factorOrders: 13,
            useMissingData: true,
            missingIndicators: true,
            varianceEstimate: VarianceEstimate::Variance,
            sigSqEst: 14,
            covPriorVec: [16, 17],
            interactionConstraints: [['a']],
        ))->with();
        self::assertSame(
            [1, 2, 3, 9, 10, 11, 12, 13],
            [$all->numTrees, $all->numBurnIn, $all->numSamples, $all->numChains, $all->thin, $all->numCuts, $all->numWarmStart, $all->factorOrders]
        );
        self::assertSame([0.4, 5.0, 6.0, 0.7, 8.0], [$all->alpha, $all->beta, $all->k, $all->q, $all->nu]);
        self::assertSame([1.0, 2.0, 3.0], $all->mhProbSteps);
        self::assertTrue($all->dispersedStarts && $all->changeAnyNode && $all->sampleK && !$all->sparse && $all->useMissingData && $all->missingIndicators);
        self::assertSame(VarianceEstimate::Variance, $all->varianceEstimate);
        self::assertSame(14.0, $all->sigSqEst);
        self::assertSame(-15, $all->seed);
        self::assertSame([16, 17], $all->covPriorVec);
        self::assertSame([['a']], $all->interactionConstraints);

        $before = self::$model->toBytes();
        $changes = [
            ['alpha' => 0.5], ['beta' => 1.0], ['k' => 5.0], ['q' => 0.5], ['nu' => 10.0], ['mhProbSteps' => [1, 1, 5]], ['thin' => 2], ['numCuts' => 5],
            ['dispersedStarts' => true], ['changeAnyNode' => true], ['sampleK' => true], ['sparse' => false], ['numWarmStart' => 3], ['factorOrders' => 4],
            ['varianceEstimate' => VarianceEstimate::Variance], ['varianceEstimate' => VarianceEstimate::OlsDf], ['sigSqEst' => 9.0], ['seed' => 3], ['covPriorVec' => [1, 1, 50]],
            ['covPriorVec' => ['group' => 50, 'x1' => 1, 'x2' => 1]], ['interactionConstraints' => [['x1'], ['x2', 'group']]],
        ];
        $bytes = [];
        foreach ($changes as $change) {
            $other = Bart::bartMachine(self::$regression->data, self::$regression->response, self::$regression->options->with(...$change));
            $bytes[] = $other->toBytes();
            self::assertFalse($before === end($bytes), json_encode($change));
        }
        self::assertTrue($bytes[17] === $bytes[18], 'weights by name are those by place');
    }

    public function testConstraintsHold(): void
    {
        $r = self::$regression;
        $pairs = Bart::bartMachine($r->data, $r->response, $r->options->with(interactionConstraints: [['x1'], ['group', 'x2']]))->interactionCounts();
        self::assertSame([0, 0, 0, 0], array_slice($pairs[0], 1));
        self::assertGreaterThan(0, $pairs[1][2] + $pairs[1][3] + $pairs[1][4]);
        $this->assertThrows(
            \InvalidArgumentException::class,
            'no column "x9"',
            static fn () => Bart::bartMachine($r->data, $r->response, self::small()->with(interactionConstraints: [['x9']]))
        );
    }

    public function testWhatIsInAModel(): void
    {
        $model = self::$model;
        self::assertSame(10, $model->numTrees);
        self::assertSame(100, $model->numDraws);
        self::assertFalse($model->isClassification);
        self::assertNull($model->classLabels);
        $share = $model->getVarPropsOverChain();
        self::assertSame($model->featureNames, array_keys($share));
        self::assertEqualsWithDelta(1.0, array_sum($share), 1e-12);
        $counts = $model->getVarCountsOverChain();
        self::assertSame(array_sum(array_column($counts, 0)) / array_sum(array_map(array_sum(...), $counts)), $share['x1']);
        $pairs = $model->interactionCounts();
        self::assertGreaterThan(0, $pairs[0][1]);
        self::assertSame(0, $pairs[1][0]);
        $c = $model->convergence();
        self::assertTrue($c->rhat > 0.9 && $c->essBulk > 0 && $c->essTail > 0);
        self::assertGreaterThan(0, self::$classifier->convergence()->essBulk);
        $this->assertThrows(\InvalidArgumentException::class, 'no sigma^2', static fn () => self::$classifier->getSigsqs());
    }

    public function testIntervalsAndDraws(): void
    {
        $data = self::$regression->data;
        $draws = self::$model->bartMachineGetPosterior($data);
        self::assertSame([60, 100], [$draws->rows, $draws->columns]);
        $mean = self::$model->predict($data);
        self::assertEqualsWithDelta($mean, $draws->rowMeans(), 1e-12);
        self::assertSame($draws->get(3, 7), $draws->row(3)[7]);
        self::assertSame($draws->get(3, 7), $draws->column(7)[3]);
        self::assertSame($draws->get(3, 7), $draws->toArray()[3][7]);
        $this->assertThrows(\OutOfRangeException::class, 'no row 60', static fn () => $draws->get(60, 0));
        $narrow = self::$model->calcCredibleIntervals($data);
        $wide = self::$model->calcPredictionIntervals($data);
        $simulated = self::$model->calcPredictionIntervals($data, 0.95, 2000);
        foreach ($mean as $i => $m) {
            self::assertTrue($narrow->lower[$i] < $m && $m < $narrow->upper[$i]);
            self::assertTrue($wide->lower[$i] < $m && $m < $wide->upper[$i]);
            // a new response has noise on top of what is not known of its mean
            self::assertGreaterThan($narrow->upper[$i] - $narrow->lower[$i], $wide->upper[$i] - $wide->lower[$i]);
            self::assertEqualsWithDelta($wide->lower[$i], $simulated->lower[$i], 0.5);
            self::assertEqualsWithDelta($wide->upper[$i], $simulated->upper[$i], 0.5);
        }
        $this->assertThrows(\InvalidArgumentException::class, 'conf_level', static fn () => self::$model->calcCredibleIntervals($data, 2));
        $this->assertThrows(\InvalidArgumentException::class, '', static fn () => self::$classifier->calcPredictionIntervals(self::$classification->data));
    }

    public function testPartialDependence(): void
    {
        $values = [0.1, 0.5, 0.9];
        $pd = self::$model->pdPlot(self::$regression->data, 'x1', $values);
        self::assertSame($values, $pd->values);
        self::assertSame([3, 100], [$pd->averages->rows, $pd->averages->columns]);
        $json = $pd->figure->json();
        PlotsTest::check($pd->figure, 'x1'); // which closes it
        $byPlace = self::$model->pdPlot(self::$regression->data, 0, $values, plot: false, numThreads: 2); // x1 is the first feature
        self::assertNull($byPlace->figure);
        self::assertSame($pd->averages->bytes(), $byPlace->averages->bytes());
        $narrow = self::$model->pdPlot(self::$regression->data, 'x1', $values, 0.5);
        self::assertFalse($json === $narrow->figure->json());
        $average = [];
        foreach ($values as $v) {
            $changed = DataTable::fromColumns(['x1' => array_fill(0, 60, $v), 'x2' => self::x2(), 'group' => self::$regression->factor('group')]);
            $average[] = array_sum(self::$model->predict($changed)) / 60;
        }
        self::assertEqualsWithDelta($average, $pd->averages->rowMeans(), 1e-10);
        $this->assertThrows(
            \InvalidArgumentException::class,
            'no feature "group"',
            static fn () => self::$model->pdPlot(self::$regression->data, 'group', $values)
        );
        $this->assertThrows(\InvalidArgumentException::class, 'no feature "99"',
            static fn () => self::$model->pdPlot(self::$regression->data, 99, $values));
        $this->assertThrows(\InvalidArgumentException::class, 'no values', static fn () => self::$model->pdPlot(self::$regression->data, 'x1', []));
    }

    public function testColumnsAreFoundByName(): void
    {
        $group = self::$regression->factor('group');
        $shuffled = DataTable::fromColumns(['group' => $group, 'other' => self::x1(), 'x2' => self::x2(), 'x1' => self::x1()]);
        self::assertSame(self::$model->predict(self::$regression->data), self::$model->predict($shuffled));
        $rows = array_map(static fn ($a, $b, $g) => ['x2' => $b, 'group' => $g, 'x1' => $a], self::x1(), self::x2(), $group);
        self::assertSame(self::$model->predict(self::$regression->data), self::$model->predict(DataTable::fromRows($rows)));
        $this->assertThrows(
            \InvalidArgumentException::class,
            'no column "group"',
            static fn () => self::$model->predict(DataTable::fromColumns(['x1' => self::x1(), 'x2' => self::x2()]))
        );
        $this->assertThrows(
            \InvalidArgumentException::class,
            'must be a factor',
            static fn () => self::$model->predict(DataTable::fromColumns(['x1' => self::x1(), 'x2' => self::x2(), 'group' => self::x2()]))
        );
    }

    private static function row(?string $group, ?array $levels): DataTable
    {
        return DataTable::builder()->numbers('x1', [0.5])->numbers('x2', [0.6])->factor('group', [$group], $levels)->build();
    }

    public function testTheListedLevelsDoNotMatter(): void
    {
        $predict = static fn (DataTable $data): float => self::$classifier->predict($data)[0];
        $missing = $predict(self::row(null, ['blue', 'green', 'red']));
        foreach ([null, [], ['red'], ['zzz'], ['zzz', 'green']] as $levels) {
            self::assertSame($missing, $predict(self::row(null, $levels)));
        }
        self::assertSame($predict(self::row('red', ['red'])), $predict(self::row('red', ['blue', 'green', 'red'])));
        // a new level is none of the known ones, which is not the same as missing
        $unseen = $predict(self::row('zzz', null));
        self::assertSame($unseen, $predict(self::row('zzz', ['blue', 'green', 'red', 'zzz'])));
        self::assertNotSame($missing, $unseen);
        $first = DataTable::builder()->numbers('x1', [null])->numbers('x2', [0.8868])->factor('group', [null])->build();
        self::assertSame($predict(self::$classification->data), $predict($first));
    }

    public function testClasses(): void
    {
        $data = self::$classification->data;
        self::assertSame(['0', '1'], self::$classifier->classLabels);
        $p = self::$classifier->predict($data);
        $classes = self::$classifier->predictClass($data);
        self::assertSame(array_map(static fn (float $v) => $v > 0.5 ? '1' : '0', $p), $classes);
        $y = self::$classification->response->values;
        $text = array_map(static fn (float $v) => $v === 1.0 ? 'yes' : 'no', $y);
        $same = [
            Response::classes($text),
            Response::classes(array_map(static fn (float $v) => $v === 1.0 ? 10 : 9, $y)),
            Response::classes(array_map(static fn (float $v) => $v === 1.0, $y)),
            Response::classes($text, 'yes'),
        ];
        foreach ($same as $response) {
            self::assertSame($y, $response->values);
        }
        $reversed = Response::classes($text, 'no');
        self::assertSame(['yes', 'no'], $reversed->labels);
        self::assertSame(1 - $y[5], $reversed->values[5]);
        $this->assertThrows(\InvalidArgumentException::class, 'two classes, not 1', static fn () => Response::classes([1, 1]));
        $this->assertThrows(\InvalidArgumentException::class, 'not a class', static fn () => Response::classes($text, 'maybe'));
        $this->assertThrows(\InvalidArgumentException::class, 'a class must be', static fn () => Response::classes(['a', null, 'b']));
        $this->assertThrows(\LogicException::class, 'no classes', static fn () => self::$model->predictClass(self::$regression->data));

        // the file has the names; others, or these in the other order, are an error
        $saved = self::$classifier->toBytes();
        $own = Model::fromBytes($saved);
        self::assertSame(['0', '1'], $own->classLabels);
        self::assertSame($classes, $own->predictClass($data));
        self::assertTrue($saved === $own->toBytes());
        self::assertSame(['0', '1'], Model::fromBytes($saved, ['0', '1'])->classLabels);
        $this->assertThrows(\InvalidArgumentException::class, 'in the other order', static fn () => Model::fromBytes($saved, ['1', '0']));
        $this->assertThrows(\InvalidArgumentException::class, 'the classes of the model are "1"', static fn () => Model::fromBytes($saved, ['no', 'yes']));
        $odd = Response::classes(array_map(static fn (string $c): string => $c === 'yes' ? "\u{662f} \u{1F333}" : '', $text), '');
        self::assertSame(["\u{662f} \u{1F333}", ''], Model::fromBytes(Bart::bartMachine($data, $odd, self::$classification->options, 1)->toBytes())->classLabels);
        // damaged names: "1" and "0" end the file
        $damaged = static fn (array $names): Model => Model::fromBytes(substr($saved, 0, -26) . pack('P', count($names))
            . implode('', array_map(static fn (string $n): string => pack('P', strlen($n)) . $n, $names)));
        self::assertSame(['a', 'b'], $damaged(['b', 'a'])->classLabels);
        foreach ([[], ['a'], ['a', 'b', 'c'], ['a', 'a'], ['a', "\xff"], ["a\0b", 'a']] as $names) {
            $this->assertThrows(\InvalidArgumentException::class, 'label', static fn () => $damaged($names));
        }

        // a file of version 1 or 2 does not hold the names, and says so; PHP's own serialization keeps them
        $bytes = self::$classifier->toBytes(2);
        $loaded = Model::fromBytes($bytes);
        self::assertTrue($bytes === $loaded->toBytes());
        self::assertTrue($saved === Model::fromBytes($bytes, ['0', '1'])->toBytes());
        self::assertNull($loaded->classLabels);
        $this->assertThrows(\LogicException::class, 'bartMachineLoad()', static fn () => $loaded->predictClass($data));
        self::assertSame($p, $loaded->predict($data));
        self::assertSame($classes, Model::fromBytes($bytes, ['0', '1'])->predictClass($data));
        $copy = unserialize(serialize(self::$classifier));
        self::assertSame($classes, $copy->predictClass($data));
        self::assertTrue($saved === $copy->toBytes());
        $this->assertThrows(\InvalidArgumentException::class, 'no classes', static fn () => Model::fromBytes(self::$model->toBytes(), ['a', 'b']));
        $this->assertThrows(\LogicException::class, 'cloned', static fn () => clone self::$model);
    }

    public function testLevelsAreSortedByTheirBytes(): void
    {
        // a locale would put "a" before "Z", and the keys of PHP's arrays turn "10" into a number
        $emoji = "\u{1F600}";
        $t = DataTable::fromColumns(['fü' => [$emoji, "\u{FF5E}", 'z', 'Z', 'ä', null, '10', '9'], 'x' => [1, 2.5, null, 4, 5, 6, 7, 8]]);
        $m = Bart::bartMachine($t, [1, 2, 3, 4, 5, 6, 7, 8], self::small()->with(useMissingData: true));
        self::assertSame(['10', '9', 'Z', 'z', 'ä', "\u{FF5E}", $emoji], $m->trainingColumns[0]->levels);
        self::assertContains("fü_$emoji", $m->featureNames);
        self::assertSame($m->featureNames, Bart::featureNames($t, self::small()->with(useMissingData: true)));
    }

    public function testCrossValidation(): void
    {
        $r = self::$regression;
        $grid = ['k' => [2, 5], 'numTrees' => [5, 10]];
        $cv = Bart::kFoldCv($r->data, $r->response, self::small(), $grid, 4);
        self::assertSame([60, 4], [$cv->predictions->rows, $cv->predictions->columns]);
        self::assertSame([5.0, 5, 50], [$cv->points[2]->k, $cv->points[2]->numTrees, $cv->points[2]->numBurnIn]);
        self::assertSame(min($cv->errors), $cv->errors[$cv->best]);
        $sum = 0;
        foreach ($cv->predictions->column(1) as $i => $p) {
            $sum += ($p - $r->response->values[$i]) ** 2;
        }
        self::assertEqualsWithDelta(sqrt($sum / 60), $cv->errors[1], 1e-12);
        self::assertSame($cv->predictions->toArray(), Bart::kFoldCv($r->data, $r->response, self::small(), $grid, 4, 4)->predictions->toArray());

        $c = self::$classification;
        $folds = array_map(static fn (int $i) => $i % 3, range(0, 59)); // folds from 0
        $given = Bart::kFoldCv($c->data, $c->response, $c->options, ['q' => [0.9], 'nu' => [3], 'alpha' => [0.9, 0.95]], foldsVec: $folds);
        self::assertTrue($given->errors[0] < 0.5 && $given->errors[1] < 0.5);
        $invalid = \InvalidArgumentException::class;
        $this->assertThrows($invalid, 'one fold per row', static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), $grid, foldsVec: [1, 2]));
        $this->assertThrows($invalid, 'numbered from 0', static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), $grid,
            foldsVec: array_map(static fn (int $i) => $i % 3 - 1, range(0, 59))));
        $this->assertThrows($invalid, 'num_folds', static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), $grid, 1));
        $this->assertThrows($invalid, 'no values of k', static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), ['k' => []]));
        $this->assertThrows($invalid, 'not beta', static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), ['beta' => [1]]));
    }

    public function testListOfGrids(): void
    {
        // the points of a list of grids are those of one grid with the same points, in their order, with the same predictions
        $r = self::$regression;
        $one = Bart::kFoldCv($r->data, $r->response, self::small(), ['q' => [0.9, 0.99], 'nu' => [3], 'numTrees' => [5]], 4);
        $two = Bart::kFoldCv($r->data, $r->response, self::small(),
            [['q' => [0.9], 'nu' => [3], 'numTrees' => [5]], ['numTrees' => [5], 'nu' => [3], 'q' => [0.99]]], 4);
        self::assertSame($one->predictions->toArray(), $two->predictions->toArray());
        self::assertSame(0.99, $two->points[1]->q);
        // pairs that no product of values has
        $pairs = Bart::kFoldCv($r->data, $r->response, self::small(), [['q' => [0.9], 'nu' => [3]], ['q' => [0.75], 'nu' => [10]]], 4);
        self::assertSame([10.0, 0.75], [$pairs->points[1]->nu, $pairs->points[1]->q]);
        $this->assertThrows(\InvalidArgumentException::class, 'the same settings',
            static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), [['k' => [2]], ['nu' => [3]]]));
    }

    public function testPermutationTest(): void
    {
        $r = self::$regression;
        $useful = Bart::covImportanceTest($r->data, $r->response, self::small(), ['x1', 'x2'], 19);
        self::assertEqualsWithDelta(1 / 20, $useful->pValue, 1e-12);
        self::assertCount(19, $useful->permutedFits);
        self::assertGreaterThan(0.8, $useful->fit);
        self::assertLessThan($useful->fit, max($useful->permutedFits));
        self::assertEqualsWithDelta(0.2, Bart::covImportanceTest($r->data, $r->response, self::small(), [], 4)->pValue, 1e-12);
        $invalid = \InvalidArgumentException::class;
        $this->assertThrows($invalid, 'no column "x9"', static fn () => Bart::covImportanceTest($r->data, $r->response, self::small(), ['x9'], 4));
        $this->assertThrows($invalid, 'permutation', static fn () => Bart::covImportanceTest($r->data, $r->response, self::small(), [], 0));
    }

    public function testVariableSelection(): void
    {
        // one predictor that matters and one that does not, as in the test of the C interface
        mt_srand(1);
        $uniform = static fn (): float => mt_rand() / mt_getrandmax();
        $signal = array_map(static fn () => $uniform(), range(1, 200));
        $noise = array_map(static fn () => $uniform(), range(1, 200));
        $y = array_map(static fn (float $v) => 5 * $v + 0.2 * ($uniform() - 0.5), $signal);
        $data = DataTable::fromColumns(['noise' => $noise, 'signal' => $signal]);
        $s = Bart::varSelectionByPermute($data, $y, self::small(), 2, 19, 10);
        self::assertSame(['noise', 'signal'], $s->featureNames);
        self::assertEqualsWithDelta(1.0, array_sum($s->inclusion), 1e-12);
        self::assertGreaterThan($s->inclusion[0], $s->inclusion[1]);
        self::assertSame(['signal'], $s->local);
        self::assertSame([], array_diff($s->globalMax, $s->local));
        self::assertGreaterThan($s->localCutoffs[1], $s->inclusion[1]);
        self::assertLessThanOrEqual($s->localCutoffs[0], $s->inclusion[0]);
        self::assertSame(in_array('signal', $s->globalMax, true), $s->inclusion[1] > $s->globalMaxCutoff);
        self::assertCount(2, $s->globalSeCutoffs);
        self::assertSame($s->inclusion, Bart::varSelectionByPermute($data, $y, self::small(), 2, 19, 10)->inclusion);
        $this->assertThrows(\InvalidArgumentException::class, 'alpha', static fn () => Bart::varSelectionByPermute($data, $y, self::small(), 2, 19, 10, 2));
    }

    public function testWrongArguments(): void
    {
        $r = self::$regression;
        $c = self::$classification;
        $invalid = \InvalidArgumentException::class;
        $this->assertThrows($invalid, 'num_trees', static fn () => Bart::bartMachine($r->data, $r->response, self::small()->with(numTrees: 0)));
        $this->assertThrows($invalid, 'use_missing_data', static fn () => Bart::bartMachine($c->data, $c->response, self::small()));
        $this->assertThrows($invalid, 'without use_missing_data', static fn () => self::$model->predict($c->data));
        $this->assertThrows($invalid, '3 values, the data 60 rows', static fn () => Bart::bartMachine($r->data, [1, 2, 3], self::small()));
        $this->assertThrows($invalid, 'missing or infinite', static fn () => Bart::bartMachine(DataTable::fromColumns(['x' => [1, 2]]), [1, NAN], self::small()));
        $this->assertThrows($invalid, '2 weights', static fn () => Bart::bartMachine($r->data, $r->response, self::small()->with(covPriorVec: [1, 2])));
        $this->assertThrows(
            $invalid,
            'no weight for the column "x2"',
            static fn () => Bart::bartMachine($r->data, $r->response, self::small()->with(covPriorVec: ['x1' => 1, 'group' => 2]))
        );
        $this->assertThrows($invalid, 'has no levels', static fn () => Bart::bartMachine(DataTable::builder()->factor('f', [null, null])->build(), [1, 2], self::small()));
        $this->assertThrows($invalid, 'numThreads', static fn () => self::$model->predict($r->data, 0));
        $this->assertThrows($invalid, 'empty', static fn () => DataTable::builder()->build());
        $this->assertThrows($invalid, 'has 3 values', static fn () => DataTable::fromColumns(['a' => [1, 2], 'b' => [1, 2, 3]]));
        $this->assertThrows($invalid, 'two columns', static fn () => DataTable::builder()->numbers('a', [1])->numbers('a', [1]));
        $this->assertThrows($invalid, 'character 0', static fn () => DataTable::fromColumns(["a\0b" => [1, 2]]));
        $this->assertThrows($invalid, 'not a level', static fn () => DataTable::builder()->factor('a', ['x'], ['y']));
        $this->assertThrows($invalid, 'both numbers and texts', static fn () => DataTable::fromColumns(['a' => [1, 'x']]));
        $this->assertThrows($invalid, 'expected a number', static fn () => DataTable::builder()->numbers('a', [true]));
        $this->assertThrows($invalid, 'time limit', static fn () => self::$model->predict($r->data, 1, -1.0));
    }

    public function testDamagedAndMissingFiles(): void
    {
        $bytes = self::$model->toBytes();
        $this->assertThrows(\InvalidArgumentException::class, 'damaged', static fn () => Model::fromBytes(substr($bytes, 0, -1)));
        $this->assertThrows(\InvalidArgumentException::class, 'not a file of a bartMachine model', static fn () => Model::fromBytes(''));
        $none = sys_get_temp_dir() . '/' . bin2hex(random_bytes(6)) . '/model.bart';
        $this->assertThrows(BartException::class, 'cannot read', static fn () => Bart::bartMachineLoad($none));
        $this->assertThrows(BartException::class, 'cannot write', static fn () => self::$model->bartMachineSave($none));
        $this->assertThrows(
            \InvalidArgumentException::class,
            'not a serialized model',
            static fn () => unserialize('O:26:"Kapelner\BartMachine\Model":1:{s:5:"model";i:1;}')
        );
    }

    public function testProgressIsToldAndStops(): void
    {
        $r = self::$regression;
        $shares = [];
        Bart::bartMachine($r->data, $r->response, self::small(), 1, function (float $share) use (&$shares): void {
            $shares[] = $share;
        });
        self::assertNotEmpty($shares);
        self::assertTrue(min($shares) >= 0 && max($shares) <= 1);
        $start = microtime(true);
        $stopped = InterruptedException::class;
        $this->assertThrows($stopped, 'interrupted', static fn () => Bart::bartMachine($r->data, $r->response, self::long(), 1, static fn () => false));
        // an exception does not end the script but comes out
        $mine = new \DomainException('mine');
        $thrown = $this->assertThrows(
            \DomainException::class,
            'mine',
            static fn () => Bart::bartMachine($r->data, $r->response, self::long(), 1, static fn () => throw $mine)
        );
        self::assertSame($mine, $thrown);
        // the engine can be used from a progress function, and the outer call still stops afterwards
        $calls = 0;
        $progress = static function () use (&$calls, $r): bool {
            self::assertCount(60, self::$model->predict($r->data, 1, 5.0));
            return ++$calls < 3;
        };
        $this->assertThrows($stopped, 'interrupted', static fn () => Bart::bartMachine($r->data, $r->response, self::long(), 1, $progress));
        self::assertSame(3, $calls);
        $this->assertThrows(
            $stopped,
            'interrupted',
            static fn () => Bart::kFoldCv($r->data, $r->response, self::small(), ['k' => [1, 2, 3]], 5, 1, static fn () => false)
        );
        self::assertLessThan(10, microtime(true) - $start);
    }

    public function testATimeLimitStopsAnyCall(): void
    {
        $r = self::$regression;
        if (PHP_OS_FAMILY === 'Linux' && in_array(php_uname('m'), ['x86_64', 'aarch64'], true)) {
            self::assertTrue(Timer::available(), 'the timer of the system should work here');
        }
        $stopped = InterruptedException::class;
        $start = microtime(true);
        $this->assertThrows($stopped, 'time limit of 0.3 seconds', static fn () => Bart::bartMachine($r->data, $r->response, self::long(), 1, null, 0.3));
        $took = microtime(true) - $start;
        self::assertTrue($took >= 0.3 && $took < 3, "$took seconds");
        $this->assertThrows($stopped, 'time limit', static fn () => Bart::covImportanceTest($r->data, $r->response, self::long(), [], 5, 1, null, 0.2));
        if (Timer::available()) { // without the timer only what reports its progress can be stopped
            $n = 2_000_000;
            $many = DataTable::fromColumns(['x1' => array_fill(0, $n, 0.5), 'x2' => array_fill(0, $n, 0.5), 'group' => array_fill(0, $n, 'red')]);
            $big = Bart::bartMachine($r->data, $r->response, $r->options->with(numTrees: 200, numSamples: 1000));
            $start = microtime(true);
            $this->assertThrows($stopped, 'time limit', static fn () => $big->predict($many, 1, 0.2));
            self::assertLessThan(3, microtime(true) - $start);
        }
        // a limit that is not reached changes nothing, and the next call is not stopped by the last one's timer
        self::assertSame(self::$model->predict($r->data), self::$model->predict($r->data, 1, 60.0));
        for ($i = 0; $i < 200; $i++) {
            self::$model->predict($r->data, 1, 0.5);
        }
        usleep(700_000);
        self::assertCount(60, self::$model->predict($r->data, 1, 60.0));
    }

    public function testAClosedModelIsRefused(): void
    {
        $m = Model::fromBytes(self::$model->toBytes());
        $m->close();
        $m->close();
        $closed = ClosedModelException::class;
        $this->assertThrows($closed, 'closed', static fn () => $m->predict(self::$regression->data));
        $this->assertThrows($closed, 'closed', static fn () => $m->toBytes());
        $this->assertThrows($closed, 'closed', static fn () => $m->getSigsqs());
        $this->assertThrows($closed, 'closed', static fn () => serialize($m));
        self::assertSame(100, $m->numDraws);
    }

    /** Models that go out of scope are freed: their memory, which memory_limit does not see, would be about 5 GB. */
    public function testModelsAreFreed(): void
    {
        mt_srand(1);
        $x = array_map(static fn () => mt_rand() / mt_getrandmax(), range(1, 200));
        $model = Bart::bartMachine(DataTable::fromColumns(['x' => $x]), $x, self::small()->with(numTrees: 50, numSamples: 1000, numBurnIn: 10));
        $bytes = $model->toBytes();
        $copies = intdiv(5_000_000_000, strlen($model->toBytes(1))); // version 1 is about as large as the model in memory; version 2 is a third
        $most = 0;
        for ($i = 0; $i < $copies; $i++) {
            $m = Model::fromBytes($bytes);
            if ($i % 50 === 0 && is_readable('/proc/self/status') && preg_match('/VmRSS:\s+(\d+)/', file_get_contents('/proc/self/status'), $found)) {
                $most = max($most, (int) $found[1]);
            }
        }
        self::assertLessThan(3_000_000, $most, "$most kB");
    }

    public function testTheLibraryIsFound(): void
    {
        self::assertSame(getenv('BARTMACHINE_LIBRARY') ?: Library::path(), Library::path());
        self::assertStringNotContainsString('#', preg_replace('~/\*.*?\*/~s', '', Library::declarations()));
        self::assertStringNotContainsString('BART_API', Library::declarations());
    }
}
