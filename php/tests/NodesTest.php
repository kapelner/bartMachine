<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\Options;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/**
 * The node functions, the model matrix, the linearity test and the early stop of permutation tests against bindings/reference/nodes
 * (make_nodes_reference.R): every number equal, as cpp_tests/test_c_nodes.c checks in C.
 */
final class NodesTest extends TestCase
{
    private const K = 9;

    /** @return array<string, list<float>> the lines "name numbers..." of a reference file */
    public static function numbersOf(string $file): array
    {
        $out = [];
        foreach (file($file, FILE_IGNORE_NEW_LINES) as $line) {
            $fields = explode(' ', $line);
            $out[array_shift($fields)] = array_map(static fn (string $v): float => $v === 'nan' ? NAN : (float) $v, $fields);
        }
        return $out;
    }

    /** NAN as a word, so that assertSame compares it */
    private static function words(array $values): array
    {
        return array_map(static fn (float $v): float|string => is_nan($v) ? 'nan' : $v, array_values($values));
    }

    public static function same(array $reference, string $name, array $values): void
    {
        self::assertArrayHasKey($name, $reference);
        self::assertSame(self::words($reference[$name]), self::words($values), $name);
    }

    public static function names(): array
    {
        return [['regression'], ['classification']];
    }

    #[DataProvider('names')]
    public function testTheNodesAreRs(string $name): void
    {
        $r = new Reference($name);
        $reference = self::numbersOf(dirname(__DIR__, 2) . "/bindings/reference/nodes/$name.txt");
        self::same($reference, 'ols_residuals', Bart::olsResiduals($r->data, $r->response->values));
        $matrix = Bart::dummifyData($r->data);
        $columns = [];
        for ($j = 0; $j < $matrix->columns; $j++) {
            array_push($columns, ...$matrix->column($j));
        }
        self::same($reference, 'model_matrix', $columns);
        $options = $r->options->with(keepLeafYAvg: true);
        self::assertTrue($options->keepLeafYAvg);
        $n = $r->data->rows;
        $model = Bart::bartMachine($r->data, $r->response, $options, 1);
        $g = $model->numDraws;
        $m = $model->numTrees;
        $first = DataTable::builder()->numbers('x1', array_slice($r->column('data.csv', 'x1'), 0, self::K))
            ->numbers('x2', array_slice($r->column('data.csv', 'x2'), 0, self::K))->factor('group', array_slice($r->factor('group'), 0, self::K))->build();
        $weights = $model->getProjectionWeights($r->data, null, $first, 1);
        self::same($reference, 'projection_weights', unpack('d*', $weights->bytes()));
        self::assertSame($weights->bytes(), self::firstRowsOf($model->getProjectionWeights($r->data, numThreads: 3), self::K));
        $same = $model->nodePredictionTrainingDataIndices($r->data, $first);
        $counts = array_fill(0, self::K * $g * $m, 0.0);
        $firstTwo = array_fill(0, self::K * 2 * $m * $n, 0.0);
        $leaf = $model->leaves($r->data);
        $leafStar = $model->leaves($first);
        for ($i = 0; $i < $n; $i++) {
            for ($t = 0; $t < $m; $t++) {
                for ($d = 0; $d < $g; $d++) {
                    for ($s = 0; $s < self::K; $s++) {
                        $v = ord($same[$s + self::K * ($d + $g * ($t + $m * $i))]);
                        $counts[$s + self::K * ($d + $g * $t)] += $v;
                        if ($d < 2) {
                            $firstTwo[$s + self::K * ($d + 2 * ($t + $m * $i))] = (float) $v;
                        }
                        if (($v === 1) !== ($leafStar[$s + self::K * ($d + $g * $t)] === $leaf[$i + $n * ($d + $g * $t)])) {
                            self::fail("leaves and nodePredictionTrainingDataIndices disagree at $s, $d, $t, $i");
                        }
                    }
                }
            }
        }
        self::same($reference, 'same_leaf_counts', $counts);
        self::same($reference, 'same_leaf_samples_1_2', $firstTwo);
        foreach ([0, 39] as $sample) {
            $nodes = $model->extractRawNodeData($r->data, $sample);
            self::assertCount(13, $nodes->names());
            foreach ($nodes->names() as $column) {
                self::same($reference, 'nodes_' . ($sample + 1) . ".$column", $nodes->values($column));
            }
            $without = $model->extractRawNodeData(null, $sample);
            self::assertSame(self::words($nodes->values('leaf_value')), self::words($without->values('leaf_value')));
            foreach ($without->values('num_records') as $v) {
                self::assertNan($v);
            }
        }
        foreach ([static fn () => $model->extractRawNodeData($first, 0), static fn () => $model->extractRawNodeData($r->data, $g)] as $bad) {
            try {
                $bad();
                self::fail('no exception');
            } catch (\InvalidArgumentException) {
                self::assertTrue(true);
            }
        }
        $loaded = Model::fromBytes($model->toBytes());
        self::same($reference, 'nodes_40.num_records', $loaded->extractRawNodeData($r->data, 39)->values('num_records'));
        self::same($reference, 'projection_weights', unpack('d*', $loaded->getProjectionWeights($r->data, null, $first, 2)->bytes()));
        if (array_key_exists('permutation.fit', $reference)) {
            self::same($reference, 'permutation.stop_after', [(float) Bart::permutationStopAfter(0.2, 19)]);
            foreach ([1, 3] as $threads) {
                $test = Bart::covImportanceTest($r->data, $r->response, $options, ['x2'], 19, $threads, stopAlpha: 0.2);
                self::same($reference, 'permutation.fit', [$test->fit]);
                self::same($reference, 'permutation.permuted_fits', $test->permutedFits);
                self::same($reference, 'permutation.p_value', [$test->pValue]);
            }
            self::assertSame(0, Bart::permutationStopAfter(NAN, 19));
            self::assertSame(5, Bart::permutationStopAfter(0.05, 99));
            $this->expectException(\InvalidArgumentException::class);
            Bart::permutationStopAfter(1.5, 19);
        }
    }

    /** the bytes of the first rows of a matrix */
    private static function firstRowsOf(\Kapelner\BartMachine\Matrix $all, int $rows): string
    {
        $out = '';
        for ($j = 0; $j < $all->columns; $j++) {
            $out .= substr($all->bytes(), 8 * $all->rows * $j, 8 * $rows);
        }
        return $out;
    }

    public function testTheLinearityTestIsRs(): void
    {
        $lines = file(dirname(__DIR__, 2) . '/bindings/reference/wrappers/data.csv', FILE_IGNORE_NEW_LINES);
        $header = explode(',', array_shift($lines));
        $rows = array_map(static fn (string $l): array => array_combine($header, explode(',', $l)), $lines);
        $column = static fn (string $name): array => array_map(static fn (array $row): float => (float) $row[$name], $rows);
        $data = DataTable::builder()->numbers('x1', $column('x1'))->numbers('x2', $column('x2'))
            ->factor('g', array_map(static fn (array $row): string => $row['g'], $rows))->build();
        $endTime = $column('end_time');
        $reference = self::numbersOf(dirname(__DIR__, 2) . '/bindings/reference/nodes/linearity.txt');
        self::same($reference, 'ols_residuals', Bart::olsResiduals($data, $endTime));
        $options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 11);
        foreach ([1, 4] as $threads) {
            $test = Bart::linearityTest($data, $endTime, $options, 19, 0.2, $threads);
            self::assertLessThan(19, count($test->permutedFits));
            self::same($reference, 'permutation.fit', [$test->fit]);
            self::same($reference, 'permutation.permuted_fits', $test->permutedFits);
            self::same($reference, 'permutation.p_value', [$test->pValue]);
        }
    }
}
