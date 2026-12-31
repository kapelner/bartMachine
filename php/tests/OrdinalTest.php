<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\CountType;
use Kapelner\BartMachine\CvOptions;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\Figure;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Plots;
use Kapelner\BartMachine\Response;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/**
 * What is done with many models of an ordinal response, and the partial dependence of one, against bindings/reference/ordinal (what R gives,
 * make_ordinal_reference.R): every number exactly, whatever the number of threads.
 */
final class OrdinalTest extends TestCase
{
    private const LABELS = ['low', 'mid', 'high'];
    private static string $folder;
    private static Options $options;
    private static DataTable $x;
    private static DataTable $nine;
    /** @var list<float> */
    private static array $y;
    /** @var list<string> */
    private static array $level;
    /** @var array<string, list<float>> */
    private array $want = [];
    /** @var array<string, true> */
    private array $compared = [];

    public static function setUpBeforeClass(): void
    {
        $reference = dirname(__DIR__, 2) . '/bindings/reference';
        self::$folder = "$reference/ordinal";
        self::$options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $lines = array_map(static fn (string $l): array => explode(',', $l), file("$reference/wrappers/data.csv", FILE_IGNORE_NEW_LINES));
        $names = array_shift($lines);
        $numbers = static fn (string $name): array => array_map(floatval(...), array_column($lines, array_search($name, $names, true)));
        $columns = ['x1' => $numbers('x1'), 'x2' => $numbers('x2'), 'g' => array_column($lines, array_search('g', $names, true))];
        self::$x = DataTable::fromColumns($columns);
        self::$nine = DataTable::fromColumns(array_map(static fn (array $c): array => array_slice($c, 0, 9), $columns));
        self::$y = $numbers('y');
        self::$level = array_map(static fn (float $v): string => $v <= 0.8 ? 'low' : ($v <= 1.6 ? 'mid' : 'high'), self::$y);
    }

    /** @return iterable<string, array{string}> */
    public static function cases(): iterable
    {
        foreach (['plain', 'mixed', 'cloglog'] as $name) {
            yield $name => [$name];
        }
    }

    private static function additions(string $name): ?ExtendedOptions
    {
        return match ($name) {
            'mixed' => new ExtendedOptions(linearCovariates: ['x2'], randomIntercepts: 'g'),
            'cloglog' => new ExtendedOptions(ordinalLink: 'cloglog'),
            default => null,
        };
    }

    /** The settings of the reference cv, cv_more, random, halving, bayesopt, cv_flags or cv_random (that of the messages). */
    private static function tuning(string $name, string $what): CvOptions
    {
        $more = in_array($what, ['cv_more', 'cv_random'], true);
        return new CvOptions(numTreesCvs: [5, 10], kCvs: $name === 'cloglog' ? null : [1, 2], alphaCvs: $more ? [0.95, 0.5] : null, numCutsCvs: $more ? [0, 20] : null,
            kFolds: 3, lossFunction: $what === 'cv_more' ? 'log' : null, search: match ($what) {
                'random', 'cv_random' => 'random',
                'halving', 'bayesopt' => $what,
                default => null,
            }, searchBudget: match ($what) {
                'cv_random' => 3,
                'random', 'halving', 'bayesopt' => 4,
                default => null,
            }, cvChainShare: $what === 'cv_more' ? 0.5 : null,
            sampleKCvs: $what === 'cv_flags' && $name !== 'cloglog' ? [false, true] : null, sparseCvs: $what === 'cv_flags' ? [true, false] : null);
    }

    private function same(string $what, array $values): void
    {
        self::assertCount(count($this->want[$what]), $values, $what);
        foreach (array_values($values) as $i => $v) {
            $want = $this->want[$what][$i];
            if ((float) $v !== $want && !(is_nan((float) $v) && is_nan($want))) {
                self::fail("{$what}[$i]: $v, R $want");
            }
        }
        $this->compared[$what] = true;
    }

    /** @return list<float> column after column */
    private static function numbers(Matrix $matrix): array
    {
        return array_values(unpack('e*', $matrix->bytes()));
    }

    #[DataProvider('cases')]
    public function testTheFunctionsAreRs(string $name): void
    {
        foreach (file(self::$folder . "/$name.txt", FILE_IGNORE_NEW_LINES) as $line) {
            $values = explode(' ', $line);
            $this->want[array_shift($values)] = array_map(static fn (string $v): float => $v === 'nan' ? NAN : (float) $v, $values);
        }
        $given = ['labels' => self::LABELS, 'extendedOptions' => self::additions($name)];
        $features = $name === 'mixed' ? ['x1'] : ['x1', 'x2', 'g_a', 'g_b', 'g_c'];
        [$x, $y, $options] = [self::$x, self::$level, self::$options];
        $from1 = static fn (array $folds): array => array_map(static fn (int $f): int => $f + 1, $folds);

        foreach ([1, 2] as $threads) {
            $r = Bart::kFoldCv($x, $y, $options, [], ...$given, kFolds: 3, numThreads: $threads);
            $this->same('k_fold.phat', self::numbers($r->probabilities[0]));
            $this->same('k_fold.y_hat', self::numbers($r->predictions));
            $this->same('k_fold.folds', $from1($r->folds));
            $this->same('k_fold.confusion_matrix', self::numbers($r->confusionMatrix[0]->values));
            $this->same('k_fold.misclassification_error', $r->misclassificationError);
            $this->same('k_fold.ranked_probability_score', $r->rankedProbabilityScore);
            $this->same('k_fold.brier_score', $r->brierScore);
            $this->same('k_fold.log_loss', $r->logLoss);
            self::assertSame([$r->rankedProbabilityScore, 0, self::LABELS], [$r->oosError, $r->best, $r->confusionMatrix[0]->classes]);
        }
        $r = Bart::kFoldCv($x, $y, $options, ['numTrees' => [5, 10]], ...$given, kFolds: 3, numThreads: 2, lossFunction: 'log');
        $this->same('k_fold.phat', self::numbers($r->probabilities[1]));
        self::assertSame($r->logLoss, $r->oosError);

        foreach (['cv', 'cv_more', 'random', 'halving', 'bayesopt', 'cv_flags'] as $what) {
            $fit = Bart::bartMachineCV($x, $y, $options, self::tuning($name, $what), ...$given, numThreads: 2);
            self::assertSame(ModelKind::Ordinal, $fit->model->kind);
            $this->same("$what.prediction", $fit->model->predict(self::$nine, numThreads: 2)->values('class_probs'));
            $this->same("$what.folds", $from1($fit->folds));
            foreach (["$what." => $fit->cvStats, "$what.trial_" => $fit->cvTrials] as $prefix => $results) {
                foreach ($results?->names() ?? [] as $column) {
                    if (isset($this->want[$prefix . $column])) {
                        $this->same($prefix . $column, $results->values($column));
                    }
                }
            }
            self::assertSame(str_starts_with($what, 'cv'), $fit->cvTrials === null);
        }
        $texts = [];
        foreach (array_slice(explode("\n== ", "\n" . file_get_contents(self::$folder . '/messages.txt')), 1) as $part) {
            [$what, $text] = explode("\n", $part, 2);
            $texts[$what] = rtrim($text, "\n");
        }
        foreach (['cv', 'cv_random', 'cv_flags'] as $what) {
            ob_start();
            Bart::bartMachineCV($x, $y, $options, self::tuning($name, $what), ...$given, numThreads: 2, verbose: true);
            $said = preg_grep('/^  bartMachine CV/', explode("\n", ob_get_clean()));
            self::assertSame($texts["$name.$what"], implode("\n", $said));
        }

        $tests = ['x1' => [['x1'], 5, null], 'all' => [[], 5, null], 'stop' => [$name === 'mixed' ? ['x1'] : ['x1', 'x2'], 19, 0.15]]
            + ($name === 'mixed' ? ['linear' => [['x2'], 5, null], 'groups' => [['g'], 5, null]] : []);
        foreach ($tests as $what => [$covariates, $numPermutations, $stopAlpha]) {
            foreach ([1, 2] as $threads) {
                $t = Bart::covImportanceTest($x, $y, $options, $covariates, $numPermutations, ...$given, numThreads: $threads, stopAlpha: $stopAlpha);
                $this->same("test_$what.fit", [$t->fit]);
                $this->same("test_$what.permuted_fits", $t->permutedFits);
                $this->same("test_$what.p_value", [$t->pValue]);
                self::assertInstanceOf(Figure::class, Plots::covImportanceTestOrdinal($t));
            }
        }

        $model = Bart::bartMachineOrdinal($x, $y, self::LABELS, $options, $given['extendedOptions'], 2);
        foreach (['pd' => 'x1'] + ($name === 'mixed' ? ['pd_linear' => 'x2'] : []) as $what => $j) {
            $pd = $model->pdPlot($x, $j, $this->want["$what.values"], numThreads: 2);
            $this->same("$what.values", $pd->values);
            $this->same("$what.averages", array_merge(...array_map(self::numbers(...), array_values($pd->averages))));
            $this->same("$what.latent", self::numbers($pd->latent));
            self::assertSame(self::LABELS, array_keys($pd->averages));
            self::assertInstanceOf(Figure::class, $pd->figure);
            self::assertNull($model->pdPlot($x, $j, [0.5], plot: false)->figure);
        }
        try {
            $model->pdPlot($x, 'g', [0.5]);
            self::fail('a factor of the data is no feature');
        } catch (\InvalidArgumentException $e) {
            self::assertStringContainsString('no feature', $e->getMessage());
        }
        $model->close();
        try {
            $model->pdPlot($x, 'x1', [0.5]);
            self::fail('a closed model');
        } catch (ClosedModelException) {
        }

        foreach (['inclusion' => CountType::Splits, 'inclusion_trees' => CountType::Trees] as $what => $type) {
            $r = Bart::investigateVarImportance($x, $y, $options, 3, 5, $type, 2, ...$given);
            self::assertSame($features, $r->featureNames);
            $this->same($what, self::numbers($r->inclusion));
        }
        $r = Bart::interactionInvestigator($x, $y, $options, 3, 5, 2, ...$given);
        $this->same('interactions.mean', self::numbers($r->mean));
        $this->same('interactions.sd', self::numbers($r->sd));
        $s = Bart::varSelectionByPermute($x, $y, $options, 2, 19, 5, ...$given, numThreads: 2);
        $this->same('select.inclusion', $s->inclusion);
        $flags = static fn (array $rule): array => array_map(static fn (string $f): int => (int) in_array($f, $rule, true), $features);
        $this->same('select.chosen', [...$flags($s->local), ...$flags($s->globalMax), ...$flags($s->globalSe)]);
        $s = Bart::varSelectionByPermuteCv($x, $y, $options, 3, 2, 19, 5, ...$given, numTreesFinal: 10, numThreads: 2);
        $this->same('selection.error_by_method', self::numbers($s->errorByMethod));
        $this->same('selection.best_method', [array_search($s->bestMethod, ['local', 'global_max', 'global_se'], true)]);
        $this->same('selection.important_vars_cv', array_map(static fn (string $f): int => array_search($f, $features, true), $s->importantVars));

        self::assertSame([], array_keys(array_diff_key($this->want, $this->compared)), 'not compared');
    }

    public function testErrorsAndStopping(): void
    {
        $options = new Options(numTrees: 5, numBurnIn: 5, numSamples: 10, numChains: 1, seed: 1);
        $refused = static function (string $part, callable $call): void {
            try {
                $call();
                self::fail("not refused: $part");
            } catch (\InvalidArgumentException $e) {
                self::assertStringContainsString($part, $e->getMessage());
            }
        };
        [$x, $level, $ordinal] = [self::$x, self::$level, ['labels' => self::LABELS]];
        $refused('nu and q', static fn () => Bart::kFoldCv($x, $level, $options, ['nu' => [3.0]], ...$ordinal));
        $refused('not one of the labels', static fn () => Bart::kFoldCv($x, $level, $options, [], labels: ['low', 'mid', 'top']));
        $refused('rows', static fn () => Bart::kFoldCv($x, array_slice($level, 1), $options, [], ...$ordinal));
        $refused('array of labels', static fn () => Bart::covImportanceTest($x, Response::numeric(self::$y), $options, ['x1'], 3, ...$ordinal));
        $refused('k has no effect', static fn () => Bart::bartMachineCV($x, $level, $options, new CvOptions(kCvs: [1, 2]), extendedOptions: self::additions('cloglog'),
            labels: self::LABELS));
        $refused('ordinal', static fn () => Bart::kFoldCv($x, Response::classes(array_map(static fn (string $l): string => $l === 'low' ? 'low' : 'more', $level)), $options, [], lossFunction: 'rps'));
        $other = Bart::bartMachineExtended($x, self::$y, $options, self::additions('mixed'));
        $refused('ordinal', static fn () => $other->pdPlot($x, 'x1', [0.5]));
        $this->expectException(InterruptedException::class);
        Bart::covImportanceTest($x, $level, $options, ['x1'], 19, progress: static fn (): bool => false, labels: self::LABELS);
    }
}
