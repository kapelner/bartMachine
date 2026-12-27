<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\CountType;
use Kapelner\BartMachine\CvOptions;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\MulticlassModel;
use Kapelner\BartMachine\MulticlassOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\WrapperModel;
use Kapelner\BartMachine\WrapperOptions;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/**
 * The log-linear models (Murray 2021), counts and the multiclass method "logit", against what R gives (bindings/reference/log_linear,
 * make_log_linear_reference.R): the bytes of the files, every number exactly and R's texts.
 */
final class LogLinearTest extends TestCase
{
    private static function directory(string $name = 'log_linear'): string
    {
        return dirname(__DIR__, 2) . "/bindings/reference/$name";
    }

    /** @return array<string, list<string>> */
    private static function columns(string $name): array
    {
        $rows = array_map(static fn (string $line): array => explode(',', $line), file(self::directory($name) . '/data.csv', FILE_IGNORE_NEW_LINES));
        $names = array_shift($rows);
        return array_combine($names, array_map(static fn (int $j): array => array_column($rows, $j), array_keys($names)));
    }

    /** @return list<float> */
    private static function numbers(string $name): array
    {
        return array_map(floatval(...), self::columns('log_linear')[$name]);
    }

    /** The first rows of the covariates; with holes, x2 is missing in the rows 0, 3, 6, ... */
    private static function table(string $of, int $rows, bool $holes = false): DataTable
    {
        $d = self::columns($of);
        $x2 = array_map(static fn (string $v, int $i): float => $holes && $i % 3 === 0 ? NAN : (float) $v, $d['x2'], array_keys($d['x2']));
        return DataTable::builder()->numbers('x1', array_map(floatval(...), array_slice($d['x1'], 0, $rows)))->numbers('x2', array_slice($x2, 0, $rows))
            ->factor('g', array_slice($d['g'], 0, $rows), ['a', 'b', 'c'])->build();
    }

    private static function settings(mixed ...$more): Options
    {
        return new Options(...['numTrees' => 10, 'numBurnIn' => 50, 'numSamples' => 100, 'numChains' => 2, 'seed' => 7, ...$more]);
    }

    private static function text(string $name): string
    {
        return rtrim(implode("\n", StudiesTest::textsOf(self::directory() . '/messages.txt')[$name]), "\n");
    }

    private static function sameText(string $name, string $text): void
    {
        self::assertSame(self::text($name), rtrim(preg_replace('/built in [0-9.]+ secs/', 'built in <time> secs', $text), "\n"));
    }

    /** Every result "$prefix<what>" of the reference is $got(what). */
    private static function same(array $want, string $prefix, callable $got): void
    {
        $names = array_filter(array_keys($want), static fn (string $n): bool => str_starts_with($n, $prefix));
        self::assertNotEmpty($names);
        foreach ($names as $name) {
            NodesTest::same($want, $name, $got(substr($name, strlen($prefix))));
        }
    }

    public static function counts(): array
    {
        return ['poisson' => ['poisson'], 'negative_binomial' => ['negative_binomial'], 'poisson_missing' => ['poisson_missing']];
    }

    #[DataProvider('counts')]
    public function testCountsAreRs(string $name): void
    {
        $want = NodesTest::numbersOf(self::directory() . "/$name.txt");
        $file = self::directory() . "/$name.bart";
        $holes = $name === 'poisson_missing';
        $negativeBinomial = $name === 'negative_binomial';
        $exposure = $holes ? null : self::numbers('exposure');
        $options = $holes ? self::settings(useMissingData: true, missingIndicators: true, k: 3.0, covPriorVec: [1, 2, 1, 1, 1, 1], interactionConstraints: [['x1'], ['x2', 'g']])
            : self::settings();
        $own = $negativeBinomial ? new WrapperOptions(family: $name, exposure: $exposure, priorSd: 0.7, dispersionPrior: [4, 2], confLevel: 0.9) : new WrapperOptions(exposure: $exposure);
        $loaded = Bart::bartMachineLoad($file);
        self::assertInstanceOf(WrapperModel::class, $loaded);
        self::sameText("$name.loaded", $loaded->summary());
        self::assertCount(0, $loaded->fitResults());
        $models = [$loaded, unserialize(serialize($loaded))];
        foreach ([1, 4] as $threads) {
            $models[] = $model = Bart::bartMachineCount(self::table('log_linear', 80, $holes), self::numbers($negativeBinomial ? 'y_nb' : 'y_poisson'), $options, $own, $threads);
            self::sameText("$name.fit", $model->summary());
            $fitted = $model->fitResults();
            self::assertSame($negativeBinomial ? ['dispersion_trace'] : [], $fitted->names());
            if ($negativeBinomial) {
                self::assertSame([101, 2], $fitted->dims('dispersion_trace'));
                NodesTest::same($want, 'dispersion_trace', $fitted->values('dispersion_trace'));
            }
        }
        $first = self::table('log_linear', 10, $holes);
        foreach ($models as $model) {
            self::assertSame([ModelKind::Count, 'count', ['intensity' => 10]], [$model->kind, $model->kind->label(), $model->numTrees]);
            self::assertTrue(file_get_contents($file) === $model->toBytes());
            self::same($want, 'expected.', $model->predictCount($first, $holes ? null : array_slice($exposure, 0, 10), keepDraws: true, numThreads: 2)->values(...));
            $rates = $model->predictCount($first, confLevel: 0.8);
            self::assertNotContains('mean_draws', $rates->names());
            self::same($want, 'rates.', $rates->values(...));
            $summary = $model->summaryValues();
            self::same($want, 'summary.', static fn (string $what): array => $summary->values($what === 'n' ? 'num_rows' : $what));
            self::assertSame($negativeBinomial ? 1.0 : 0.0, $summary->scalar('negative_binomial'));
            self::assertSame($want['dispersion'] ?? [], $summary->values('dispersion'));
        }
    }

    public function testOneExposureStandsForAllRowsAndRefusals(): void
    {
        $model = Bart::bartMachineLoad(self::directory() . '/poisson.bart');
        $first = self::table('log_linear', 10);
        self::assertSame($model->predictCount($first, array_fill(0, 10, 10.0))->values('pi_upper'), $model->predictCount($first, 10)->values('pi_upper'));
        StudiesTest::refused('exposure must be positive', static fn () => $model->predictCount($first, 0));
        StudiesTest::refused('exposure', static fn () => $model->predictCount($first, [1, 2]));
        StudiesTest::refused('another kind', static fn () => $model->predictHurdle($first));
        $x = self::table('log_linear', 80);
        $y = self::numbers('y_poisson');
        $fit = static fn (array $y, array $options = [], array $own = [], ?DataTable $data = null, mixed ...$more): WrapperModel =>
            Bart::bartMachineCount($data ?? $x, $y, self::settings(...$options), new WrapperOptions(...$own), ...$more);
        StudiesTest::refused('whole numbers', static fn () => $fit(array_map(static fn (float $v): float => $v + 0.5, $y)));
        StudiesTest::refused('not negative', static fn () => $fit(array_map(static fn (float $v): float => -$v, $y)));
        StudiesTest::refused('All counts are 0', static fn () => $fit(array_fill(0, 80, 0)));
        StudiesTest::refused('rows', static fn () => $fit(array_slice($y, 1)));
        StudiesTest::refused('missing', static fn () => $fit($y, data: self::table('log_linear', 80, true)));
        StudiesTest::refused('exposure must be positive', static fn () => $fit($y, own: ['exposure' => array_fill(0, 80, -1)]));
        StudiesTest::refused('exposure', static fn () => $fit($y, own: ['exposure' => [1, 2]]));
        StudiesTest::refused('family', static fn () => $fit($y, own: ['family' => 'binomial']));
        StudiesTest::refused('prior_sd', static fn () => $fit($y, own: ['priorSd' => 0.0]));
        StudiesTest::refused('dispersion_prior', static fn () => $fit($y, own: ['dispersionPrior' => [0, 3]]));
        StudiesTest::refused('dispersionPrior', static fn () => $fit($y, own: ['dispersionPrior' => [1]]));
        StudiesTest::refused('does not support sample_k', static fn () => $fit($y, ['sampleK' => true]));
        StudiesTest::refused('does not support num_warm_start', static fn () => $fit($y, ['numWarmStart' => 5]));
        StudiesTest::refused('does not support dispersed_starts', static fn () => $fit($y, ['dispersedStarts' => true]));
        StudiesTest::refused('q is for the error variance', static fn () => $fit($y, ['q' => 0.99]));
        StudiesTest::refused('', static fn () => $fit($y, progress: static fn (float $share): bool => false), InterruptedException::class);
    }

    public function testLogitIsRs(): void
    {
        $want = NodesTest::numbersOf(self::directory() . '/logit.txt');
        $file = self::directory() . '/logit.bart';
        $y = self::columns('multiclass')['y'];
        [$x, $first] = [self::table('multiclass', count($y)), self::table('multiclass', 10)];
        $logit = new MulticlassOptions(multiclassMethod: 'logit');
        self::sameText('logit.messages', StudiesTest::printed(static fn () => Bart::bartMachineMulticlass($x, $y, self::settings(), $logit, 2, verbose: true))[0]);
        $loaded = Bart::bartMachineLoad($file);
        self::assertInstanceOf(MulticlassModel::class, $loaded);
        self::sameText('logit.loaded', $loaded->summary());
        $models = [$loaded];
        foreach ([1, 4] as $threads) {
            $models[] = $model = Bart::bartMachineMulticlass($x, $y, self::settings(), $logit, $threads);
            self::sameText('logit.fit', $model->summary());
            self::same($want, 'fit.', $model->fitResults()->values(...));
            $d = $model->bartMachineConvergenceDiagnostics($x, 5);
            self::sameText('logit.convergence', $d->text);
            self::same($want, 'convergence.', $d->values->values(...));
        }
        $flat = static fn (Matrix ...$all): array => array_values(unpack('d*', implode('', array_map(static fn (Matrix $m): string => $m->bytes(), $all))));
        foreach ($models as $model) {
            self::assertSame(['logit', 'multiclass_logit', 'logit'], [$model->method, Bart::kindOf($model->toBytes())->label(), $model->summaryValues()->multiclassMethod]);
            self::assertTrue(file_get_contents($file) === $model->toBytes());
            self::assertSame($want['probabilities.mean'], $flat($model->predict($first)));
            self::assertSame($want['probabilities.draws'], $flat(...array_values($model->bartMachineGetPosterior($first))));
            $ends = [];
            foreach ($model->calcCredibleIntervals($first, 0.95) as $i) {
                array_push($ends, ...$i->lower, ...$i->upper);
            }
            self::assertSame($want['credible_intervals'], $ends);
            foreach (['importance' => CountType::Splits, 'importance_trees' => CountType::Trees] as $name => $type) {
                $importance = $model->investigateVarImportance($type);
                self::assertSame([$want["$name.by_forest"], $want["$name.mean"], ['hi', 'lo', 'mid']], [$flat($importance->byForest), $importance->mean, $importance->forests]);
            }
            self::assertSame($want['pd.draws'], $flat(...array_values($model->pdPlot($x, 'x1', $want['pd.values'], plot: false)->averages)));
            self::same($want, 'errors.', $model->summaryValues($x, array_reverse($y))->values->values(...));
        }
        $t = MulticlassModel::covImportanceTest($x, Response::classes($y), self::settings(), $logit, ['g'], 7, 2);
        self::assertSame([$want['test_g.fit'], $want['test_g.permuted_fits'], $want['test_g.p_value']], [[$t->fit], $t->permutedFits, [$t->pValue]]);
    }

    public function testCrossValidationOfLogitIsRs(): void
    {
        $want = NodesTest::numbersOf(self::directory() . '/logit.txt');
        $y = self::columns('multiclass')['y'];
        $x = self::table('multiclass', count($y));
        $logit = new MulticlassOptions(multiclassMethod: 'logit');
        $cv = new CvOptions(numTreesCvs: [5, 10], foldsVec: array_map(static fn (float $f): int => (int) $f - 1, $want['cv.folds']));
        $fit = null;
        $said = StudiesTest::printed(static function () use (&$fit, $x, $y, $logit, $cv): void {
            $fit = Bart::bartMachineMulticlassCV($x, $y, self::settings(), $logit, $cv, 2, verbose: true);
        })[0];
        self::assertStringStartsWith(self::text('logit.cv'), $said);
        self::assertSame('logit', $fit->model->method);
        $k = array_values(array_unique($fit->cvStats->values('k')));
        sort($k);
        self::assertSame([1.0, 2.0, 3.5], $k);
        self::same($want, 'cv.', static fn (string $what): array => match ($what) {
            'folds' => array_map(static fn (int $f): float => $f + 1.0, $fit->folds),
            'mean' => StudiesTest::flat($fit->model->predict(self::table('multiclass', 10))),
            default => $fit->cvStats->values($what),
        });
        foreach (['sampleK' => [true, 'sample_k'], 'numWarmStart' => [5, 'num_warm_start'], 'dispersedStarts' => [true, 'dispersed_starts']] as $name => [$value, $said]) {
            StudiesTest::refused("does not support $said", static fn () => Bart::bartMachineMulticlass($x, $y, self::settings(...[$name => $value]), $logit));
            StudiesTest::refused("does not support $said", static fn () => Bart::bartMachineMulticlassCV($x, $y, self::settings(...[$name => $value]), $logit, $cv));
        }
        StudiesTest::refused('only', static fn () => Bart::bartMachineMulticlass($x, $y, self::settings(), new MulticlassOptions(multiclassMethod: 'logit', referenceClass: 'lo')));
        StudiesTest::refused('only', static fn () => Bart::bartMachineMulticlass($x, $y, self::settings(), new MulticlassOptions(multiclassMethod: 'logit', classOrder: ['lo', 'hi'])));
    }
}
