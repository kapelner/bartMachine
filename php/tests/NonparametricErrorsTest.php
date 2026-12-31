<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ErrorPrior;
use Kapelner\BartMachine\ExtendedModel;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use Kapelner\BartMachine\VarianceEstimate;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** Models with nonparametric errors against bindings/reference/dpm (make_dpm_reference.R): the same files, numbers and texts. */
final class NonparametricErrorsTest extends TestCase
{
    private static string $folder;
    private static Options $options;
    /** @var array<string, list<string>> */
    private static array $columns;
    /** @var list<float> */
    private static array $y;

    public static function setUpBeforeClass(): void
    {
        $reference = dirname(__DIR__, 2) . '/bindings/reference';
        self::$folder = "$reference/dpm";
        self::$options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7, nonparametricErrors: true);
        $lines = array_map(static fn (string $l): array => explode(',', $l), file("$reference/wrappers/data.csv", FILE_IGNORE_NEW_LINES));
        $names = array_shift($lines);
        self::$columns = array_combine($names, array_map(static fn (int $j): array => array_column($lines, $j), array_keys($names)));
        self::$y = array_map(floatval(...), self::$columns['y']);
    }

    /** The first rows; x2 is missing in every seventh row, if asked for. */
    private static function table(int $rows, bool $missing): DataTable
    {
        $first = static fn (string $name): array => array_slice(self::$columns[$name], 0, $rows);
        $x2 = array_map(floatval(...), $first('x2'));
        foreach (array_keys($x2) as $i) {
            $x2[$i] = $missing && $i % 7 === 2 ? NAN : $x2[$i];
        }
        return DataTable::fromColumns(['x1' => array_map(floatval(...), $first('x1')), 'x2' => $x2, 'g' => $first('g')]);
    }

    private static function fit(string $name, int $numThreads): ExtendedModel
    {
        [$options, $parts] = match ($name) {
            'plain' => [self::$options, new ExtendedOptions()],
            'linear' => [self::$options->with(errorPrior: new ErrorPrior(nu: 5, q: 0.9, meanScale: 5, concentration: 0.7)), new ExtendedOptions(linearCovariates: ['x2'])],
            'missing' => [self::$options->with(useMissingData: true, errorPrior: new ErrorPrior(maxClusters: 20, power: 0)), new ExtendedOptions()],
            'mean' => [self::$options->with(varianceEstimate: VarianceEstimate::Variance), new ExtendedOptions()],
        };
        return Bart::bartMachineExtended(self::table(count(self::$y), $name === 'missing'), self::$y, $options, $parts, $numThreads);
    }

    private static function sameText(string $name, string $text): void
    {
        $masked = preg_replace('/built in [0-9.e-]+ secs on [0-9]+ cores?,/', 'built in <time> secs on 2 cores,', $text);
        self::assertSame(rtrim(implode("\n", StudiesTest::textsOf(self::$folder . '/messages.txt')[$name]), "\n"), rtrim($masked, "\n"), $name);
    }

    public static function models(): array
    {
        return [['plain'], ['linear'], ['missing'], ['mean']];
    }

    #[DataProvider('models')]
    public function testTheModelsAreRs(string $name): void
    {
        $want = NodesTest::numbersOf(self::$folder . "/$name.txt");
        $file = file_get_contents(self::$folder . "/$name.bart");
        self::assertSame($file, self::fit($name, 1)->toBytes());
        $all = self::table(count(self::$y), $name === 'missing');
        $rows = self::table(9, $name === 'missing');
        $backwards = array_reverse(self::$y);
        $fitted = self::fit($name, 2);
        $loaded = Bart::fromBytes($file);
        self::assertInstanceOf(ExtendedModel::class, $loaded);
        foreach (['fit' => $fitted, 'loaded' => $loaded] as $state => $m) {
            self::assertSame($file, $m->toBytes());
            self::assertSame([ModelKind::NonparametricErrors, true, false], [$m->kind, $m->hasNonparametricErrors, $m->isHeteroskedastic]);
            $got = $m->predict($rows, 0.95, true, 2);
            foreach (['mean', 'lower', 'upper', 'draws', 'prediction_lower', 'prediction_upper'] as $what) {
                self::assertSame($want[$what], $got->values($what), $what);
            }
            $got = $m->predict($rows, 0.8);
            self::assertSame($want['prediction_80_lower'], $got->values('prediction_lower'));
            self::assertSame($want['prediction_80_upper'], $got->values('prediction_upper'));
            $density = $m->getErrorDensity(numThreads: 2);
            self::assertSame(['grid', 'density', 'intervals', 'density_posterior_samples', 'num_clusters', 'concentration'], $density->names());
            self::assertSame([201, 100], $density->dims('density_posterior_samples'));
            foreach (['grid', 'density', 'intervals', 'num_clusters', 'concentration'] as $what) {
                self::assertSame($want["density.$what"], $density->values($what), $what);
            }
            $density = $m->getErrorDensity([-1, -0.5, 0, 0.5, 1], 0.8);
            foreach (['density', 'intervals', 'density_posterior_samples'] as $what) {
                self::assertSame($want["density_at.$what"], $density->values($what), $what);
            }
            if (isset($want['beta'])) {
                self::assertSame($want['beta'], $m->getLinearPart()->values('beta'));
            }
            self::assertSame($want['sigsqs'], $m->trees()->getSigsqs());
            self::sameText("$name.$state", $m->summary());
            $errors = $m->summaryValues($all, $backwards)->values;
            foreach (['held_out_n', 'held_out_rmse', 'held_out_coverage'] as $what) {
                self::assertSame($want["errors.$what"], $errors->values($what), $what);
            }
        }
        if ($name === 'plain') {
            self::sameText('plain.held_out', $fitted->summary($all, $backwards));
        }
        $values = $fitted->summaryValues()->values;
        self::assertNotContains('normality_p_val', $values->names());
        foreach (['sigsq_mean', 'num_clusters_mean', 'rmse', 'rhat'] as $what) {
            self::assertSame($want["summary.$what"], $values->values($what), $what);
        }
        self::assertEqualsWithDelta($want['summary.zero_mean_p_val'][0], $values->values('zero_mean_p_val')[0], 1e-9); // R's own t-test
        self::sameText("$name.convergence", $fitted->bartMachineConvergenceDiagnostics($all)->text);
        self::refused('does not assume normal errors', static fn () => $fitted->checkAssumptionErrorNormality(false));
    }

    private static function refused(string $words, callable $call): void
    {
        try {
            $call();
        } catch (\InvalidArgumentException $e) {
            self::assertStringContainsString($words, $e->getMessage());
            return;
        }
        self::fail("not refused: $words");
    }

    public function testWhatIsRefused(): void
    {
        $data = self::table(count(self::$y), false);
        $fit = static fn (array $changes, ?ExtendedOptions $parts = null, Response|array|null $y = null): callable =>
            static fn () => Bart::bartMachineExtended($data, $y ?? self::$y, self::$options->with(...$changes), $parts ?? new ExtendedOptions());
        self::refused('heteroskedastic', $fit([], new ExtendedOptions(heteroskedastic: true)));
        self::refused('random_intercepts', $fit([], new ExtendedOptions(randomIntercepts: 'g')));
        self::refused('censored', $fit([], new ExtendedOptions(yUpper: self::$y)));
        self::refused('response_transform', $fit(['responseTransform' => ResponseTransform::Log], null, array_map(exp(...), self::$y)));
        self::refused('num_warm_start', $fit(['numWarmStart' => 2]));
        self::refused('numeric response', $fit([], null, Response::classes(array_map(static fn (float $v): string => $v > 1 ? 'a' : 'b', self::$y))));
        self::refused('above 2', $fit(['errorPrior' => new ErrorPrior(nu: 2)]));
        self::refused('max_clusters', $fit(['errorPrior' => new ErrorPrior(maxClusters: 1)]));
        self::refused('finite', static fn () => new ErrorPrior(q: NAN));
        $priorOnly = self::$options->with(nonparametricErrors: false, errorPrior: new ErrorPrior(nu: 5));
        self::refused('only used with', static fn () => Bart::bartMachine($data, self::$y, $priorOnly));
        self::refused('nonparametric_errors', static fn () => Bart::bartMachine($data, self::$y, self::$options));
        self::refused('nonparametric_errors', static fn () => Bart::kFoldCv($data, self::$y, self::$options, ['k' => [2.0]], 3));
        $other = Bart::fromBytes(file_get_contents(dirname(self::$folder) . '/extended/heteroskedastic.bart'));
        $model = Bart::fromBytes(file_get_contents(self::$folder . '/plain.bart'));
        self::assertFalse($other->hasNonparametricErrors);
        self::refused('not built with nonparametric_errors', static fn () => $other->getErrorDensity());
        self::refused('grid', static fn () => $model->getErrorDensity([]));
        self::refused('conf_level', static fn () => $model->getErrorDensity(confLevel: 1));
    }
}
