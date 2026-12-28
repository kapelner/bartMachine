<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedModel;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\ModelKind;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** The models of a quantile against bindings/reference/quantile (what R gives: make_quantile_reference.R): the same files, numbers and texts, fitted and loaded. */
final class QuantileTest extends TestCase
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
        self::$folder = "$reference/quantile";
        self::$options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $lines = array_map(static fn (string $l): array => explode(',', $l), file("$reference/wrappers/data.csv", FILE_IGNORE_NEW_LINES));
        $names = array_shift($lines);
        self::$columns = array_combine($names, array_map(static fn (int $j): array => array_column($lines, $j), array_keys($names)));
        self::$y = array_map(floatval(...), self::$columns['y']);
    }

    private static function table(array $rows, ?string $lastGroup = null): DataTable
    {
        $at = static fn (string $name): array => array_map(static fn (int $i): string => self::$columns[$name][$i], $rows);
        $g = $at('g');
        $g[count($g) - 1] = $lastGroup ?? end($g);
        return DataTable::fromColumns(['x1' => array_map(floatval(...), $at('x1')), 'x2' => array_map(floatval(...), $at('x2')), 'g' => $g]);
    }

    private static function everyRow(): DataTable
    {
        return self::table(array_keys(self::$y));
    }

    /** @return list<array{string, float, ?float}> */
    public static function models(): array
    {
        return [['upper', 0.8, null], ['upper_k2', 0.8, 2.0], ['mixed', 0.3, null]];
    }

    #[DataProvider('models')]
    public function testTheModelsAreRs(string $name, float $quantile, ?float $k): void
    {
        $want = NodesTest::numbersOf(self::$folder . "/$name.txt");
        $file = file_get_contents(self::$folder . "/$name.bart");
        $options = self::$options->with(quantile: $quantile, k: $k);
        $parts = $name === 'mixed' ? new ExtendedOptions(linearCovariates: ['x2'], randomIntercepts: 'g') : new ExtendedOptions();
        [$one, $fitted] = array_map(static fn (int $threads): ExtendedModel => Bart::bartMachineExtended(self::everyRow(), self::$y, $options, $parts, $threads), [1, 2]);
        self::assertTrue($file === $one->toBytes());
        $loaded = Bart::fromBytes($file);
        self::assertInstanceOf(ExtendedModel::class, $loaded);
        $errors = static fn (string $of): array => array_map(static fn (string $what): float => $want["$of.$what"][0], ['check_loss', 'PseudoR1', 'share_below']);
        foreach (['fit' => $fitted, 'loaded' => $loaded] as $state => $m) {
            self::assertTrue($file === $m->toBytes());
            self::assertSame([ModelKind::Quantile, $quantile], [$m->kind, $m->quantile]);
            $p = $m->predict(self::table([...range(0, 8), 0], $name === 'mixed' ? 'd' : null), 0.95, true, 2);
            foreach (['mean', 'lower', 'upper', 'draws'] as $what) {
                NodesTest::same($want, $what, $p->values($what));
            }
            self::assertFalse(isset($p['prediction_lower']) || isset($p['sd_mean']) || isset($p['sd_draws']));
            if ($name === 'mixed') {
                foreach (['beta', 'random_intercepts', 'tau_sq'] as $what) {
                    NodesTest::same($want, $what, $m->getLinearPart()->values($what));
                }
            }
            $masked = preg_replace('/built in [0-9.e-]+ secs on [0-9]+ cores?,/', 'built in <time> secs on 2 cores,', $m->summary());
            self::assertSame(StudiesTest::textsOf(self::$folder . '/messages.txt')["$name.$state"], explode("\n", preg_replace('/\n$/D', '', $masked)));
            $test = $m->bartPredictForTestData(self::everyRow(), array_reverse(self::$y), 2);
            NodesTest::same($want, 'test.y_hat', $test->yHat);
            NodesTest::same($want, 'test.e', $test->e);
            self::assertSame($errors('test'), [$test->errors->checkLoss, $test->errors->pseudoR1, $test->errors->shareBelow]);
            $values = $m->summaryValues()->values;
            $glance = $m->glance();
            foreach (['quantile', 'prior_k', 'sigsq_mean', ...($state === 'fit' ? ['check_loss', 'PseudoR1', 'share_below', 'rhat', 'sig_sq_est'] : [])] as $what) {
                NodesTest::same($want, "summary.$what", $values->values($what));
            }
            self::assertFalse(isset($values['rmse']));
            self::assertSame([null, null, null, $quantile], [$glance->sigma, $glance->rmse, $glance->rSquared, $glance->quantile]);
            self::assertSame($state === 'fit' ? [$want['glance.check_loss'][0], $want['glance.pseudo.r1'][0]] : [null, null], [$glance->checkLoss, $glance->pseudoR1]);
            $no = "does not support quantile models (this one was built with quantile = $quantile)";
            $trees = $m->trees();
            NodesTest::same($want, 'sigsqs', $trees->getSigsqs());
            StudiesTest::refused($no, static fn () => $trees->calcPredictionIntervals(self::everyRow()));
            StudiesTest::refused($no, static fn () => $m->checkAssumptionErrorNormality(false));
            StudiesTest::refused($no, static fn () => $m->summary(self::everyRow(), self::$y));
        }
        NodesTest::same($want, 'summary.check_loss', $fitted->fitResults()->values('check_loss'));
    }

    public function testTheCrossValidationGivesTheCheckLoss(): void
    {
        $want = NodesTest::numbersOf(self::$folder . '/cv.txt');
        $folds = array_map(static fn (int $i): int => $i % 3, array_keys(self::$y));
        foreach (['upper' => null, 'upper_k2' => 2.0] as $name => $k) {
            $cv = Bart::kFoldCv(self::everyRow(), self::$y, self::$options->with(quantile: 0.8, k: $k), [], numThreads: 2, foldsVec: $folds);
            NodesTest::same($want, "$name.y_hat", StudiesTest::flat($cv->predictions));
            [$e] = $cv->quantileErrors;
            self::assertSame([$want["$name.check_loss"], $want["$name.PseudoR1"], $want["$name.share_below"]], [[$e->checkLoss], [$e->pseudoR1], [$e->shareBelow]]);
            self::assertSame([$want["$name.check_loss"], null], [$cv->oosError, $cv->rmse]);
        }
    }

    public function testTheDefaultOfKAndWhatIsRefused(): void
    {
        $file = static fn (?float $k): string => Bart::bartMachineExtended(self::everyRow(), self::$y, self::$options->with(quantile: 0.8, k: $k), new ExtendedOptions())->toBytes();
        self::assertTrue($file(null) === $file(5.0) && $file(null) !== $file(2.0));
        $plain = static fn (?float $k): string => Bart::bartMachine(self::everyRow(), self::$y, self::$options->with(k: $k))->toBytes();
        self::assertTrue($plain(null) === $plain(2.0));

        $half = self::$options->with(quantile: 0.5);
        $fit = static fn (Options $o, ExtendedOptions $e = new ExtendedOptions(), Response|array|null $y = null) =>
            static fn () => Bart::bartMachineExtended(self::everyRow(), $y ?? self::$y, $o, $e);
        foreach ([0.0, 1.0, -0.1, 1.1] as $bad) {
            StudiesTest::refused('strictly between 0 and 1', $fit(self::$options->with(quantile: $bad)));
        }
        StudiesTest::refused('strictly between 0 and 1', static fn () => new Options(quantile: NAN));
        StudiesTest::refused('k must be positive', $fit($half->with(k: 0.0)));
        StudiesTest::refused('censored', $fit($half, new ExtendedOptions(censored: array_fill(0, count(self::$y), true))));
        StudiesTest::refused('heteroskedastic', $fit($half, new ExtendedOptions(heteroskedastic: true)));
        StudiesTest::refused('exp() of the predictions', $fit($half->with(responseTransform: ResponseTransform::Log)));
        StudiesTest::refused('num_warm_start', $fit($half->with(numWarmStart: 2)));
        StudiesTest::refused('must be numeric', $fit($half, y: Response::classes(self::$columns['event'])));
        StudiesTest::refused('bart_machine_extended', static fn () => Bart::bartMachine(self::everyRow(), self::$y, $half));
        StudiesTest::refused('check loss', static fn () => Bart::bartMachineCV(self::everyRow(), self::$y, $half));
        $model = $fit(self::$options, new ExtendedOptions(linearCovariates: ['x2']))();
        self::assertNull($model->quantile);
        StudiesTest::refused('for quantile models', static fn () => $model->bartPredictForTestData(self::everyRow(), self::$y), \LogicException::class);
    }
}
