<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use PHPUnit\Framework\TestCase;

/** summarize_posterior_via against what R gives (bindings/reference/posterior_summary, make_posterior_summary_reference.R). */
final class PosteriorSummaryTest extends TestCase
{
    private const VIA = ['mean', 'median', 'mode'];
    private const NO = 'is for regression: the predictions of this model are the posterior means of class probabilities';
    private static string $reference;
    /** @var array<string, list<float>> */
    private static array $want;
    /** @var list<string> */
    private static array $warnings;
    private static DataTable $x;
    /** @var list<float> */
    private static array $y;
    /** @var list<float> */
    private static array $time;

    public static function setUpBeforeClass(): void
    {
        self::$reference = dirname(__DIR__, 2) . '/bindings/reference';
        self::$want = NodesTest::numbersOf(self::$reference . '/posterior_summary/numbers.txt');
        self::$warnings = file(self::$reference . '/posterior_summary/warnings.txt', FILE_IGNORE_NEW_LINES);
        $lines = array_map(static fn (string $l): array => explode(',', $l), file(self::$reference . '/wrappers/data.csv', FILE_IGNORE_NEW_LINES));
        $at = array_flip(array_shift($lines));
        $numbers = static fn (string $name): array => array_map(floatval(...), array_column($lines, $at[$name]));
        self::$x = DataTable::fromColumns(['x1' => $numbers('x1'), 'x2' => $numbers('x2'), 'g' => array_column($lines, $at['g'])]);
        [self::$y, self::$time] = [$numbers('y'), $numbers('time')];
    }

    private static function load(string $file): object
    {
        return Bart::fromBytes(file_get_contents(self::$reference . "/$file"));
    }

    public function testAPlainModel(): void
    {
        $r = new Reference('regression');
        $model = self::load('regression/model.bart');
        foreach (self::VIA as $via) {
            NodesTest::same(self::$want, "regression.$via", $model->predict($r->data, 2, summarizePosteriorVia: $via));
            $e = $model->bartPredictForTestData($r->data, array_reverse(Reference::numbers($r->raw['y'])), numThreads: 2, summarizePosteriorVia: $via)->regressionErrors;
            self::assertSame([self::$want["test.$via.L1_err"][0], self::$want["test.$via.L2_err"][0], self::$want["test.$via.rmse"][0]], [$e->l1, $e->l2, $e->rmse]);
        }
        StudiesTest::refused('must be "mean", "median" or "mode"', static fn () => $model->predict($r->data, summarizePosteriorVia: 'average'));
    }

    public function testModelsWithAdditions(): void
    {
        $files = ['upper' => 'quantile/upper.bart', 'heteroskedastic' => 'extended/heteroskedastic.bart', 'of_log' => 'extended/of_log.bart', 'unreliable' => 'posterior_summary/unreliable.bart'];
        foreach ($files as $name => $file) {
            $model = self::load($file);
            foreach (self::VIA as $via) {
                $p = null;
                [, $warned] = StudiesTest::printed(static function () use (&$p, $model, $via): void {
                    $p = $model->predict(self::$x, numThreads: 2, verbose: true, summarizePosteriorVia: $via);
                });
                $bad = "$name $via" === 'unreliable mean';
                self::assertSame($bad ? [self::$warnings[0]] : [], $warned);
                NodesTest::same(self::$want, "$name.$via", $p->values('y_hat'));
                NodesTest::same(self::$want, "$name.mean", $p->values('mean'));
                if ($bad) {
                    NodesTest::same(self::$want, 'unreliable_means', $p->values('unreliable_means'));
                }
                if ($name === 'upper') {
                    $e = $model->bartPredictForTestData(self::$x, array_reverse(self::$y), 2, summarizePosteriorVia: $via)->errors;
                    self::assertSame(array_map(static fn (string $what): float => self::$want["test_upper.$via.$what"][0], ['check_loss', 'PseudoR1', 'share_below']),
                        [$e->checkLoss, $e->pseudoR1, $e->shareBelow]);
                }
            }
            if ($name === 'of_log' || $name === 'unreliable') { // the held-out RMSE is that of the means
                $warning = $name === 'unreliable' ? [self::$warnings[0]] : [];
                $s = null;
                [, $warned] = StudiesTest::printed(static function () use (&$s, $model): void {
                    $s = $model->summaryValues(self::$x, self::$time, 2, verbose: true);
                });
                self::assertSame([$warning, $name === 'unreliable' ? self::$want['unreliable_means'] : [0.0]], [$warned, $s->values->values('unreliable_means')]);
                [, $warned] = StudiesTest::printed(static function () use ($model): void {
                    $model->summary(self::$x, self::$time, 2, verbose: true);
                });
                self::assertSame($warning, $warned);
                [, $warned] = StudiesTest::printed(static function () use ($model): void {
                    $model->summary(self::$x, self::$time, 2);
                });
                self::assertSame([], $warned);
            }
        }
        StudiesTest::refused(self::NO, static fn () => self::load('extended/ordinal.bart')->predict(self::$x, summarizePosteriorVia: 'mode'));
    }

    public function testCrossValidation(): void
    {
        $folds = array_map(static fn (int $i): int => $i % 3, array_keys(self::$y));
        $options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7);
        $ofLog = $options->with(responseTransform: ResponseTransform::Log);
        $cases = [
            'cv' => [self::$y, $options, null],
            'cv_hetero' => [self::$y, $options, new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5)],
            'cv_log' => [self::$time, $ofLog, null],
            'cv_unreliable' => [self::$time, $ofLog, new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: 10.0)],
        ];
        foreach ($cases as $name => [$y, $o, $parts]) {
            foreach (self::VIA as $via) {
                $cv = null;
                [, $warned] = StudiesTest::printed(static function () use (&$cv, $y, $o, $parts, $folds, $via): void {
                    $cv = Bart::kFoldCv(self::$x, $y, $o, [], numThreads: 2, foldsVec: $folds, extendedOptions: $parts, summarizePosteriorVia: $via, verbose: true);
                });
                self::assertSame("$name $via" === 'cv_unreliable mean' ? [self::$warnings[1]] : [], $warned);
                NodesTest::same(self::$want, "$name.$via.y_hat", StudiesTest::flat($cv->predictions));
                self::assertSame(array_map(static fn (string $what): array => self::$want["$name.$via.$what"], ['L1_err', 'L2_err', 'rmse', 'PseudoRsq']),
                    [$cv->l1Err, $cv->l2Err, $cv->rmse, $cv->pseudoRsq]);
            }
        }
        $classes = Response::classes(array_map(static fn (int $i): string => $i % 2 === 0 ? 'a' : 'b', array_keys(self::$y)));
        StudiesTest::refused(self::NO, static fn () => Bart::kFoldCv(self::$x, $classes, $options, [], summarizePosteriorVia: 'median'));
    }
}
