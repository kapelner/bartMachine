<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BartException;
use Kapelner\BartMachine\BartMachineBuild;
use Kapelner\BartMachine\BcfModel;
use Kapelner\BartMachine\BcfOptions;
use Kapelner\BartMachine\BuildProgress;
use Kapelner\BartMachine\CvFit;
use Kapelner\BartMachine\CvOptions;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedModel;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\MulticlassModel;
use Kapelner\BartMachine\MulticlassOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use Kapelner\BartMachine\Results;
use Kapelner\BartMachine\WrapperModel;
use Kapelner\BartMachine\WrapperOptions;
use PHPUnit\Framework\TestCase;

/**
 * wait: false of the models that have several forests or fits and of cross-validations (BackgroundTest has the others), and the convergence so far, as R's
 * test-background-models.R and test-background-cv.R
 */
final class BackgroundKindsTest extends TestCase
{
    /** Far more samples than any test waits for */
    private const LONG = 400_000;
    private const N = 120;
    private static DataTable $x;
    /** @var array<string, array<mixed>> the responses by name */
    private static array $of;
    private static Options $options;
    /** @var array<string, \Closure> by kind: the fit with the options and the arguments that follow */
    private static array $kinds;
    /** @var array<string, \Closure> those that estimate propensity scores first; their second argument is given scores or null */
    private static array $withScores;

    public static function setUpBeforeClass(): void
    {
        // numbers between 0 and 1 that look random
        $parts = static fn (float $seed): array => array_map(static function (int $i) use ($seed): float {
            $v = sin($i * 12.9898 + $seed * 78.233) * 43758.5453;
            return $v - floor($v);
        }, range(1, self::N));
        [$a, $b, $c, $d, $e, $f, $g] = array_map($parts, range(1, 7));
        self::$x = $x = DataTable::fromColumns(['a' => $a, 'b' => $b, 'c' => $c]);
        $y = array_map(static fn (float $a, float $d): float => 5 * $a + $d - 0.5, $a, $d);
        $classes = array_map(static fn (float $y, float $e): string => ($v = $y + 3 * ($e - 0.5)) < 1.5 ? 'a' : ($v < 3.5 ? 'b' : 'c'), $y, $e);
        $treatment = array_map(static fn (float $e, float $b): int => $e < 0.3 + 0.4 * $b ? 1 : 0, $e, $b);
        $times = array_map(static fn (float $f): float => floor(4 * $f) + 1, $f);
        $histories = array_map(static fn (float $t): array => $t > 2 ? [1.0, 2.0] : [], $times);
        $event = array_map(static fn (float $e): int => $e < 0.7 ? 1 : 0, $e);
        $types = array_map(static fn (float $c): int => (int) (3 * $c), $c);
        $hurdle = array_map(static fn (string $k, float $y): float => $k === 'a' ? 0.0 : abs($y) + 0.1, $classes, $y);
        $counts = array_map(static fn (float $a, float $g): float => floor(2 * $g * exp($a)), $a, $g);
        self::$of = [
            'y' => $y, 'classes' => $classes, 'binary' => array_map(static fn (float $y): string => $y > 2.5 ? 'high' : 'low', $y),
            'varying' => array_map(static fn (float $a, float $d, float $b): float => 5 * $a + 4 * ($d - 0.5) * ($b > 0.5 ? 3 : 0.1), $a, $d, $b),
        ];
        self::$options = new Options(numTrees: 8, numBurnIn: 20, seed: 3);
        $negative = new WrapperOptions(family: 'negative_binomial');
        $none = new WrapperOptions(propensity: WrapperOptions::PROPENSITY_NONE);
        self::$kinds = [];
        foreach (['sequential', 'probit_independent', 'probit', 'logit'] as $method) {
            $m = new MulticlassOptions($method);
            self::$kinds[$method] = static fn (Options $o, mixed ...$more) => Bart::bartMachineMulticlass($x, $classes, $o, $m, 2, ...$more);
        }
        self::$kinds += [
            'survival' => static fn (Options $o, mixed ...$more) => Bart::bartMachineSurvival($x, $times, $event, $o, null, 2, ...$more),
            'competing_risks' => static fn (Options $o, mixed ...$more) => Bart::bartMachineCompetingRisks($x, $times, $types, $o, null, 2, ...$more),
            'recurrent' => static fn (Options $o, mixed ...$more) => Bart::bartMachineRecurrent($x, $histories, $times, $o, null, 2, ...$more),
            'hurdle' => static fn (Options $o, mixed ...$more) => Bart::bartMachineHurdle($x, $hurdle, $o, null, 2, ...$more),
            'count' => static fn (Options $o, mixed ...$more) => Bart::bartMachineCount($x, $counts, $o, $negative, 2, ...$more),
            'causal_without_scores' => static fn (Options $o, mixed ...$more) => Bart::bartMachineCausal($x, $treatment, $y, $o, $none, 2, ...$more),
        ];
        self::$withScores = [
            'causal' => static fn (Options $o, ?array $scores = null, mixed ...$more) =>
                Bart::bartMachineCausal($x, $treatment, $y, $o, new WrapperOptions(propensityScores: $scores), 2, ...$more),
            'bcf' => static fn (Options $o, ?array $scores = null, mixed ...$more) =>
                Bart::bartMachineBcf($x, $treatment, $y, $o, new BcfOptions(numEffectTrees: 5, propensity: $scores), 2, ...$more),
        ];
    }

    private static function options(int $numSamples, int $numChains = 1, int $numBurnIn = 20): Options
    {
        return self::$options->with(numSamples: $numSamples, numChains: $numChains, numBurnIn: $numBurnIn);
    }

    private static function until(BartMachineBuild $build, callable $reached): void
    {
        $end = microtime(true) + 60;
        while (!$reached($build->bartMachineProgress(convergence: false)) && microtime(true) < $end) {
            usleep(10000);
        }
    }

    private static function stoppedAfterSamples(BartMachineBuild $build): Model|ExtendedModel|MulticlassModel|WrapperModel|BcfModel|CvFit
    {
        self::until($build, static fn (BuildProgress $now): bool => $now->numSamplesCompleted >= 5);
        return $build->bartMachineStop()->bartMachineWait();
    }

    /** The same bits, as NAN is equal to nothing */
    private static function same(?Results $a, ?Results $b, string $what): void
    {
        self::assertSame($a?->names(), $b?->names(), $what);
        foreach ($a?->names() ?? [] as $name) {
            self::assertSame($a->dims($name), $b->dims($name), "$what: $name");
            self::assertTrue(pack('d*', ...$a->values($name)) === pack('d*', ...$b->values($name)), "$what: $name");
        }
    }

    private static function fails(string $class, string $part, callable $what, string $case = ''): void
    {
        try {
            $what();
        } catch (\Exception $e) {
            self::assertInstanceOf($class, $e, $case);
            self::assertStringContainsString($part, $e->getMessage(), $case);
            return;
        }
        self::fail("$case: no exception with \"$part\"");
    }

    private static function printed(callable $what): string
    {
        ob_start();
        $what();
        return (string) ob_get_clean();
    }

    public function testTheModelIsThatOfAFitThatWaits(): void
    {
        foreach ([...self::$kinds, ...self::$withScores] as $name => $fit) {
            foreach ([1, 2] as $chains) {
                $what = "$name, $chains chains";
                $o = self::options(31, $chains);
                $build = $fit($o, wait: false);
                self::assertInstanceOf(BartMachineBuild::class, $build, $what);
                $model = $build->bartMachineWait();
                self::assertSame($model, $build->bartMachineWait(), $what);
                $waited = $fit($o);
                self::assertInstanceOf($waited::class, $model, $what);
                self::assertTrue($waited->toBytes() === $model->toBytes(), $what);
                self::same($waited->fitResults(), $model->fitResults(), $what);
                $now = $build->bartMachineProgress();
                self::assertSame([1.0, 31, true, false, false], [$now->progress, $now->numSamplesCompleted, $now->done, $now->stopped, $now->failed], $what);
                self::assertSame([null, null, null], [$now->convergence, $now->samplingError, $now->crossValidated], $what);
            }
        }
        $build = Bart::bartMachine(self::$x, Response::classes(self::$of['classes']), self::options(10), 2, wait: false); // which chooses the class of the model
        self::assertInstanceOf(MulticlassModel::class, $build->bartMachineWait());
    }

    public function testAStoppedModelIsThatOfAShorterRun(): void
    {
        foreach (self::$kinds as $name => $fit) {
            foreach ([1, 2] as $chains) {
                $build = $fit(self::options(self::LONG, $chains), wait: false);
                $model = self::stoppedAfterSamples($build);
                self::assertTrue($model->numDraws >= 2 && $model->numDraws < self::LONG, $name);
                // a chain that had not begun is left out where the forests are updated in turn, and the file has no number of chains to ask for: both are tried
                $found = null;
                for ($k = 1; $k <= $chains && $found === null; $k++) {
                    $shorter = $fit(self::options($model->numDraws, $k));
                    $found = $shorter->toBytes() === $model->toBytes() ? $shorter : null;
                }
                self::assertNotNull($found, "$name, $chains chains");
                self::same($found->fitResults(), $model->fitResults(), $name);
                self::assertTrue($build->bartMachineProgress()->stopped);
            }
        }
        foreach (self::$withScores as $name => $fit) {
            // the propensity model of a Bayesian causal forest is short, that of the other model as long as its outcome model
            $model = self::stoppedAfterSamples($fit(self::options($name === 'causal' ? 20_000 : self::LONG), wait: false));
            self::assertGreaterThanOrEqual(5, $model->numDraws);
            $fitted = $model->fitResults();
            self::same($fitted, $fit(self::options($model->numDraws), $fitted->values('propensity'))->fitResults(), $name);
        }
    }

    public function testStoppedBeforeThereIsAModel(): void
    {
        foreach (self::$kinds as $name => $fit) {
            $build = $fit(self::options(10, 1, self::LONG), wait: false)->bartMachineStop();
            self::fails(BartException::class, 'burn-in', $build->bartMachineWait(...), $name);
            self::assertFalse($build->bartMachineProgress()->failed, $name);
        }
        foreach (self::$withScores as $name => $fit) {
            $build = $fit(self::options(self::LONG, 1, self::LONG), wait: false)->bartMachineStop();
            // the scores of a Bayesian causal forest are there soon: it can be in its burn-in already
            self::fails(BartException::class, $name === 'causal' ? 'propensity scores' : 'The build was stopped', $build->bartMachineWait(...), $name);
        }
        $build = self::$withScores['bcf'](self::options(10, 1, self::LONG), wait: false); // the scores are there, but the outcome model is in its burn-in
        self::until($build, static fn (BuildProgress $now): bool => $now->iterations[0][1] > 0);
        self::fails(BartException::class, 'burn-in', $build->bartMachineStop()->bartMachineWait(...));
    }

    public function testTheProgressOfSeveralForests(): void
    {
        $build = self::$kinds['competing_risks'](self::options(self::LONG, 2), wait: false);
        self::until($build, static fn (BuildProgress $now): bool => $now->numSamplesCompleted > 0);
        self::assertStringContainsString('% of the work', self::printed(static fn () => $build->bartMachineProgress(true)));
        $now = $build->bartMachineProgress();
        self::assertSame(['event_1', 'event_2'], $now->models);
        self::assertSame([2, 2, 2, 2], [count($now->iterations), count($now->iterations[0]), count($now->iterations[1]), count($now->numIterations)]);
        self::assertTrue($now->progress > 0 && $now->progress < 1 && $now->timeRemainingEstimate > 0);
        self::assertStringContainsString('background', (string) $build);
        $build = self::$withScores['causal'](self::options(self::LONG), wait: false);
        self::until($build, static fn (BuildProgress $now): bool => $now->iterations[0][0] > 100);
        $now = $build->bartMachineProgress();
        self::assertSame([['propensity', 'outcome'], 0], [$now->models, $now->numSamplesCompleted]);
        self::assertTrue($now->progress > 0 && $now->progress < 0.5);
        self::assertSame(['a vs later', 'b vs later'], self::$kinds['sequential'](self::options(10), wait: false)->bartMachineProgress()->models);
        self::assertSame(['zero', 'positive'], self::$kinds['hurdle'](self::options(10), wait: false)->bartMachineProgress()->models);
        $now = self::$kinds['probit'](self::options(10, 2), wait: false)->bartMachineProgress();
        self::assertSame([null, 2, 25], [$now->models, count($now->iterations), $now->numIterations]);
    }

    public function testForgottenBuildsAndMistakes(): void
    {
        $before = microtime(true);
        foreach ([...self::$kinds, ...self::$withScores] as $name => $fit) {
            $fit(self::options(self::LONG), wait: false); // destroyed at once
            self::fails(\InvalidArgumentException::class, 'progress', static fn () => $fit(self::options(10), progress: static fn (float $s) => true, wait: false), $name);
            self::fails(\InvalidArgumentException::class, 'timeLimit', static fn () => $fit(self::options(10), timeLimit: 5.0, wait: false), $name);
            self::fails(\InvalidArgumentException::class, 'num_trees', static fn () => $fit(self::options(10)->with(numTrees: 0), wait: false), $name);
        }
        self::assertLessThan(60, microtime(true) - $before);
        $few = [...array_fill(0, self::N - 2, 0.0), 1.0, 2.0]; // which the engine finds
        self::fails(\InvalidArgumentException::class, 'at least 5 positive', static fn () => Bart::bartMachineHurdle(self::$x, $few, wait: false));
        $y = self::$of['y'];
        self::fails(\InvalidArgumentException::class, 'k must be positive', static fn () => Bart::bartMachineCV(self::$x, $y, null, new CvOptions(kCvs: [-1.0]), wait: false));
        self::fails(\InvalidArgumentException::class, 'timeLimit', static fn () => Bart::bartMachineCV(self::$x, $y, timeLimit: 5.0, wait: false));
        self::fails(\InvalidArgumentException::class, 'grid only',
            static fn () => Bart::bartMachineMulticlassCV(self::$x, self::$of['classes'], null, null, new CvOptions(search: 'random'), wait: false));
    }

    /** The build must neither keep the program from ending nor use a library that is gone. */
    public function testTheEndOfAScriptWithARunningBuild(): void
    {
        $start = 'require ' . var_export(dirname(__DIR__) . '/vendor/autoload.php', true) . '; use Kapelner\BartMachine\{Bart, DataTable, Options};
            $a = range(1.0, 60.0);
            $build = Bart::bartMachineCausal(DataTable::fromColumns(["a" => $a]), array_map(fn ($v) => $v % 2, $a), $a, new Options(numSamples: 400000), wait: false);
            echo "started\n"; ';
        foreach (['' => 0, 'exit(3);' => 3, 'throw new Exception("end");' => 255, 'class Kept { static $build; } Kept::$build = $build;' => 0] as $end => $status) {
            $before = microtime(true);
            $process = proc_open([PHP_BINARY, '-d', 'ffi.enable=1', '-r', $start . $end], [1 => ['pipe', 'w'], 2 => ['pipe', 'w']], $pipes);
            $out = stream_get_contents($pipes[1]) . stream_get_contents($pipes[2]);
            self::assertSame($status, proc_close($process), "$end $out");
            self::assertStringStartsWith('started', $out, $end);
            self::assertLessThan(30, microtime(true) - $before, $end);
        }
    }

    public function testTheConvergenceSoFar(): void
    {
        $o = new Options(numTrees: 10, numBurnIn: 20, numSamples: 60, numChains: 2, seed: 3);
        $build = Bart::bartMachine(self::$x, self::$of['y'], $o, 2, wait: false);
        $model = $build->bartMachineWait();
        $out = self::printed(static fn () => $build->bartMachineProgress(true));
        self::assertStringContainsString('Split R-hat (ESS): f(x) ', $out);
        self::assertStringContainsString('Sampling error of the mean prediction: 0.', $out);
        $now = $build->bartMachineProgress();
        $seen = $now->convergence;
        self::assertSame(['f(x)', 'sigma^2'], $seen->diagnostics['quantity']);
        self::assertSame([null, 1, 50, 2, 30], [$seen->reason, $seen->every, $seen->numRows, $seen->numChains, $seen->numDrawsPerChain]);
        self::assertSame($model->summaryValues()->values->scalar('rhat'), $seen->diagnostics['rhat'][0]);
        self::assertGreaterThan(0, $now->samplingError);
        $now = $build->bartMachineProgress(convergence: false);
        self::assertSame([null, null], [$now->convergence, $now->samplingError]);

        $build = Bart::bartMachine(self::$x, self::$of['y'], $o->with(numBurnIn: self::LONG), 2, wait: false);
        $now = $build->bartMachineProgress();
        self::assertSame(['too few draws after the burn-in', null], [$now->convergence->reason, $now->samplingError]);
        self::assertStringContainsString('Split R-hat: not known (too few draws after the burn-in).', (string) $build);

        $build = Bart::bartMachineOrdinal(self::$x, self::$of['classes'], ['a', 'b', 'c'], $o, numThreads: 2, wait: false);
        $build->bartMachineWait();
        $now = $build->bartMachineProgress();
        self::assertSame([['f(x)'], null], [$now->convergence->diagnostics['quantity'], $now->samplingError]);
        self::assertStringNotContainsString('Sampling error', (string) $build);
    }

    /** @param array<string, mixed> $tries */
    private static function tries(array $tries = []): CvOptions
    {
        return new CvOptions(...[...['numTreesCvs' => [4, 8], 'kCvs' => [1, 2], 'kFolds' => 2], ...$tries]);
    }

    public function testACrossValidationGivesWhatOneThatWaitsGives(): void
    {
        ['y' => $y, 'varying' => $varying, 'classes' => $classes] = self::$of;
        $binary = Response::classes(self::$of['binary']);
        $o = self::options(30);
        $cv = static fn (mixed $response, array $tries = [], mixed ...$more): \Closure =>
            static fn (bool $wait) => Bart::bartMachineCV(self::$x, $response, $o, self::tries($tries), 2, ...[...$more, 'wait' => $wait]);
        $log = static fn (array $tries = []): \Closure => static fn (bool $wait) => Bart::bartMachineExtendedCV(self::$x, array_map(static fn (float $v): float => exp($v / 5), $y),
            $o->with(responseTransform: ResponseTransform::Log), self::tries($tries), 2, wait: $wait);
        $either = ['heteroskedasticCvs' => [false, true]];
        $random = ['search' => 'random', 'searchBudget' => 3];
        $cases = [
            'regression' => $cv($y), 'flags' => $cv($y, ['shareModels' => false, 'numCutsCvs' => [0, 5], 'sparseCvs' => [true, false]]),
            'sample_k' => $cv($y, ['sampleKCvs' => [false, true]]), 'random' => $cv($y, [...$random, 'alphaCvs' => [0.5, 0.95]]),
            'halving' => $cv($y, ['search' => 'halving', 'searchBudget' => 3]), 'bayesopt' => $cv($y, ['search' => 'bayesopt', 'searchBudget' => 4]),
            'log_density' => $cv($y, ['lossFunction' => 'log_density']), 'classification' => $cv($binary),
            'misclassification' => $cv($binary, ['lossFunction' => 'misclassification']), 'either kind, one noise' => $cv($y, $either),
            'either kind, two noises' => $cv($varying, $either),
            'heteroskedastic' => $cv($varying, extendedOptions: new ExtendedOptions(heteroskedastic: true, variancePriorSd: 0.4)),
            'log' => $log(), 'log of either kind' => $log($either), 'ordinal' => $cv($classes, labels: ['a', 'b', 'c']), 'ordinal, random' => $cv($classes, $random, labels: ['a', 'b', 'c']),
            'multiclass' => $cv(Response::classes($classes)),
            'sequential' => static fn (bool $wait) => Bart::bartMachineMulticlassCV(self::$x, $classes, $o, new MulticlassOptions('sequential'), self::tries(['lossFunction' => 'log']), 2,
                wait: $wait),
        ];
        foreach ($cases as $what => $case) {
            $build = $case(false);
            $fit = $build->bartMachineWait();
            self::assertInstanceOf(CvFit::class, $fit, $what);
            $waited = $case(true);
            self::same($waited->cvStats, $fit->cvStats, $what);
            self::same($waited->cvTrials, $fit->cvTrials, $what);
            self::assertSame($waited->folds, $fit->folds, $what);
            self::assertInstanceOf($waited->model::class, $fit->model, $what);
            self::assertTrue($waited->model->toBytes() === $fit->model->toBytes(), $what);
            $now = $build->bartMachineProgress();
            self::assertSame([1.0, 1.0, null, $now->numSamples], [$now->progress, $now->crossValidated, $now->convergence, $now->numSamplesCompleted], $what);
        }
    }

    public function testAStoppedCrossValidation(): void
    {
        ['y' => $y, 'varying' => $varying] = self::$of;
        $many = self::options(self::LONG);
        $build = null;
        $out = self::printed(static function () use ($y, $many, &$build): void {
            $build = Bart::bartMachineCV(self::$x, $y, $many, self::tries(), 2, verbose: true, wait: false);
        });
        self::assertSame("bartMachine cross-validates in the background...\n", $out);
        $now = $build->bartMachineProgress();
        self::assertTrue($now->crossValidated < 1 && $now->numSamplesCompleted === 0);
        self::fails(BartException::class, 'during the cross-validation', $build->bartMachineStop()->bartMachineWait(...));
        // whose kind of model is not known yet
        $build = Bart::bartMachineCV(self::$x, $y, $many, self::tries(['heteroskedasticCvs' => [false, true]]), 2, wait: false);
        self::fails(BartException::class, 'during the cross-validation', $build->bartMachineStop()->bartMachineWait(...));

        // few and short chains in the folds, so that the last model is the long one
        $short = self::tries(['cvChainShare' => 0.0001]);
        $fit = self::stoppedAfterSamples(Bart::bartMachineCV(self::$x, $y, $many, $short, 2, wait: false));
        self::assertTrue($fit->model->numDraws >= 5 && $fit->model->numDraws < self::LONG);
        self::assertCount(12, $fit->cvStats['k']);
        $best = self::options($fit->model->numDraws)->withBest($fit->cvStats, true);
        self::assertTrue($fit->model->toBytes() === Bart::bartMachine(self::$x, $y, $best, 2)->toBytes());
        $parts = new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5);
        $fit = self::stoppedAfterSamples(Bart::bartMachineCV(self::$x, $varying, $many, $short, 2, extendedOptions: $parts, wait: false));
        self::assertCount(4, $fit->cvStats['k']);
        $best = self::options($fit->model->numDraws)->withBest($fit->cvStats, true);
        self::assertTrue($fit->model->toBytes() === Bart::bartMachineExtended(self::$x, $varying, $best, $parts, 2)->toBytes());
    }
}
