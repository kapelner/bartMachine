<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BartException;
use Kapelner\BartMachine\BartMachineBuild;
use Kapelner\BartMachine\BuildProgress;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use PHPUnit\Framework\TestCase;

/** Models that are built in the background: wait: false and BartMachineBuild. */
final class BackgroundTest extends TestCase
{
    /** Far more samples than any test waits for */
    private const LONG = 2_000_000;
    private const LEVELS = ['low', 'mid', 'high'];
    private static DataTable $x;
    /** @var list<float> */
    private static array $y;
    private static Options $options;

    public static function setUpBeforeClass(): void
    {
        $part = static fn (int $i, float $by): float => fmod($i * $by, 1);
        $a = array_map(static fn (int $i): float => $part($i, 0.6180339887), range(1, 120));
        $b = array_map(static fn (int $i): float => $part($i, 0.7548776662), range(1, 120));
        self::$x = DataTable::fromColumns(['a' => $a, 'b' => $b]);
        self::$y = array_map(static fn (int $i): float => 1 + 5 * $a[$i - 1] + $part($i, 0.5698402910), range(1, 120));
        self::$options = new Options(numTrees: 10, numBurnIn: 20, numSamples: 40, numChains: 2, seed: 3);
    }

    /** @return list<string> */
    private static function ordinal(): array
    {
        return array_map(static fn (float $v): string => $v < 3 ? 'low' : ($v < 5 ? 'mid' : 'high'), self::$y);
    }

    private static function untilSamples(BartMachineBuild $build): BuildProgress
    {
        $end = microtime(true) + 60;
        while (($now = $build->bartMachineProgress(convergence: false))->numSamplesCompleted < 5 && microtime(true) < $end) {
            usleep(10000);
        }
        return $now;
    }

    private static function printed(callable $what): string
    {
        ob_start();
        $what();
        return (string) ob_get_clean();
    }

    public function testTheModelIsThatOfAFitThatWaits(): void
    {
        $classes = Response::classes(array_map(static fn (float $v): string => $v > 4 ? 'high' : 'low', self::$y));
        $fit = static fn (mixed $y, Options $o): \Closure => static fn (bool $wait) => Bart::bartMachine(self::$x, $y, $o, 2, wait: $wait);
        $extended = static fn (Options $o, ExtendedOptions $e): \Closure => static fn (bool $wait) => Bart::bartMachineExtended(self::$x, self::$y, $o, $e, 2, wait: $wait);
        $none = new ExtendedOptions();
        $o = self::$options;
        $cases = [
            $fit(self::$y, $o), $fit(self::$y, $o->with(thin: 2)), $fit($classes, $o), $extended($o, new ExtendedOptions(heteroskedastic: true)),
            $extended($o, new ExtendedOptions(linearCovariates: ['b'])), $extended($o, new ExtendedOptions(censored: array_map(static fn (float $v): bool => $v > 5, self::$y))),
            $extended($o->with(quantile: 0.8), $none), $extended($o->with(nonparametricErrors: true), $none),
            $extended($o->with(responseTransform: ResponseTransform::Log), $none),
            static fn (bool $wait) => Bart::bartMachineOrdinal(self::$x, self::ordinal(), self::LEVELS, $o, numThreads: 2, wait: $wait),
        ];
        foreach ($cases as $i => $case) {
            $build = $case(false);
            self::assertInstanceOf(BartMachineBuild::class, $build);
            $model = $build->bartMachineWait();
            $waited = $case(true);
            self::assertInstanceOf($waited::class, $model);
            self::assertTrue($waited->toBytes() === $model->toBytes(), "case $i");
            self::assertSame($model, $build->bartMachineWait());
            $now = $build->bartMachineProgress();
            self::assertTrue($now->done && !$now->stopped && !$now->failed && $now->timeRemainingEstimate === null);
            self::assertSame([1.0, 40], [$now->progress, $now->numSamplesCompleted]);
        }
    }

    public function testAStoppedModelIsThatOfAShorterRun(): void
    {
        foreach ([1, 3] as $thin) {
            $one = self::$options->with(thin: $thin, numChains: 1);
            $build = Bart::bartMachine(self::$x, self::$y, $one->with(numSamples: self::LONG), wait: false);
            $now = self::untilSamples($build);
            self::assertTrue(!$now->done && !$now->stopped && $now->progress > 0 && $now->progress < 1 && $now->timeRemainingEstimate > 0);
            self::assertSame([1, self::LONG], [count($now->iterations), $now->numSamples]);
            self::assertStringContainsString('draws after the burn-in', self::printed(static fn () => $build->bartMachineProgress(true)));
            self::assertStringContainsString('bart_machine_wait() returns the model', (string) $build);
            self::assertStringStartsWith('Stopping', self::printed(static fn () => $build->bartMachineStop(true)));
            $model = $build->bartMachineWait();
            self::assertGreaterThanOrEqual(5, $model->numDraws);
            self::assertLessThan(self::LONG, $model->numDraws);
            self::assertTrue($model->toBytes() === Bart::bartMachine(self::$x, self::$y, $one->with(numSamples: $model->numDraws))->toBytes());
            self::assertTrue($build->bartMachineProgress()->stopped);
            self::assertStringStartsWith('Nothing to stop', self::printed(static fn () => $build->bartMachineStop(true)));
        }
        $build = Bart::bartMachine(self::$x, self::$y, self::$options->with(numBurnIn: self::LONG), wait: false)->bartMachineStop();
        $this->expectException(BartException::class);
        $this->expectExceptionMessage('burn-in');
        $build->bartMachineWait();
    }

    public function testABuildThatIsWatchedIsThatOfAFit(): void
    {
        $classes = Response::classes(array_map(static fn (float $v): string => $v > 4 ? 'high' : 'low', self::$y));
        $o = self::$options->with(numSamples: 300);
        $noise = new ExtendedOptions(heteroskedastic: true);
        $cases = [
            'regression' => [true, static fn (bool $wait) => Bart::bartMachine(self::$x, self::$y, $o, 2, wait: $wait)],
            'classes' => [false, static fn (bool $wait) => Bart::bartMachine(self::$x, $classes, $o, 2, wait: $wait)],
            'heteroskedastic' => [false, static fn (bool $wait) => Bart::bartMachineExtended(self::$x, self::$y, $o, $noise, 2, wait: $wait)],
            'ordinal' => [false, static fn (bool $wait) => Bart::bartMachineOrdinal(self::$x, self::ordinal(), self::LEVELS, $o, numThreads: 2, wait: $wait)],
        ];
        foreach ($cases as $name => [$ofSigsq, $fit]) {
            $build = $fit(false);
            $seen = [];
            $last = $build->bartMachineWatch(0.1, static function (BuildProgress $now) use (&$seen): void { // the build may have ended before the first look
                $seen[] = $now;
            });
            self::assertSame([true, false, 300], [$last->done, $last->failed, $last->numSamplesCompleted], $name);
            self::assertSame($last, end($seen), $name);
            self::assertSame($ofSigsq ? ['chain', 'iteration', 'sigsq', 'num_leaves'] : ['chain', 'iteration', 'num_leaves'], array_keys($last->draws), $name);
            self::assertCount(2 * ($last->numIterations + 1), $last->draws['chain'], $name);
            self::assertSame([1, 0, 2, $last->numIterations], [$last->draws['chain'][0], $last->draws['iteration'][0], end($seen)->draws['chain'][$last->numIterations + 1],
                $last->draws['iteration'][$last->numIterations]], $name);
            $title = $ofSigsq ? 'Sigsq by MCMC Iteration' : 'Number of Leaves by MCMC Iteration';
            foreach ($seen as $now) {
                self::assertStringContainsString($title, $now->figure->json(), $name);
            }
            self::assertSame('PNG', substr($last->figure->png(400, 300), 1, 3), $name);
            self::assertTrue($fit(true)->toBytes() === $build->bartMachineWait()->toBytes(), $name);
            self::assertTrue($build->bartMachineWatch()->done, $name); // after the end: one look, whatever the delay
        }
    }

    public function testWatchingABuildThatRuns(): void
    {
        $build = Bart::bartMachine(self::$x, self::$y, self::$options->with(numSamples: self::LONG), wait: false);
        self::untilSamples($build);
        $calls = 0;
        $now = $build->bartMachineWatch(null, static function () use (&$calls): void {
            $calls++;
        });
        self::assertTrue($calls === 1 && !$now->done && $now->convergence !== null && count($now->draws['chain']) > 20);
        $now = $build->bartMachineProgress();
        self::assertTrue($now->draws === null && $now->figure === null);
        self::assertStringContainsString('draws after the burn-in', self::printed(static fn () => $build->bartMachineWatch(null, verbose: true)));
        $build->bartMachineWatch(0.1, static function () use (&$calls): bool { // false ends the watching
            return ++$calls < 4;
        });
        self::assertSame(4, $calls);
        $refused = [
            [\DomainException::class, 'enough', static fn () => $build->bartMachineWatch(onPlot: static fn () => throw new \DomainException('enough'))],
            [InterruptedException::class, '0.2 seconds', static fn () => $build->bartMachineWatch(60.0, timeLimit: 0.2)],
            [\InvalidArgumentException::class, 'timeDelayInSeconds', static fn () => $build->bartMachineWatch(0.05)],
            [\InvalidArgumentException::class, 'timeDelayInSeconds', static fn () => $build->bartMachineWatch(NAN)],
            [\InvalidArgumentException::class, 'There is nothing to plot: this kind of model does not show its draws while it is built.', // of several forests
                static fn () => Bart::bartMachine(self::$x, Response::classes(self::ordinal()), self::$options, 2, wait: false)->bartMachineWatch(null)],
        ];
        foreach ($refused as [$class, $part, $what]) {
            try {
                $what();
                self::fail("$part: no exception");
            } catch (\DomainException | \InvalidArgumentException | InterruptedException $e) {
                self::assertInstanceOf($class, $e);
                self::assertStringContainsString($part, $e->getMessage());
            }
        }
        $now = $build->bartMachineProgress();
        self::assertTrue(!$now->done && !$now->stopped); // the build goes on
        $small = Bart::bartMachine(self::$x, self::$y, self::$options, wait: false); // not the long one: after a stop the convergence is that of all its draws, which takes long
        $model = $small->bartMachineWait();
        self::assertTrue($model->sigsqRecord()->bytes() === pack('d*', ...$small->bartMachineWatch(null)->draws['sigsq']));
    }

    public function testWaitingClosingAndRefusals(): void
    {
        $many = self::$options->with(numSamples: self::LONG);
        $build = Bart::bartMachine(self::$x, self::$y, $many, wait: false);
        try {
            $build->bartMachineWait(0.05);
            self::fail('the waiting did not end');
        } catch (InterruptedException $e) {
            self::assertStringContainsString('0.05', $e->getMessage());
        }
        self::assertFalse($build->bartMachineProgress()->done);
        for ($i = 0; $i < 5; $i++) {
            Bart::bartMachine(self::$x, self::$y, $many, wait: false); // destroyed at once
        }
        $refused = [
            [\InvalidArgumentException::class, 'progress', static fn () => Bart::bartMachine(self::$x, self::$y, progress: static fn (float $s) => true, wait: false)],
            [\InvalidArgumentException::class, 'timeLimit', static fn () => Bart::bartMachine(self::$x, self::$y, timeLimit: 5.0, wait: false)],
            [\InvalidArgumentException::class, 'num_trees', static fn () => Bart::bartMachine(self::$x, self::$y, self::$options->with(numTrees: 0), wait: false)],
            [\LogicException::class, 'serialized', static fn () => serialize($build)],
        ];
        foreach ($refused as [$class, $part, $what]) {
            try {
                $what();
                self::fail("$part was accepted");
            } catch (\LogicException $e) { // InvalidArgumentException is one
                self::assertInstanceOf($class, $e);
                self::assertStringContainsString($part, $e->getMessage());
            }
        }
        $build->close();
        self::assertSame('BartMachineBuild (closed)', (string) $build);
        $this->expectExceptionMessage('the build is closed');
        $build->bartMachineProgress();
    }
}
