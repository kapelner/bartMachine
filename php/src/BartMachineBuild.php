<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A model that the engine is building in the background, on threads of its own, made by Bart::bartMachine() and the other functions that build a model, bartMachineCV() among them,
 * with wait: false (R's wait = FALSE). It is no model yet: bartMachineWait() returns that. As a text it is what R prints of it.
 *
 * The build is given up when the object is destroyed, so also at the end of the script or of a request on a web server, or by close(); a model that it returned stays.
 */
final class BartMachineBuild
{
    /** @internal BART_OF_EXTENDED of bart.h */
    public const OF_EXTENDED = 1;

    private ?CData $build;
    private readonly FFI $ffi;
    /** Makes the model of the engine's build; null once that is done */
    private ?\Closure $complete;
    private Model|ExtendedModel|MulticlassModel|WrapperModel|BcfModel|CvFit|null $model = null;

    /**
     * @internal takes over a build of the engine
     * @param \Closure(CData): (Model|ExtendedModel|MulticlassModel|WrapperModel|BcfModel|CvFit) $complete
     */
    public function __construct(CData $build, \Closure $complete)
    {
        $this->ffi = Library::ffi();
        $this->build = $build;
        $this->complete = $complete;
    }

    /** @internal what wait: false cannot be used with */
    public static function check(?callable $progress, ?float $timeLimit): void
    {
        if ($progress !== null || $timeLimit !== null) {
            throw new \InvalidArgumentException('progress and timeLimit are for wait: true: use bartMachineProgress() and bartMachineStop() of the build instead');
        }
    }

    /**
     * What bart_build_$what() gives of a build that is done, a pointer to a bart_$type ($what itself if null), which the caller owns.
     *
     * @internal
     */
    public static function made(CData $build, string $what, ?string $type = null): CData
    {
        $ffi = Library::ffi();
        $out = $ffi->new('bart_' . ($type ?? $what) . '*');
        $function = "bart_build_$what";
        Native::check($ffi->$function($build, FFI::addr($out)));
        return $out;
    }

    private function handle(): CData
    {
        return $this->build ?? throw new \LogicException('the build is closed');
    }

    /** @return array{Results, array<string, list<string>>, string} the numbers of the engine, its texts by name, and R's text of both */
    private function now(bool $convergence, bool $withText, bool $whole): array
    {
        $ffi = $this->ffi;
        $out = $ffi->new('bart_results*');
        Native::check($convergence ? $ffi->bart_build_progress_convergence($this->handle(), FFI::addr($out)) : $ffi->bart_build_progress($this->handle(), FFI::addr($out)));
        $text = '';
        $texts = [];
        try {
            for ($i = 0, $count = $ffi->bart_results_count($out); $i < $count; $i++) {
                for ($j = 0, $n = $ffi->bart_results_num_texts($out, $i); $j < $n; $j++) {
                    $texts[(string) $ffi->bart_results_name($out, $i)][] = (string) $ffi->bart_results_text($out, $i, $j);
                }
            }
            if ($withText) {
                $text = Native::textOf(static fn (?CData $buffer, CData $size): int => $ffi->bart_build_text($out, (int) $whole, $buffer, $size));
            }
        } finally {
            $results = new Results($out);
        }
        return [$results, $texts, $text];
    }

    /**
     * How far the model is, and how well its chains agree so far (R's bart_machine_progress()).
     *
     * @param bool $verbose whether to also print it, as R does
     * @param bool $convergence whether to calculate the convergence and the sampling error, which can take a second or two when there are many draws: a loop that asks often turns it off.
     *     Only the models of bartMachine() for up to two classes, bartMachineExtended() and bartMachineOrdinal() have them. They only inform: a small R-hat does not prove convergence,
     *     and stopping when it looks good makes it too optimistic.
     */
    public function bartMachineProgress(bool $verbose = false, bool $convergence = true): BuildProgress
    {
        [$results, $texts, $text] = $this->now($convergence, $verbose, false);
        echo $text;
        return new BuildProgress($results, $texts);
    }

    /**
     * Ends the build early, and returns at once (R's bart_machine_stop()). bartMachineWait() then gives the model with the draws that were made after the burn-in, the same number
     * from every chain: the chains behind the furthest one first catch up with it, and the last ones that are less than half as far are left out. It is the model that a run with its seed,
     * chains and samples gives. A build that has ended stays as it is.
     *
     * The forests of all classes, of all types of event and of both parts of a hurdle model have the same draws after a stop. Causal effects need the propensity scores, and the model of a
     * cross-validation the best setting: a stop before these are complete leaves no model, and one after them only shortens the outcome model, or the last model.
     *
     * @param bool $verbose whether to print what R prints
     */
    public function bartMachineStop(bool $verbose = false): self
    {
        $wasRunning = $this->ffi->new('int32_t');
        Native::check($this->ffi->bart_build_stop($this->handle(), FFI::addr($wasRunning)));
        if ($verbose) {
            echo $this->ffi->bart_build_stop_text($wasRunning->cdata);
        }
        return $this;
    }

    /**
     * Waits until the model is built and returns it (R's bart_machine_wait()), the same object every time: what wait: true returns, a CvFit of a
     * cross-validation. With a seed it is the model that wait: true gives.
     *
     * @param ?float $timeLimit seconds after which the waiting ends with an InterruptedException; the build goes on
     * @throws BartException if the build failed, or was stopped before there was a model: before the burn-in was over, while propensity scores were estimated or during a
     *     cross-validation
     */
    public function bartMachineWait(?float $timeLimit = null): Model|ExtendedModel|MulticlassModel|WrapperModel|BcfModel|CvFit
    {
        if ($this->complete !== null) {
            if ($timeLimit !== null && !($timeLimit > 0)) {
                throw new \InvalidArgumentException('the time limit must be positive');
            }
            $done = $this->ffi->new('int32_t');
            Native::check($this->ffi->bart_build_wait($this->handle(), $timeLimit ?? -1.0, FFI::addr($done)));
            if ($done->cdata === 0) {
                throw new InterruptedException(sprintf('the time limit of %g seconds is over', $timeLimit));
            }
            $this->model = ($this->complete)($this->handle());
            $this->complete = null;
        }
        return $this->model;
    }

    /** Gives the build up, if it still runs, and frees it, without waiting for that. */
    public function close(): void
    {
        if ($this->build !== null) {
            $this->ffi->bart_build_free($this->build);
            $this->build = null;
        }
    }

    /** What R prints of the build: how far it is. */
    public function __toString(): string
    {
        return $this->build === null ? 'BartMachineBuild (closed)' : rtrim($this->now(true, true, true)[2]);
    }

    public function __destruct()
    {
        $this->close();
    }

    public function __serialize(): array
    {
        throw new \LogicException('a build cannot be serialized: the model that bartMachineWait() returns can');
    }

    public function __clone()
    {
        $this->build = null; // it is the other object's
        throw new \LogicException('a build cannot be cloned');
    }
}
