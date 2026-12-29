<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** How far a BartMachineBuild is: what R's bart_machine_progress() returns. */
final class BuildProgress
{
    /** @var list<int> how many iterations each chain has done, burn-in included */
    public readonly array $iterations;
    /** How many each will do */
    public readonly int $numIterations;
    /** The draws after the burn-in so far, of all chains */
    public readonly int $numSamplesCompleted;
    /** The draws that were asked for */
    public readonly int $numSamples;
    /** The share of the iterations that is done */
    public readonly float $progress;
    /** Whether nothing runs any more */
    public readonly bool $done;
    /** Whether bartMachineStop() ended the build */
    public readonly bool $stopped;
    /** Whether it ended by an error, which bartMachineWait() throws */
    public readonly bool $failed;
    public readonly float $timeElapsedInMin;
    /** In minutes; null before the first iteration, after a stop and when done */
    public readonly ?float $timeRemainingEstimate;

    /** @internal */
    public function __construct(Results $results)
    {
        $number = static fn (string $name): float => $results->values($name)[0];
        $this->iterations = $results->integers('iterations');
        $this->numIterations = (int) $number('num_iterations');
        $this->numSamplesCompleted = (int) $number('num_samples_completed');
        $this->numSamples = (int) $number('num_samples');
        $this->progress = $number('progress');
        $this->done = $number('done') !== 0.0;
        $this->stopped = $number('stopped') !== 0.0;
        $this->failed = $number('failed') !== 0.0;
        $this->timeElapsedInMin = $number('time_elapsed_in_min');
        $remaining = $number('time_remaining_estimate');
        $this->timeRemainingEstimate = is_nan($remaining) ? null : $remaining;
    }
}
