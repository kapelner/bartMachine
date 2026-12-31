<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** How far a BartMachineBuild is: what R's bart_machine_progress() returns. */
final class BuildProgress
{
    /** @var list<int>|list<list<int>> how many iterations each chain has done, burn-in included; with several $models, a list per chain with a number for each of them */
    public readonly array $iterations;
    /** @var int|list<int> how many each will do; with several $models, a number for each of them */
    public readonly int|array $numIterations;
    /** The draws after the burn-in so far, of all chains; with several models those that all of them have, and for causal effects those of the outcome model */
    public readonly int $numSamplesCompleted;
    /** The draws that were asked for */
    public readonly int $numSamples;
    /** The share of the iterations that is done; with several models or a cross-validation, about the share of all the work */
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
    /**
     * @var ?list<string> the names of the models, if several belong together (propensity scores and outcome, types of event, the parts of a hurdle model, the binary models of
     *     the sequential multiclass method); else null
     */
    public readonly ?array $models;
    /** Of a cross-validation, about the share of it that is done: the iterations and the draws are those of the model after it. Else null */
    public readonly ?float $crossValidated;
    /** Null if it was not asked for, and for the kinds of model that do not show their draws */
    public readonly ?BuildConvergence $convergence;
    /** That of the mean prediction, as a share of the variance of the response; null where it is not known. It falls as chains or draws are added and is no sign of convergence */
    public readonly ?float $samplingError;

    /**
     * @param array<string, list<string>> $texts the entries that are texts
     * @internal
     */
    public function __construct(Results $results, array $texts)
    {
        $number = static fn (string $name): float => $results->values($name)[0];
        $known = static fn (string $name): ?float => !isset($results[$name]) || is_nan($number($name)) ? null : $number($name);
        $this->models = $texts['models'] ?? null;
        $iterations = $results->integers('iterations');
        $numIterations = $results->integers('num_iterations');
        if ($this->models === null) {
            $this->iterations = $iterations;
            $this->numIterations = $numIterations[0];
        } else { // column by column: the chains of the first model, of the second, ...
            $numChains = intdiv(count($iterations), count($this->models));
            $byChain = [];
            foreach ($iterations as $i => $done) {
                $byChain[$i % $numChains][] = $done;
            }
            $this->iterations = $byChain;
            $this->numIterations = $numIterations;
        }
        $this->numSamplesCompleted = (int) $number('num_samples_completed');
        $this->numSamples = (int) $number('num_samples');
        $this->progress = $number('progress');
        $this->done = $number('done') !== 0.0;
        $this->stopped = $number('stopped') !== 0.0;
        $this->failed = $number('failed') !== 0.0;
        $this->timeElapsedInMin = $number('time_elapsed_in_min');
        $this->timeRemainingEstimate = $known('time_remaining_estimate');
        $this->crossValidated = $known('cross_validated');
        $this->samplingError = $known('sampling_error');
        $this->convergence = isset($texts['convergence_quantity']) ? BuildConvergence::of($results, $texts) : null;
    }
}
