<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A model built on BART fits, as R's bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent() and
 * bart_machine_hurdle(): one class for the five kinds ($kind), whose methods for another kind throw an InvalidArgumentException with the engine's
 * message.
 *
 * Results are Results objects: named arrays, with R's names. summary() is what R's print() and $estimates show, fitResults() what only fitting
 * gives (none after loading). The model is saved as version 3 of the model file, which R's bart_machine_load() reads; Bart::load() reads any file.
 * Its memory is freed when the object is destroyed, or by close(). A $confLevel of null is that of the model ($this->confLevel).
 */
final class WrapperModel
{
    private ?CData $model;
    /** Kept so that the library outlives the model at the end of the script */
    private readonly FFI $ffi;
    public readonly ModelKind $kind;
    /** Whether the fits allow missing values (Options::$useMissingData) */
    public readonly bool $useMissingData;
    /** The number of posterior draws of every fit */
    public readonly int $numDraws;
    /** @var array<string, int> the number of trees of the forest of every role: "outcome", "propensity"; "event_1", ...; "intensity"; "zero",
     * "positive" */
    public readonly array $numTrees;
    /** @var list<string> the features of the covariates' model matrix, as Model::$featureNames */
    public readonly array $featureNames;
    /** @var list<TrainingColumn> the columns of the covariates that the model was built with, which new data need too */
    public readonly array $trainingColumns;
    /** The level of a binary response coded 1, if it was given (WrapperOptions::$eventLevel) */
    public readonly ?string $eventLevel;
    /** The probability of the intervals computed when the model was built, and the default of its predictions (R's conf_level) */
    public readonly float $confLevel;

    private function __construct(CData $model)
    {
        $this->ffi = $ffi = Library::ffi();
        $this->model = $model;
        $this->kind = ModelKind::of($ffi->bart_wrapper_kind($model));
        $this->useMissingData = $ffi->bart_wrapper_use_missing_data($model) !== 0;
        $this->numDraws = $ffi->bart_wrapper_num_samples($model);
        $trees = [];
        for ($r = 0, $k = $ffi->bart_wrapper_num_roles($model); $r < $k; $r++) {
            $trees[(string) $ffi->bart_wrapper_role($model, $r)] = $ffi->bart_wrapper_num_trees($model, $r);
        }
        $this->numTrees = $trees;
        $features = [];
        for ($j = 0, $p = $ffi->bart_wrapper_num_features($model); $j < $p; $j++) {
            $features[] = (string) $ffi->bart_wrapper_feature_name($model, $j);
        }
        $this->featureNames = $features;
        $columns = [];
        for ($j = 0, $p = $ffi->bart_wrapper_num_columns($model); $j < $p; $j++) {
            $levels = [];
            for ($l = 0, $k = $ffi->bart_wrapper_column_num_levels($model, $j); $l < $k; $l++) {
                $levels[] = (string) $ffi->bart_wrapper_column_level($model, $j, $l);
            }
            $columns[] = new TrainingColumn((string) $ffi->bart_wrapper_column_name($model, $j), $levels);
        }
        $this->trainingColumns = $columns;
        $level = $ffi->bart_wrapper_event_level($model);
        $this->eventLevel = $level === null ? null : (string) $level;
        $this->confLevel = $this->summary()->scalar('conf_level');
    }

    /** @return list<string> the roles of the forests, in order */
    public function roles(): array
    {
        return array_keys($this->numTrees);
    }

    /**
     * @param list<string> $added
     * @param callable(FFI, CData, CData, CData, ?CData, CData): int $call gets the library, the table, the options, the model's options, the
     *     progress function and where the model goes
     */
    private static function build(DataTable $covariates, int $numValues, ?Options $options, ?WrapperOptions $wrapperOptions, ?callable $progress,
        ?float $timeLimit, array $added, callable $call): self
    {
        if ($numValues !== $covariates->rows) {
            throw new \InvalidArgumentException("the response has $numValues values, the covariates {$covariates->rows} rows");
        }
        $ffi = Library::ffi();
        [$o, $keep] = ($options ?? new Options())->forCall($covariates, false, $added);
        [$w, $keepToo] = ($wrapperOptions ?? new WrapperOptions())->forCall();
        $out = $ffi->new('bart_wrapper*');
        $covariates->use(static fn (CData $table) => Native::run(static fn (?CData $callback): int =>
            $call($ffi, $table, FFI::addr($o), FFI::addr($w), $callback, FFI::addr($out)), $progress, $timeLimit));
        unset($keep, $keepToo);
        return new self($out);
    }

    /**
     * Causal effects of a binary treatment on a response (R's bart_machine_causal()): BART models of the outcome and, by default, of the propensity
     * score; the conditional effect of every row (CATE) and the average effects ATE, ATT and ATC.
     *
     * @param array<int|float> $treatment 0 or 1 per row
     * @param array<int|float> $y the response
     * @param ?Options $options the settings of the fits (classification is not one of them); null: the defaults
     * @param ?callable(float): mixed $progress is told the share of the work that is done; returning false stops the call
     * @param ?float $timeLimit seconds after which the call is stopped with an InterruptedException
     * @param bool $verbose has no effect: as in R, these models print nothing when they are built
     */
    public static function fitCausal(DataTable $covariates, array $treatment, array $y, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false): self
    {
        if (count($treatment) !== count($y)) {
            throw new \InvalidArgumentException('the treatment has ' . count($treatment) . ' values, the response ' . count($y));
        }
        $z = Native::doubles(array_values($treatment));
        $ys = Native::doubles(array_values($y));
        $wrapperOptions ??= new WrapperOptions();
        $added = $wrapperOptions->propensity === WrapperOptions::PROPENSITY_NONE ? ['treatment'] : ['treatment', 'propensity_score'];
        return self::build($covariates, count($y), $options, $wrapperOptions, $progress, $timeLimit, $added,
            static fn (FFI $ffi, CData $table, CData $o, CData $w, ?CData $callback, CData $out): int =>
                $ffi->bart_fit_causal($table, $z, $ys, $o, $w, Native::threads($numThreads), $callback, null, $out));
    }

    /**
     * Survival (R's bart_machine_survival()): a discrete-time BART model of the hazard on a grid of times.
     *
     * @param array<int|float> $time the positive time of every row
     * @param array<int> $event 1 for an event, 0 for censoring, per row
     * @param ?callable(float): mixed $progress as for fitCausal()
     * @param bool $verbose as for fitCausal()
     */
    public static function fitSurvival(DataTable $covariates, array $time, array $event, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false): self
    {
        foreach ($event as $e) {
            if ($e !== 0 && $e !== 1) {
                throw new \InvalidArgumentException('the events of survival are 0 (censored) or 1; use fitCompetingRisks() for more types');
            }
        }
        return self::fitEvents($covariates, $time, $event, $options, $wrapperOptions, $numThreads, $progress, $timeLimit);
    }

    /**
     * Competing risks (R's bart_machine_competing_risks()): a discrete-time BART model of the cause-specific hazards on a grid of times.
     *
     * @param array<int|float> $time the positive time of every row
     * @param array<int> $event the type of event, 1, 2, ..., or 0 for censoring, per row; at least two types
     * @param ?callable(float): mixed $progress as for fitCausal()
     * @param bool $verbose as for fitCausal()
     */
    public static function fitCompetingRisks(DataTable $covariates, array $time, array $event, ?Options $options = null,
        ?WrapperOptions $wrapperOptions = null, int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false): self
    {
        if ($event === [] || max($event) < 2) {
            throw new \InvalidArgumentException('competing risks need at least two types of event (codes 1, 2, ...); use fitSurvival() for one');
        }
        return self::fitEvents($covariates, $time, $event, $options, $wrapperOptions, $numThreads, $progress, $timeLimit);
    }

    private static function fitEvents(DataTable $covariates, array $time, array $event, ?Options $options, ?WrapperOptions $wrapperOptions,
        int $numThreads, ?callable $progress, ?float $timeLimit): self
    {
        if (count($time) !== count($event)) {
            throw new \InvalidArgumentException('the times have ' . count($time) . ' values, the events ' . count($event));
        }
        foreach ($event as $e) {
            if (!is_int($e)) {
                throw new \InvalidArgumentException('the events must be integers');
            }
        }
        $t = Native::doubles(array_values($time));
        $e = Native::ints(array_values($event));
        return self::build($covariates, count($time), $options, $wrapperOptions, $progress, $timeLimit, ['time'],
            static fn (FFI $ffi, CData $table, CData $o, CData $w, ?CData $callback, CData $out): int =>
                $ffi->bart_fit_events($table, $t, $e, $o, $w, Native::threads($numThreads), $callback, null, $out));
    }

    /**
     * Recurrent events (R's bart_machine_recurrent()): a BART model of the intensity of events given the history of each subject.
     *
     * @param array<array<int|float>> $eventTimes the times of the events of every subject (a row of the covariates), increasing and not after its
     *     end time; an empty array for none
     * @param array<int|float> $endTime the end of the observation of every subject
     * @param ?callable(float): mixed $progress as for fitCausal()
     * @param bool $verbose as for fitCausal()
     */
    public static function fitRecurrent(DataTable $covariates, array $eventTimes, array $endTime, ?Options $options = null,
        ?WrapperOptions $wrapperOptions = null, int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false): self
    {
        if (count($eventTimes) !== count($endTime)) {
            throw new \InvalidArgumentException('there are ' . count($eventTimes) . ' histories and ' . count($endTime) . ' end times');
        }
        [$offsets, $times] = self::histories($eventTimes);
        $end = Native::doubles(array_values($endTime));
        return self::build($covariates, count($endTime), $options, $wrapperOptions, $progress, $timeLimit, ['time', 'num_previous', 'time_since'],
            static fn (FFI $ffi, CData $table, CData $o, CData $w, ?CData $callback, CData $out): int =>
                $ffi->bart_fit_recurrent($table, $offsets, $times, $end, $o, $w, Native::threads($numThreads), $callback, null, $out));
    }

    /**
     * A hurdle model (R's bart_machine_hurdle()) of a response that is zero or positive: a BART model of whether it is zero and one of its positive
     * values.
     *
     * @param array<int|float> $y the response, not negative, with zeros and at least 5 positive values
     * @param ?callable(float): mixed $progress as for fitCausal()
     * @param bool $verbose as for fitCausal()
     */
    public static function fitHurdle(DataTable $covariates, array $y, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false): self
    {
        $ys = Native::doubles(array_values($y));
        return self::build($covariates, count($y), $options, $wrapperOptions, $progress, $timeLimit, [],
            static fn (FFI $ffi, CData $table, CData $o, CData $w, ?CData $callback, CData $out): int =>
                $ffi->bart_fit_hurdle($table, $ys, $o, $w, Native::threads($numThreads), $callback, null, $out));
    }

    /**
     * @param array<array<int|float>> $eventTimes
     * @return array{CData, CData} the offsets from 0 and all times, as the engine wants them
     */
    private static function histories(array $eventTimes): array
    {
        $offsets = [0];
        $all = [];
        foreach ($eventTimes as $history) {
            if (!is_array($history)) {
                throw new \InvalidArgumentException('the event times must be an array per subject');
            }
            array_push($all, ...array_values($history));
            $offsets[] = count($all);
        }
        return [Native::ints($offsets), Native::doubles($all)];
    }

    /** Reads a model built on the fits that this or any other package of bartMachine's engine, or R's bart_machine_save(), saved. */
    public static function load(string $file): self
    {
        $bytes = @file_get_contents($file);
        if ($bytes === false) {
            throw new BartException("cannot read the file $file");
        }
        return self::fromBytes($bytes);
    }

    /** Reads a model from the bytes that toBytes() gives. */
    public static function fromBytes(string $bytes): self
    {
        $ffi = Library::ffi();
        $out = $ffi->new('bart_wrapper*');
        $buffer = $ffi->new('unsigned char[' . max(1, strlen($bytes)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($buffer, $bytes, strlen($bytes));
        }
        Native::check($ffi->bart_wrapper_deserialize($buffer, strlen($bytes), FFI::addr($out)));
        return new self($out);
    }

    /** Saves the model (version 3 of the model file), which the packages of every language and R read. The training data are not kept. */
    public function save(string $file): void
    {
        if (@file_put_contents($file, $this->toBytes()) === false) {
            throw new BartException("cannot write the file $file");
        }
    }

    /** The content of the file that save() writes. */
    public function toBytes(): string
    {
        $model = $this->handle();
        $size = $this->ffi->new('size_t');
        Native::check($this->ffi->bart_wrapper_serialize($model, null, FFI::addr($size)));
        $buffer = $this->ffi->new('unsigned char[' . max(1, $size->cdata) . ']');
        Native::check($this->ffi->bart_wrapper_serialize($model, $buffer, FFI::addr($size)));
        return FFI::string($buffer, $size->cdata);
    }

    public function __serialize(): array
    {
        return ['model' => $this->toBytes()];
    }

    public function __unserialize(array $data): void
    {
        if (!is_string($data['model'] ?? null)) {
            throw new \InvalidArgumentException('this is not a serialized model');
        }
        $loaded = self::fromBytes($data['model']);
        foreach (get_object_vars($loaded) as $name => $value) {
            $this->$name = $value;
        }
        $loaded->model = null; // this object has it now
    }

    /**
     * What the model holds besides its forests: what R's print() and $estimates show. Causal effects: "estimates" (3 x 4: ATE, ATT, ATC by mean, sd,
     * lower, upper), "ate_draws", "att_draws", "atc_draws", the counts and the settings; survival, competing risks and recurrent events: "times",
     * the counts; hurdle: the counts and the settings. Every kind has "conf_level".
     */
    public function summary(): Results
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_wrapper_summary($model, $out));
    }

    /**
     * The text R's print() shows for the model (and summary() for a causal one), line for line, ending in a newline. summary() gives the numbers.
     */
    public function summaryText(): string
    {
        $model = $this->handle();
        return Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_wrapper_summary_text($model, $buffer, $size));
    }

    /**
     * What only fitting gives, at the training rows: causal "cate_draws", "cate_mean", ... and "flagged"; survival and the others the person-time
     * records ("record_subject", from 0, "record_time", the position in the grid of times, from 0, "record_y", ...). None after loading, and none
     * for a hurdle model.
     */
    public function fitResults(): Results
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_wrapper_fit_results($model, $out));
    }

    /**
     * R's tidy() of a causal model: the average effects ATE, ATT and ATC with their credible intervals.
     *
     * @param ?float $confLevel the probability of the intervals; null: the model's
     * @return list<AverageEffect>
     */
    public function tidy(?float $confLevel = null): array
    {
        $this->requireCausal();
        return AverageEffect::of($this->summary(), $confLevel ?? $this->confLevel);
    }

    /**
     * R's augment() of a causal model: the columns that it adds to the covariates, a value per training row, by R's names without the dot: treatment, fitted
     * (the mean under the treatment that the unit had), mu_0, mu_1, cate, cate_sd, cate_lower, cate_upper, flagged (1 without overlap). Only for a model that
     * was fitted in this script.
     *
     * @param array<int|float> $treatment the treatment that the model was fitted to, which it does not keep
     * @return array<string, list<float>>
     */
    public function augment(array $treatment): array
    {
        $this->requireCausal();
        return AverageEffect::augment($this->fitResults(), $treatment);
    }

    private function requireCausal(): void
    {
        if ($this->kind !== ModelKind::Causal) {
            throw new \InvalidArgumentException("only a causal model has average effects; this one is of kind {$this->kind->label()}");
        }
    }

    /**
     * Causal effects at new rows: "cate_draws" (rows x draws), "cate_mean", "cate_sd", "cate_lower", "cate_upper", "mu_0", "mu_1", "sd_0", "sd_1".
     *
     * @param ?array<int|float> $propensityScores the rows' propensity scores if the model was given scores, else null
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about columns and levels that the training data did not have
     */
    public function causalEffects(DataTable $covariates, ?array $propensityScores = null, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        $scores = $propensityScores === null ? null : Native::doubles(array_values($propensityScores));
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_causal_effects($model, $table, $scores, $confLevel, Native::threads($numThreads), $out));
    }

    /**
     * Survival and competing risks: the curves at new rows on the grid of times, the restricted mean survival time (RMST) and the median survival
     * time (INF where the curve does not reach 1/2), and their averages over the rows, as R's predict(): "times", "survival_mean" (times x rows),
     * ..., "rmst_mean", ... (names in bart.h).
     *
     * @param ?float $horizon the end of the RMST; null for the last time of the grid
     * @param bool $verbose as for causalEffects()
     */
    public function eventCurves(DataTable $covariates, ?float $horizon = null, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_event_curves($model, $table, $horizon ?? NAN, $confLevel, Native::threads($numThreads), $out));
    }

    /**
     * Survival and competing risks: the ratio of the average hazards of an event over two sets of rows at every time of the grid, and of their sums
     * (last): "mean", "median", "lower", "upper" (R's bart_machine_hazard_ratio()).
     *
     * @param int $event the type of event, from 1
     * @param bool $verbose as for causalEffects()
     */
    public function hazardRatio(DataTable $rows1, DataTable $rows0, int $event = 1, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($rows1, $verbose);
        $this->warn($rows0, $verbose);
        $confLevel ??= $this->confLevel;
        return $this->takeAt($rows1, $timeLimit, function (CData $model, CData $first, CData $out) use ($rows0, $event, $confLevel, $numThreads): int {
            $status = 0;
            $rows0->use(function (CData $second) use ($model, $first, $out, $event, $confLevel, $numThreads, &$status): void {
                $status = $this->ffi->bart_wrapper_hazard_ratio($model, $first, $second, $event, $confLevel, Native::threads($numThreads), $out);
            });
            return $status;
        });
    }

    /**
     * Recurrent events: the intensity and the expected number of events of new subjects with their histories: the records ("record_*";
     * "record_subject" and "record_time", the position in the grid of times, from 0),
     * "intensity_mean", ..., "cumulative_mean", ... per record, "expected_draws" (subjects x draws), "expected_mean", ... per subject.
     *
     * @param array<array<int|float>> $eventTimes the times of the events of every subject, as for fitting
     * @param array<int|float> $endTime the end of the observation of every subject
     * @param bool $verbose as for causalEffects()
     */
    public function recurrent(DataTable $covariates, array $eventTimes, array $endTime, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        if (count($eventTimes) !== $covariates->rows || count($endTime) !== $covariates->rows) {
            throw new \InvalidArgumentException('there must be a history and an end time per row of the covariates');
        }
        [$offsets, $times] = self::histories($eventTimes);
        $end = Native::doubles(array_values($endTime));
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_recurrent($model, $table, $offsets, $times, $end, $confLevel, Native::threads($numThreads), $out));
    }

    /**
     * Hurdle: the expected response at new rows ("mean", "sd", "lower", "upper"), the predictive interval ("pi_lower", "pi_upper"), "prob_zero",
     * "positive_mean", and with $keepDraws "mean_draws" and "predictive_draws" (rows x draws).
     *
     * @param ?int $seed the seed of the predictive draws; null for the model's (a fresh one if it has none)
     * @param bool $verbose as for causalEffects()
     */
    public function hurdle(DataTable $covariates, ?float $confLevel = null, ?int $seed = null, bool $keepDraws = false, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        $given = $seed === null ? null : Native::ints([$seed]);
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_hurdle($model, $table, $confLevel, $given, (int) $keepDraws, Native::threads($numThreads), $out));
    }

    private function warn(DataTable $covariates, bool $verbose): void
    {
        $model = $this->handle();
        if ($verbose) {
            $covariates->use(fn (CData $table) => Native::warning(true, fn (?CData $buffer, CData $size): int =>
                $this->ffi->bart_wrapper_new_data_warning($model, $table, $buffer, $size)));
        }
    }

    /** Frees the model's memory now. Afterwards its methods throw a ClosedModelException. */
    public function close(): void
    {
        if ($this->model !== null) {
            $this->ffi->bart_wrapper_free($this->model);
            $this->model = null;
        }
    }

    public function __destruct()
    {
        $this->close();
    }

    public function __clone()
    {
        $this->model = null; // it is the other object's
        throw new \LogicException('a model cannot be cloned: use unserialize(serialize($model))');
    }

    /** @internal */
    public function handle(): CData
    {
        return $this->model ?? throw new ClosedModelException('the model is closed');
    }

    /** @param callable(CData, CData): int $call gets the model and where the results go */
    private function take(callable $call): Results
    {
        $model = $this->handle();
        $out = $this->ffi->new('bart_results*');
        Native::check($call($model, FFI::addr($out)));
        // record_time: the C interface gives the position in the grid from 1; this package indexes from 0
        return (new Results($out))->shifted(-1, 'record_time');
    }

    /** @param callable(CData, CData, CData): int $call gets the model, the table and where the results go */
    private function takeAt(DataTable $covariates, ?float $timeLimit, callable $call): Results
    {
        $model = $this->handle();
        $out = $this->ffi->new('bart_results*');
        $covariates->use(static fn (CData $table) => Native::run(static fn (): int => $call($model, $table, FFI::addr($out)), null, $timeLimit, false));
        return (new Results($out))->shifted(-1, 'record_time');
    }
}
