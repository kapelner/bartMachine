<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A model built on BART fits, as R's bart_machine_causal(), bart_machine_survival(), bart_machine_competing_risks(), bart_machine_recurrent(),
 * bart_machine_hurdle() and bart_machine_count(): one class for the six kinds ($kind), whose methods for another kind throw an InvalidArgumentException with the engine's
 * message.
 *
 * Results are Results objects: named arrays, with R's names. summaryValues() is what R's print() and $estimates show, fitResults() what only fitting
 * gives (none after loading). The model is saved as version 3 of the model file, which R's bart_machine_load() reads; Bart::bartMachineLoad() reads any file.
 * Its memory is freed when the object is destroyed, or by close(). A $confLevel of null is that of the model ($this->confLevel).
 */
final class WrapperModel
{
    use ModelChecks;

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
        $this->confLevel = $this->summaryValues()->scalar('conf_level');
    }

    /** @internal takes over a model that the engine built */
    public static function of(CData $model): self
    {
        return new self($model);
    }

    /** Takes over a model that was just fitted, with R's warning (E_USER_WARNING) of covariates that have the name of a column that the model adds. */
    private static function fitted(CData $model): self
    {
        $made = new self($model);
        Native::warning(true, static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_wrapper_fit_warning($model, $buffer, $size));
        return $made;
    }

    /** @return list<string> the roles of the forests, in order */
    public function roles(): array
    {
        return array_keys($this->numTrees);
    }

    /**
     * @param string $function the engine's function, bart_fit_causal or its like
     * @param list<CData> $arguments its arguments between the table and the options
     * @param list<string> $added
     * @param bool $wait false: starts the function in the background and gives its build
     * @internal
     */
    public static function build(string $function, DataTable $covariates, array $arguments, int $numValues, ?Options $options, ?WrapperOptions $wrapperOptions, int $numThreads,
        ?callable $progress, ?float $timeLimit, array $added, bool $wait): self|BartMachineBuild
    {
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
            $function .= '_start';
        }
        if ($numValues !== $covariates->rows) {
            throw new \InvalidArgumentException("the response has $numValues values, the covariates {$covariates->rows} rows");
        }
        $ffi = Library::ffi();
        [$o, $keep] = ($options ?? new Options())->forCall($covariates, false, $added);
        [$w, $keepToo] = ($wrapperOptions ?? new WrapperOptions())->forCall();
        $out = $ffi->new($wait ? 'bart_wrapper*' : 'bart_build*');
        $covariates->use(static fn (CData $table) => Native::run(static fn (?CData $callback): int => $ffi->$function(
            ...[$table, ...$arguments, FFI::addr($o), FFI::addr($w), Native::threads($numThreads), ...($wait ? [$callback, null] : []), FFI::addr($out)]), $progress, $timeLimit));
        unset($keep, $keepToo);
        return $wait ? self::fitted($out) : new BartMachineBuild($out, static fn (CData $build): self => self::fitted(BartMachineBuild::made($build, 'wrapper')));
    }

    /**
     * @param array<array<int|float>> $eventTimes
     * @return array{CData, CData} the offsets from 0 and all times, as the engine wants them
     * @internal
     */
    public static function histories(array $eventTimes): array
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
    public function bartMachineSave(string $file): void
    {
        if (@file_put_contents($file, $this->toBytes()) === false) {
            throw new BartException("cannot write the file $file");
        }
    }

    /** The content of the file that bartMachineSave() writes. */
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
     * the counts; hurdle: the counts and the settings; counts: "base_rate" (the overall rate), "prior_sd" (as used), "negative_binomial" (0 or 1), "dispersion" (the draws of
     * kappa, none for Poisson) and, negative binomial, "dispersion_mean", "dispersion_lower", "dispersion_upper". Every kind has "conf_level".
     */
    public function summaryValues(): Results
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_wrapper_summary($model, $out));
    }

    /**
     * The text R's print() shows for the model (and summaryValues() for a causal one), line for line, ending in a newline. summaryValues() gives the numbers.
     */
    public function summary(): string
    {
        $model = $this->handle();
        return Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_wrapper_summary_text($model, $buffer, $size));
    }

    /**
     * What only fitting gives, at the training rows: causal "cate_draws", "cate_mean", ... and "flagged"; survival and the others the person-time
     * records ("record_subject", from 0, "record_time", the position in the grid of times, from 0, "record_y", ...). None after loading, and none
     * for a hurdle model. Negative binomial counts: "dispersion_trace", kappa in every iteration of every chain.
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
        return AverageEffect::of($this->summaryValues(), $confLevel ?? $this->confLevel);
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
     * @param ?array<int|float> $newPropensity the rows' propensity scores if the model was given scores, else null
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about columns and levels that the training data did not have
     */
    public function predictCausal(DataTable $covariates, ?array $newPropensity = null, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        $scores = $newPropensity === null ? null : Native::doubles(array_values($newPropensity));
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_causal_effects($model, $table, $scores, $confLevel, Native::threads($numThreads), $out));
    }

    /**
     * Survival and competing risks: the curves at new rows on the grid of times, the restricted mean survival time (RMST) and the median survival
     * time (INF where the curve does not reach 1/2), and their averages over the rows, as R's predict(): "times", "survival_mean" (times x rows),
     * ..., "rmst_mean", ... (names in bart.h).
     *
     * @param ?float $rmstHorizon the end of the RMST; null for the last time of the grid
     * @param bool $verbose as for predictCausal()
     */
    public function predictSurvival(DataTable $covariates, ?float $rmstHorizon = null, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_event_curves($model, $table, $rmstHorizon ?? NAN, $confLevel, Native::threads($numThreads), $out));
    }

    /**
     * Survival and competing risks: the ratio of the average hazards of an event over two sets of rows at every time of the grid, and of their sums
     * (last): "mean", "median", "lower", "upper" (R's bart_machine_hazard_ratio()).
     *
     * @param int $event the type of event, from 1
     * @param bool $verbose as for predictCausal()
     */
    public function bartMachineHazardRatio(DataTable $newData1, DataTable $newData0, int $event = 1, ?float $confLevel = null, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($newData1, $verbose);
        $this->warn($newData0, $verbose);
        $confLevel ??= $this->confLevel;
        return $this->takeAt($newData1, $timeLimit, function (CData $model, CData $first, CData $out) use ($newData0, $event, $confLevel, $numThreads): int {
            $status = 0;
            $newData0->use(function (CData $second) use ($model, $first, $out, $event, $confLevel, $numThreads, &$status): void {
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
     * @param bool $verbose as for predictCausal()
     */
    public function predictRecurrent(DataTable $covariates, array $eventTimes, array $endTime, ?float $confLevel = null, int $numThreads = 1,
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
     * @param bool $verbose as for predictCausal()
     */
    public function predictHurdle(DataTable $covariates, ?float $confLevel = null, ?int $seed = null, bool $keepDraws = false, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $this->warn($covariates, $verbose);
        $given = $seed === null ? null : Native::ints([$seed]);
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_hurdle($model, $table, $confLevel, $given, (int) $keepDraws, Native::threads($numThreads), $out));
    }

    /**
     * Counts: the expected count at new rows ("mean", "sd", "lower", "upper"), the prediction interval of a new count ("pi_lower", "pi_upper": whole numbers, from its exact
     * predictive distribution, so it covers at least $confLevel), "prob_zero", the probability that it is 0, and with $keepDraws "mean_draws" (rows x draws).
     *
     * @param array<int|float>|float|null $exposure a positive number per row, or one for all; null for 1 each: the expected count is then the rate
     * @param bool $verbose as for predictCausal()
     */
    public function predictCount(DataTable $covariates, array|float|null $exposure = null, ?float $confLevel = null, bool $keepDraws = false, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $each = is_float($exposure) ? array_fill(0, $covariates->rows, $exposure) : $exposure;
        if ($each !== null && count($each) !== $covariates->rows) {
            throw new \InvalidArgumentException('the exposure must have a value per row of the covariates, or be one number');
        }
        $this->warn($covariates, $verbose);
        $given = $each === null ? null : Native::doubles(array_values($each));
        $confLevel ??= $this->confLevel;
        return $this->takeAt($covariates, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_wrapper_count($model, $table, $given, $confLevel, (int) $keepDraws, Native::threads($numThreads), $out));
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

    /** @return array{int, CData, ?list<string>} for ModelChecks: BART_OF_WRAPPER of bart.h, the model and the labels by their codes */
    private function checked(): array
    {
        return [3, $this->handle(), null];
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
