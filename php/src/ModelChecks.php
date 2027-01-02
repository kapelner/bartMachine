<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * R's checks of a fitted model, which every class of models has: a check that does not apply to a kind of model throws an InvalidArgumentException that says why.
 *
 * $training is the data the model was fitted to (of the models of causal effects, survival, counts and hurdles, the covariates), which a model does not keep; it can be null where new
 * data are given. A model loaded from a file does not know its response, so it can only be checked at new data. Without new data every row is predicted by a model of the other folds, so a
 * check takes about as long as $kFolds fits. The same seed gives R's numbers.
 *
 * All of them take: $kFolds, the number of folds, INF to leave out one row at a time; $foldsVec, the fold of every training row, any whole numbers, in the place of random ones; $confLevel, of
 * the intervals; $seed, of the folds and all that is random, null for a fresh one; $plot, whether the result has R's plot; $progress and $timeLimit as for Bart::bartMachine().
 */
trait ModelChecks
{
    /** @return array{int, CData, ?list<string>} the kind for the engine, the model, and the labels in the order of their codes, null if the response is of numbers */
    abstract private function checked(): array;

    /**
     * R's check_calibration(): whether the predicted probabilities of classes, ordinal or not, are the shares that occur, or the responses of a regression, count or hurdle model are where their
     * predictive distributions have them. Small p-values speak against it.
     * The tests but coverage are averages over the records: prediction intervals that are too wide for small
     * predictions and too narrow for large ones can pass them. coverage and the table coverageByPrediction look at
     * groups of records by the size of the held-out prediction (4, $numGroups): whether the 90% intervals
     * ($coverageLevel) contain 90% of the responses in each. If they do not, fit a heteroskedastic model, whose
     * intervals follow the noise.
     *
     * @param ?list<int|float|string|bool|null> $newY the response of the rows of $newData: numbers, or labels
     * @param list<int|float>|float|null $newExposure of a count model: the exposure of every new row, or one for all
     * @param ?list<int|float> $newYUpper of a model with censored responses: the upper end of each, INF for a right-censored one; null: all are observed
     * @param ?list<int> $foldsVec
     * @param int $numBins the bins of the histogram, or the points of every class
     * @param int $numGroups the groups by the size of the prediction, for the coverage in each; not of classes
     * @param float $coverageLevel the level of the prediction intervals whose coverage is given by group
     * @param ?callable(float): mixed $progress
     */
    public function checkCalibration(
        ?DataTable $training,
        ?DataTable $newData = null,
        ?array $newY = null,
        array|float|null $newExposure = null,
        ?array $newYUpper = null,
        int|float $kFolds = 5,
        ?array $foldsVec = null,
        int $numBins = 10,
        int $numGroups = 4,
        float $coverageLevel = 0.9,
        float $confLevel = 0.95,
        ?int $seed = null,
        bool $plot = true,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): ModelCheck {
        return $this->runCheck('bart_check_calibration', $training, ['new_data' => $newData, 'new_y' => $newY, 'new_exposure' => $newExposure, 'new_y_upper' => $newYUpper, 'k_folds' => $kFolds,
            'folds_vec' => $foldsVec, 'num_bins' => $numBins, 'num_groups' => $numGroups, 'coverage_level' => $coverageLevel,
            'conf_level' => $confLevel, 'seed' => $seed], $plot, $numThreads, $progress, $timeLimit);
    }

    /**
     * R's log_predictive_density(): the log density (or probability) of held-out responses, by which models of the same response are compared; larger is better.
     *
     * @param ?list<int|float|string|bool|null> $newY as for checkCalibration()
     * @param list<int|float>|float|null $newExposure
     * @param ?list<int|float> $newYUpper
     * @param ?list<int> $foldsVec
     * @param ?callable(float): mixed $progress
     */
    public function logPredictiveDensity(
        ?DataTable $training,
        ?DataTable $newData = null,
        ?array $newY = null,
        array|float|null $newExposure = null,
        ?array $newYUpper = null,
        int|float $kFolds = 5,
        ?array $foldsVec = null,
        ?int $seed = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): ModelCheck {
        return $this->runCheck('bart_log_predictive_density', $training, ['new_data' => $newData, 'new_y' => $newY, 'new_exposure' => $newExposure, 'new_y_upper' => $newYUpper,
            'k_folds' => $kFolds, 'folds_vec' => $foldsVec, 'seed' => $seed], false, $numThreads, $progress, $timeLimit);
    }

    /**
     * R's check_posterior_predictive() of a regression, count or hurdle model: statistics of the responses against those of responses that the model simulates.
     *
     * @param ?array<int|string, string|callable(list<float>): (int|float)> $statistics names of the engine's (mean, variance, skewness, min, max, share_zeros) and functions of a list of
     *     responses that give a number; a key that is a text is the name to show, as ['above' => fn (array $y) => ...]. A text is always one of the engine's names; for a function of PHP
     *     write max(...). null: R's choice
     * @param string $predictions 'in_sample', the model itself, or 'out_of_fold', for every fold a model of the others
     * @param ?list<int> $foldsVec
     * @param int $numDraws the sets of simulated responses
     * @param ?callable(float): mixed $progress
     */
    public function checkPosteriorPredictive(
        DataTable $training,
        ?array $statistics = null,
        string $predictions = 'in_sample',
        int|float $kFolds = 5,
        ?array $foldsVec = null,
        int $numDraws = 1000,
        float $confLevel = 0.95,
        ?int $seed = null,
        bool $plot = true,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): ModelCheck {
        return $this->runCheck('bart_check_posterior_predictive', $training, ['statistics' => $statistics,
            'out_of_fold' => self::choiceOf('predictions', $predictions, ['in_sample', 'out_of_fold']), 'k_folds' => $kFolds, 'folds_vec' => $foldsVec, 'num_draws' => $numDraws,
            'conf_level' => $confLevel, 'seed' => $seed], $plot, $numThreads, $progress, $timeLimit);
    }

    /**
     * R's check_survival_predictions() of a model of survival, or of a regression with right-censored times: discrimination, Brier score, and the predicted against the observed survival in groups
     * of risk. The result has two figures.
     *
     * @param ?list<int|float> $newTime the time of every row of $newData, with $newEvent: 1 (or true) for an event, 0 if it is censored
     * @param ?list<int|bool> $newEvent
     * @param ?list<int|float> $times increasing times at which the survival is compared; null: chosen from the data
     * @param int $numGroups the groups of predicted risk
     * @param bool $logScale whether a regression is of the logarithm of the time
     * @param ?list<int> $foldsVec
     * @param ?callable(float): mixed $progress
     */
    public function checkSurvivalPredictions(
        ?DataTable $training,
        ?DataTable $newData = null,
        ?array $newTime = null,
        ?array $newEvent = null,
        ?array $times = null,
        int $numGroups = 3,
        bool $logScale = true,
        int|float $kFolds = 5,
        ?array $foldsVec = null,
        float $confLevel = 0.95,
        ?int $seed = null,
        bool $plot = true,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): ModelCheck {
        return $this->runCheck('bart_check_survival_predictions', $training, ['new_data' => $newData, 'new_time' => $newTime,
            'new_event' => $newEvent === null ? null : array_map(static fn (int|bool $e): int => (int) $e, $newEvent), 'times' => $times, 'num_groups' => $numGroups,
            'log_scale' => (int) $logScale, 'k_folds' => $kFolds, 'folds_vec' => $foldsVec, 'conf_level' => $confLevel, 'seed' => $seed], $plot, $numThreads, $progress, $timeLimit);
    }

    /**
     * R's check_causal_assumptions() of a model of causal effects or a causal forest: overlap of the propensity scores, balance of the covariates, and how strong an unmeasured confounder
     * would have to be. The result has three figures.
     *
     * @param string $estimand 'ATE', 'ATT' or 'ATC', whose weights are used
     * @param list<int|float>|string|null $propensity the score of every training row, or 'model' for those of the model's own; null: those given to the model, else scores out of fold
     * @param ?list<int> $foldsVec
     * @param ?float $confLevel null: that of the model
     * @param ?callable(float): mixed $progress
     */
    public function checkCausalAssumptions(
        DataTable $training,
        string $estimand = 'ATE',
        array|string|null $propensity = null,
        int|float $kFolds = 5,
        ?array $foldsVec = null,
        ?float $confLevel = null,
        ?int $seed = null,
        bool $plot = true,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): ModelCheck {
        $given = ['estimand' => self::choiceOf('estimand', $estimand, ['ATE', 'ATT', 'ATC']), 'k_folds' => $kFolds, 'folds_vec' => $foldsVec, 'conf_level' => $confLevel, 'seed' => $seed];
        if (is_string($propensity)) {
            self::choiceOf('propensity', $propensity, ['model']);
            $given['model_propensity'] = 1;
        } else {
            $given['propensity'] = $propensity;
        }
        return $this->runCheck('bart_check_causal_assumptions', $training, $given, $plot, $numThreads, $progress, $timeLimit);
    }

    /**
     * R's check_systematic_error_regions(): regions of the predictors in which the model predicts too low or too high on average.
     *
     * @param ?list<int|float|string|bool|null> $newY as for checkCalibration()
     * @param list<int|float>|float|null $newExposure
     * @param ?DataTable $searchIn other columns to search in, a row for every record; null: the columns of the model
     * @param int $maxDepth the splits that define a region, at most
     * @param ?int $minSize the records of a region, at least; null: the larger of 10 and 5% of the records
     * @param int $numSignFlips of the test
     * @param ?list<int> $foldsVec
     * @param ?callable(float): mixed $progress
     */
    public function checkSystematicErrorRegions(
        ?DataTable $training,
        ?DataTable $newData = null,
        ?array $newY = null,
        array|float|null $newExposure = null,
        ?DataTable $searchIn = null,
        int $maxDepth = 2,
        ?int $minSize = null,
        int $numSignFlips = 199,
        int|float $kFolds = 5,
        ?array $foldsVec = null,
        float $confLevel = 0.95,
        ?int $seed = null,
        bool $plot = true,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): ModelCheck {
        return $this->runCheck('bart_check_systematic_error_regions', $training, ['new_data' => $newData, 'new_y' => $newY, 'new_exposure' => $newExposure, 'search_in' => $searchIn,
            'max_depth' => $maxDepth, 'min_size' => $minSize, 'num_sign_flips' => $numSignFlips, 'k_folds' => $kFolds, 'folds_vec' => $foldsVec, 'conf_level' => $confLevel, 'seed' => $seed],
            $plot, $numThreads, $progress, $timeLimit);
    }

    /** R's check_extrapolation(): which rows of $newData are unlike the training data, so that their predictions are extrapolations. */
    public function checkExtrapolation(DataTable $training, DataTable $newData, bool $plot = true, int $numThreads = 1, ?float $timeLimit = null): ModelCheck
    {
        return $this->runCheck('bart_check_extrapolation', $training, ['new_data' => $newData], $plot, $numThreads, null, $timeLimit);
    }

    /** @param list<string> $known */
    private static function choiceOf(string $name, string $value, array $known): int
    {
        $at = array_search($value, $known, true);
        return $at === false ? throw new \InvalidArgumentException("$name must be '" . implode("' or '", $known) . "', not '$value'") : $at;
    }

    /** @param array<string, mixed> $given by the names of bart_check_options; null: R's default */
    private function runCheck(string $function, ?DataTable $training, array $given, bool $plot, int $numThreads, ?callable $progress, ?float $timeLimit): ModelCheck
    {
        [$kind, $model, $labels] = $this->checked();
        $ffi = Library::ffi();
        $o = $ffi->new('bart_check_options');
        $ffi->bart_check_options_default(FFI::addr($o), FFI::sizeof($o));
        $kept = $functions = []; // the memory that $o points to; the user's statistics
        $given = array_filter($given, static fn (mixed $v): bool => $v !== null);
        if (isset($given['new_y']) && $labels !== null) {
            $given['new_y'] = self::levelCodes($given['new_y'], $labels);
        }
        if (isset($given['seed'])) {
            $o->has_seed = 1;
        }
        foreach ($given as $name => $value) {
            if ($value instanceof DataTable) {
                continue; // below
            }
            if ($name === 'statistics') {
                [$o->statistics, $o->statistic_names, $o->num_statistics, $functions, $kept[]] = self::statisticsOf($value);
            } elseif (is_array($value) || $name === 'new_exposure') {
                $value = is_array($value) ? array_values($value) : [$value];
                $integers = in_array($name, ['new_event', 'folds_vec'], true);
                $kept[] = $array = $integers ? Native::ints($value) : Native::doubles($value);
                $o->$name = $ffi->cast($integers ? 'const int32_t*' : 'const double*', FFI::addr($array));
                $o->{"num_$name"} = count($value);
            } else {
                $o->$name = $value;
            }
        }
        $out = $ffi->new('bart_results*');
        $reports = $function !== 'bart_check_extrapolation';
        $call = static fn (?CData $table) => Native::run(static fn (?CData $callback): int => $reports
            ? $ffi->$function($kind, $model, $table, FFI::addr($o), Native::threads($numThreads), $callback, null, FFI::addr($out))
            : $ffi->$function($kind, $model, $table, FFI::addr($o), Native::threads($numThreads), FFI::addr($out)), $progress, $timeLimit, $reports);
        // the tables exist inside of these calls only
        foreach (['new_data', 'search_in'] as $name) {
            if (($given[$name] ?? null) instanceof DataTable) {
                $data = $given[$name];
                $inner = $call;
                $call = static function (?CData $table) use ($o, $name, $data, $inner): void {
                    $data->use(static function (CData $other) use ($o, $name, $inner, $table): void {
                        $o->$name = $other;
                        $inner($table);
                    });
                };
            }
        }
        $training === null ? $call(null) : $training->use($call);
        unset($kept);
        return new ModelCheck($functions === [] ? $out : self::applyStatistics($out, $functions), $plot);
    }

    /**
     * @param array<mixed> $newY
     * @param list<string> $labels
     * @return list<?int> the place of every label; null for a missing one, which the engine refuses
     */
    private static function levelCodes(array $newY, array $labels): array
    {
        $names = array_map(static fn (mixed $v): ?string => $v === null || (is_float($v) && is_nan($v)) ? null : (is_bool($v) ? ($v ? 'true' : 'false') : (string) $v), array_values($newY));
        $unknown = array_diff(array_unique(array_filter($names, is_string(...))), $labels);
        if ($unknown !== []) {
            throw new \InvalidArgumentException('new_y has levels the model was not trained on: ' . implode(', ', $unknown) . '.');
        }
        return array_map(static fn (?string $name): ?int => $name === null ? null : (int) array_search($name, $labels, true), $names);
    }

    /**
     * @param array<int|string, mixed> $statistics
     * @return array{CData, CData, int, list<callable>, mixed} the texts and the names for C, their number, the functions, and what keeps the memory
     */
    private static function statisticsOf(array $statistics): array
    {
        $ffi = Library::ffi();
        $names = $functions = [];
        foreach ($statistics as $statistic) {
            if (is_string($statistic)) {
                $names[] = Native::text($statistic, 'a statistic');
            } elseif (is_callable($statistic)) {
                $names[] = ''; // a function, for the engine
                $functions[] = $statistic;
            } else {
                throw new \InvalidArgumentException('statistics must have names of statistics and functions, not ' . get_debug_type($statistic));
            }
        }
        $shown = array_map(static fn (int|string $key): string => is_string($key) ? $key : '', array_keys($statistics));
        [$first, $second] = [DataTable::texts($names), DataTable::texts($shown)];
        return [$ffi->cast('const char* const*', FFI::addr($first[0])), $ffi->cast('const char* const*', FFI::addr($second[0])), count($names), $functions, [$first, $second]];
    }

    /**
     * Applies the user's functions to the responses and to every simulated set, and lets the engine finish the check.
     *
     * @param list<callable> $functions
     */
    private static function applyStatistics(CData $open, array $functions): CData
    {
        $ffi = Library::ffi();
        try {
            $read = ModelCheck::read($open);
            $names = array_values(array_filter($read['statistics'][1], static fn (int $i): bool => $read['is_function'][1][$i] === 1.0, ARRAY_FILTER_USE_KEY));
            $sets = array_chunk($read['replicates'][1], $read['replicates'][0][0]);
            $observed = $replicated = [];
            foreach ($functions as $k => $function) {
                $value = static function (array $y) use ($function, $names, $k): float {
                    $v = $function($y);
                    return is_int($v) || is_float($v) || is_bool($v) ? (float) $v
                        : throw new \InvalidArgumentException("The statistic \"$names[$k]\" must return one number for a vector of responses.");
                };
                $observed[] = $value($read['y'][1]);
                foreach ($sets as $set) {
                    $replicated[] = $value($set);
                }
            }
            $out = $ffi->new('bart_results*');
            Native::check($ffi->bart_finish_posterior_predictive($open, Native::doubles($observed), Native::doubles($replicated), count($functions), FFI::addr($out)));
            return $out;
        } finally {
            $ffi->bart_results_free($open);
        }
    }
}
