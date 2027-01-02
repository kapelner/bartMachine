<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * What one of R's checks of a fitted model finds (ModelChecks): R's tables and numbers, the text that R prints (echo prints it) and R's plots.
 *
 * A table is a list of rows, each an array by R's names of the columns: `foreach ($check->table as $row) echo $row['p_value'];`. NAN is R's NA. Which properties a check has:
 *
 * - checkCalibration(): table (level of classes only, test, statistic, df, p_value, n). Of classes also bins (level, predicted, observed, lower, upper, n: the points of the plot),
 *   calibrationError (by label, the mean distance of the points from the diagonal), pHat (records x levels, a Matrix) and levels; of the others pit (the probability integral
 *   transform of every record), histogram (from, to, density, lower, upper), coverage (level, coverage, lower, upper) and
 *   coverageByPrediction (from, to, n, coverage, lower, upper: of the intervals of one level, by the size of the held-out prediction).
 * - logPredictiveDensity(): table (one row: log_density, se, mean, n) and pointwise.
 * - checkPosteriorPredictive(): table (statistic, observed, mean, lower, upper, p_value, num_draws) and replicated (sets x statistics, a Matrix).
 * - checkSurvivalPredictions(): title, summary (measure, estimate, lower, upper), riskGroups (group, n, observed, expected, statistic, p_value), brier (time, brier, brier_km,
 *   scaled_brier), curves (group, time, predicted, observed, lower, upper, at_risk) and survival (subjects x the times of brier, a Matrix).
 * - checkCausalAssumptions(): title, overlap (arm, n, effective_n, min, median, max, outside, flagged), balance (covariate, mean_treated, mean_control, difference,
 *   weighted_difference, variance_ratio, weighted_variance_ratio), sensitivity (estimand, estimate, lower, upper, bias_estimate, bias_interval, strength_estimate,
 *   strength_interval), benchmarks (covariate, difference, effect, bias), propensity and weights (a number per unit).
 * - checkSystematicErrorRegions(): table (region, n, mean_error, lower, upper, statistic, p_value, share_of_mse), errors and regionOfRecord (the row of the table, from 1 as in R).
 * - checkExtrapolation(): table (dissimilarity, flagged: true, false or null if not known, nearest: the training row most like it, from 0 as every index of this package, outside:
 *   the columns whose values the training data do not reach), threshold, training (the dissimilarity of every training row) and weights (by feature).
 *
 * folds, the fold of every training row, is there where folds were used, numbered from 1 as in R.
 *
 * @property-read list<array<string, float|string|bool|null>> $table
 * @property-read list<array<string, float|string>> $bins
 * @property-read list<array<string, float>> $histogram
 * @property-read list<array<string, float>> $coverage
 * @property-read list<array<string, float>> $coverageByPrediction
 * @property-read list<array<string, float|string>> $summary
 * @property-read list<array<string, float|string>> $riskGroups
 * @property-read list<array<string, float>> $brier
 * @property-read list<array<string, float|string>> $curves
 * @property-read list<array<string, float|string>> $overlap
 * @property-read list<array<string, float|string>> $balance
 * @property-read list<array<string, float|string>> $sensitivity
 * @property-read list<array<string, float|string>> $benchmarks
 * @property-read string $title
 * @property-read list<string> $levels
 * @property-read array<string, float> $calibrationError
 * @property-read Matrix $pHat
 * @property-read list<float> $pit
 * @property-read list<float> $pointwise
 * @property-read Matrix $replicated
 * @property-read Matrix $survival
 * @property-read list<float> $propensity
 * @property-read list<float> $errors
 * @property-read list<float> $regionOfRecord
 * @property-read float $threshold
 * @property-read list<float> $training
 * @property-read array<string, float>|list<float> $weights
 * @property-read list<float> $folds
 */
final class ModelCheck implements \Stringable
{
    /** The figures of the checks that have several, in the engine's order */
    private const FIGURES = ['check_survival_predictions' => ['brier', 'riskGroups'], 'check_causal_assumptions' => ['overlap', 'balance', 'sensitivity']];
    /** What only the text and the figures need */
    private const HIDDEN = ['check', 'conf_level', 'shown_levels', 'features', 'treatment', 'sd_y', 'propensity_source', 'estimand'];

    private ?CData $results;
    /** Kept so that the library outlives the results at the end of the script */
    private readonly FFI $ffi;
    private readonly string $check;
    /** @var array<string, mixed> */
    private array $values = [];
    /** R's plot; null with plot: false, for a check that has several, and for logPredictiveDensity(), which has none */
    public readonly ?Figure $figure;
    /** @var array<string, Figure> R's plots of checkSurvivalPredictions() (brier, riskGroups) and checkCausalAssumptions() (overlap, balance, sensitivity); empty with plot: false and
     * for the others */
    public readonly array $figures;

    /** @internal takes the results, which it frees */
    public function __construct(CData $results, bool $plot)
    {
        $this->ffi = Library::ffi();
        $this->results = $results;
        $read = self::read($results);
        $this->check = $read['check'][1][0];
        foreach ($read as $name => [$dims, $values]) {
            [$table, $column] = [...explode('.', $name, 2), null];
            if ($column === null) {
                if (!in_array($name, self::HIDDEN, true)) {
                    $this->values[self::camel($name)] = match (true) {
                        $name === 'title', $name === 'threshold' => $values[0],
                        $name === 'calibration_error' => array_combine($read['shown_levels'][1], $values),
                        $name === 'weights' && isset($read['features']) => array_combine($read['features'][1], $values),
                        count($dims) === 2 => new Matrix($dims[0], $dims[1], $values === [] ? '' : pack('d*', ...$values)),
                        default => $values,
                    };
                }
                continue;
            }
            $member = self::camel($table);
            $this->values[$member] ??= array_fill(0, count($values), []);
            foreach ($values as $i => $value) {
                if ($this->check === 'check_extrapolation' && $column === 'flagged') {
                    $value = is_nan($value) ? null : $value === 1.0;
                } elseif ($this->check === 'check_extrapolation' && $column === 'nearest') {
                    $value -= 1.0;
                }
                $this->values[$member][$i][$column] = $value;
            }
        }
        $figures = $plot ? $this->plot() : null;
        $this->figure = $figures instanceof Figure ? $figures : null;
        $this->figures = is_array($figures) ? $figures : [];
    }

    /**
     * R's plot of the check, or of a check that has several the plots by their names. For a check made with plot: false; the others have them already.
     *
     * @return Figure|array<string, Figure>|null null for logPredictiveDensity()
     */
    public function plot(): Figure|array|null
    {
        $results = $this->handle();
        $figures = [];
        for ($which = 0, $count = $this->ffi->bart_num_check_figures($results); $which < $count; $which++) {
            $out = $this->ffi->new('bart_figure*');
            Native::check($this->ffi->bart_plot_check($results, $which, FFI::addr($out)));
            $figures[] = new Figure($out);
        }
        return isset(self::FIGURES[$this->check]) ? array_combine(self::FIGURES[$this->check], $figures) : $figures[0] ?? null;
    }

    /** What R prints of the check, line for line, with $digits significant digits; 0 for R's default (3 for survival and causal models, else 7). */
    public function text(int $digits = 0): string
    {
        $results = $this->handle();
        return Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_check_text($results, $digits, $buffer, $size));
    }

    public function __toString(): string
    {
        return $this->text();
    }

    public function __get(string $name): mixed
    {
        return $this->values[$name] ?? throw new \OutOfBoundsException("the check has no \"$name\"; it has " . implode(', ', array_keys($this->values)));
    }

    public function __isset(string $name): bool
    {
        return isset($this->values[$name]);
    }

    public function __set(string $name, mixed $value): void
    {
        throw new \LogicException('the results of a check are read-only');
    }

    /**
     * @return array<string, array{list<int>, list<float>|list<string>}> by the engine's names: the dimensions, and the numbers or texts
     * @internal
     */
    public static function read(CData $results): array
    {
        $ffi = Library::ffi();
        $out = [];
        for ($i = 0, $count = $ffi->bart_results_count($results); $i < $count; $i++) {
            $dims = $values = [];
            for ($d = 0, $k = $ffi->bart_results_num_dims($results, $i); $d < $k; $d++) {
                $dims[] = $ffi->bart_results_dim($results, $i, $d);
            }
            $texts = $ffi->bart_results_num_texts($results, $i);
            for ($j = 0; $j < $texts; $j++) {
                $values[] = (string) $ffi->bart_results_text($results, $i, $j);
            }
            $length = Native::size($ffi->bart_results_length($results, $i));
            if ($texts === 0 && $length > 0) {
                $values = Native::unpackDoubles(FFI::string($ffi->bart_results_values($results, $i), 8 * $length));
            }
            $out[(string) $ffi->bart_results_name($results, $i)] = [$dims, $values];
        }
        return $out;
    }

    private static function camel(string $name): string
    {
        return lcfirst(str_replace('_', '', ucwords($name, '_')));
    }

    private function handle(): CData
    {
        return $this->results ?? throw new \LogicException('the check is another object\'s');
    }

    public function __destruct()
    {
        if ($this->results !== null) {
            $this->ffi->bart_results_free($this->results);
            $this->results = null;
        }
    }

    public function __clone()
    {
        $this->results = null; // they are the other object's
        throw new \LogicException('a check cannot be cloned');
    }
}
