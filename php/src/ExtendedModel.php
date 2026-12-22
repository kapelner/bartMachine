<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A model whose sampler does more than the trees, as R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic, or an
 * ordered factor of three or more levels as the response: see ExtendedOptions.
 *
 * Results are Results objects, listed in bindings/c/bart.h at bart_extended_predict() and the functions after it. The model is saved as version 3 of the
 * model file, which R reads; Bart::load() reads any file. Its memory is freed when the object is destroyed, or by close().
 */
final class ExtendedModel
{
    private ?CData $model;
    private readonly FFI $ffi;
    /** Which kind of model it is, the first that applies of ordinal, heteroskedastic, with random intercepts, with a linear part, censored */
    public readonly ModelKind $kind;
    /** Whether the model is one of two classes; false for regression and ordinal models */
    public readonly bool $isClassification;
    public readonly bool $isCensored;
    /** Whether the standard deviation of the noise depends on the predictors */
    public readonly bool $isHeteroskedastic;
    /** The number of posterior draws */
    public readonly int $numDraws;
    /** @var list<string> the labels of an ordinal model from the lowest, or of two classes, that whose probability is predicted first; none for regression */
    public readonly array $labels;
    /** @var list<string> the covariates that enter linearly, in the order of the columns of "beta" of linearPart() */
    public readonly array $linearCovariates;
    /** The column whose levels have random intercepts, or null */
    public readonly ?string $randomIntercepts;
    /** @var list<string> the groups, in the order of the columns of "random_intercepts" of linearPart() */
    public readonly array $groups;

    private function __construct(CData $model)
    {
        $this->ffi = $ffi = Library::ffi();
        $this->model = $model;
        $this->kind = ModelKind::of($ffi->bart_extended_kind($model));
        $this->isClassification = $ffi->bart_extended_is_classification($model) !== 0;
        $this->isCensored = $ffi->bart_extended_is_censored($model) !== 0;
        $this->isHeteroskedastic = $ffi->bart_extended_is_heteroskedastic($model) !== 0;
        $this->numDraws = $ffi->bart_extended_num_samples($model);
        $all = static function (int $count, callable $text): array {
            $texts = [];
            for ($i = 0; $i < $count; $i++) {
                $texts[] = (string) $text($i);
            }
            return $texts;
        };
        $this->labels = $all($ffi->bart_extended_num_labels($model), static fn (int $i): ?string => $ffi->bart_extended_label($model, $i));
        $this->linearCovariates = $all($ffi->bart_extended_num_linear_covariates($model),
            static fn (int $i): ?string => $ffi->bart_extended_linear_covariate($model, $i));
        $this->randomIntercepts = $ffi->bart_extended_random_intercepts($model);
        $this->groups = $all($ffi->bart_extended_num_groups($model), static fn (int $i): ?string => $ffi->bart_extended_group($model, $i));
    }

    /**
     * Builds a model of numbers or two classes with at least one of the parts of ExtendedOptions.
     *
     * @param DataTable $data the predictors, with the linear covariates and the groups among them
     * @param Response|array<int|float> $response as for Model::fit()
     * @param ?Options $options the settings of the trees and the sampler, whose weights and interaction constraints are by the columns of the data; null: the
     *     defaults
     * @param ExtendedOptions $extendedOptions the parts
     * @param ?callable(float): mixed $progress as for Model::fit()
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     */
    public static function fit(
        DataTable $data,
        Response|array $response,
        ?Options $options,
        ExtendedOptions $extendedOptions,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): self {
        $response = Bart::response($response);
        $labels = $response->labels;
        [$names, $texts] = DataTable::texts($labels === null ? [] : [$labels[1], $labels[0]]);
        [$e, $keep] = $extendedOptions->forCall($labels === null ? $response->values : null, $data->rows);
        $out = Library::ffi()->new('bart_extended*');
        Bart::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_fit_extended($table, $y, $labels === null ? null : $names, FFI::addr($o), FFI::addr($e), Native::threads($numThreads), $callback, null,
                FFI::addr($out)), static fn (CData $table, CData $o) => self::printFitMessages($table, $o, $e, false, $labels[1] ?? null, $response->integers, $verbose));
        unset($keep, $texts);
        return new self($out);
    }

    /**
     * Builds a model of an ordinal response, as R's bartMachine() with an ordered factor: a cumulative probit or cloglog model of the level.
     *
     * @param array<string|int> $response the label of every row
     * @param list<string|int> $labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param ?Options $options the settings of the trees and the sampler; null: the defaults
     * @param ?ExtendedOptions $extendedOptions the link, and a linear part or random intercepts, if any; null: the probit link and neither
     * @param ?callable(float): mixed $progress as for Model::fit()
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     */
    public static function fitOrdinal(
        DataTable $data,
        array $response,
        array $labels,
        ?Options $options = null,
        ?ExtendedOptions $extendedOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): self {
        if (count($response) !== $data->rows) {
            throw new \InvalidArgumentException('the response has ' . count($response) . " values, the data {$data->rows} rows");
        }
        $labels = array_map(static fn (string|int $l): string => Native::text((string) $l, 'a label'), array_values($labels));
        $levels = [];
        foreach ($response as $v) {
            $at = array_search((string) $v, $labels, true);
            $levels[] = $at === false ? throw new \InvalidArgumentException("\"$v\" is not one of the labels") : $at;
        }
        $ffi = Library::ffi();
        $level = Native::ints($levels);
        [$names, $texts] = DataTable::texts($labels);
        [$o, $keep] = ($options ?? new Options())->forCall($data, false);
        [$e, $keepToo] = ($extendedOptions ?? new ExtendedOptions())->forCall(null, $data->rows);
        $out = $ffi->new('bart_extended*');
        $data->use(static function (CData $table) use ($ffi, $level, $names, $labels, $o, $e, $numThreads, $out, $progress, $timeLimit, $verbose): void {
            self::printFitMessages($table, $o, $e, true, null, false, $verbose);
            Native::run(static fn (?CData $callback): int => $ffi->bart_fit_ordinal($table, $level, $names, count($labels), FFI::addr($o), FFI::addr($e),
                Native::threads($numThreads), $callback, null, FFI::addr($out)), $progress, $timeLimit);
        });
        unset($keep, $keepToo, $texts);
        return new self($out);
    }

    private static function printFitMessages(CData $table, CData $o, CData $e, bool $ordinal, ?string $target, bool $integers, bool $verbose): void
    {
        Native::message($verbose, static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_extended_fit_messages($table, FFI::addr($o), FFI::addr($e),
            (int) $ordinal, $target, (int) $integers, $buffer, $size));
    }

    /** Reads a model that this or any other package of bartMachine's engine, or R's bart_machine_save(), saved. Bart::load() reads any kind. */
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
        $out = $ffi->new('bart_extended*');
        Native::check($ffi->bart_extended_deserialize(Native::buffer($bytes), strlen($bytes), FFI::addr($out)));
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
        return Native::bytesOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_extended_serialize($model, $buffer, $size));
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
     * Predictions at rows of data. A group that the training data did not have has the intercept 0 and the variance of the intercepts as further noise.
     *
     * @param DataTable $data new data with every column of the training data
     * @param bool $keepDraws whether to return the draws too
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about columns and levels that the training data did not have
     * @return Results "mean" (the response, the probability of the positive class, or the latent mean of an ordinal model), "lower" and "upper" (its credible
     *     interval); regression: "prediction_lower", "prediction_upper" (the interval of a new response) and "sd_mean" (the standard deviation of the noise);
     *     ordinal: "class_probs" (rows x labels) and "class" (the place of the most probable label in $labels, from 0). With $keepDraws also "draws" (rows x
     *     draws), "sd_draws", "class_draws" (rows x (draws * labels), label after label)
     */
    public function predict(DataTable $data, float $confLevel = 0.95, bool $keepDraws = false, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false): Results
    {
        return $this->takeAt($data, $timeLimit, $verbose, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_extended_predict($model, $table, $confLevel, (int) $keepDraws, Native::threads($numThreads), $out));
    }

    /**
     * The most probable label of every row, of an ordinal model.
     *
     * @param bool $verbose as for predict()
     * @return list<string>
     */
    public function classify(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): array
    {
        if ($this->kind !== ModelKind::Ordinal) {
            throw new \LogicException('only an ordinal model gives the most probable label; for two classes compare the mean of predict() with a cutoff');
        }
        return array_map(fn (int $c): string => $this->labels[$c], $this->predict($data, 0.95, false, $numThreads, $timeLimit, $verbose)->integers('class'));
    }

    /**
     * R's get_linear_part(): what the model has of "beta" (draws x linear covariates, per unit of each), "random_intercepts" (draws x groups) and "tau_sq" (their
     * variance, per draw), on the scale of the response (the probit scale of classification and ordinal models).
     */
    public function linearPart(): Results
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_linear_part($model, $out));
    }

    /** R's get_cutpoints() of an ordinal model: a row per draw and a column per cutpoint, one less than labels. */
    public function cutpoints(): Matrix
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_cutpoints($model, $out))->matrix('cutpoints');
    }

    /**
     * R's bart_machine_aft_survival(): survival curves of a censored model of a time or of its logarithm (an accelerated failure time model).
     *
     * @param list<int|float> $times increasing times
     * @param bool $logScale whether the response is the logarithm of the time
     * @param ?float $horizon the end of the restricted mean survival time; null for the last of the times
     * @param bool $keepDraws whether to return the draws of the median and of the restricted mean too
     * @param bool $verbose as for predict()
     * @return Results the names of WrapperModel::eventCurves(): "survival_mean" (times x rows), "median_estimate", "rmst_mean", ...
     */
    public function aftSurvival(DataTable $data, array $times, bool $logScale = true, ?float $horizon = null, float $confLevel = 0.95, bool $keepDraws = false,
        int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): Results
    {
        $at = Native::doubles(array_values($times));
        return $this->takeAt($data, $timeLimit, $verbose, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_extended_aft_survival($model, $table, $at, count($times), (int) $logScale, $horizon ?? NAN, $confLevel, (int) $keepDraws,
                Native::threads($numThreads), $out));
    }

    /**
     * What only fitting gives (none after loading): "in_sample_mean"; ordinal also "class_probs", "class" (from 0) and "misclassification_error".
     */
    public function fitResults(): Results
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_fit_results($model, $out));
    }

    /**
     * The trees as a model of its own, for what is asked about trees: features, split counts and inclusion proportions, tree shapes, the draws of sigma^2, the
     * record of the sampler. Its predictions leave the other parts of this model out.
     */
    public function trees(): Model
    {
        $out = $this->ffi->new('bart_model*');
        Native::check($this->ffi->bart_extended_trees($this->handle(), FFI::addr($out)));
        return Model::of($out, $this->isClassification ? [$this->labels[1], $this->labels[0]] : null);
    }

    /** The text R's summary() and print() show for the model, line for line, ending in a newline. */
    public function summary(): string
    {
        $model = $this->handle();
        return Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_extended_summary($model, $buffer, $size));
    }

    /** The list that R's summary() returns, unrounded: the numbers behind summary(). An ordinal model has misclassification_error, but no rhat. */
    public function summaryValues(): SummaryValues
    {
        $predType = $this->kind === ModelKind::Ordinal ? 'ordinal' : ($this->isClassification ? 'classification' : 'regression');
        return SummaryValues::of($predType, $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_summary_values($model, $out)));
    }

    /** R's generics::glance(): the size, fit and convergence of the model in one row. (tidy() is that of the trees().) */
    public function glance(): Glance
    {
        return $this->summaryValues()->glance();
    }

    /** R's check_assumption_error_normality(), as Model::checkAssumptionErrorNormality(). Only for a regression that was fitted in this script. */
    public function checkAssumptionErrorNormality(bool $plot = true): AssumptionChecks
    {
        return $this->trees()->checkAssumptionErrorNormality($plot);
    }

    /** Frees the model's memory now. Afterwards its methods throw a ClosedModelException. */
    public function close(): void
    {
        if ($this->model !== null) {
            $this->ffi->bart_extended_free($this->model);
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

    private function handle(): CData
    {
        return $this->model ?? throw new ClosedModelException('the model is closed');
    }

    /** @param callable(CData, CData): int $call gets the model and where the results go */
    private function take(callable $call): Results
    {
        $model = $this->handle();
        $out = $this->ffi->new('bart_results*');
        Native::check($call($model, FFI::addr($out)));
        return new Results($out);
    }

    /** @param callable(CData, CData, CData): int $call gets the model, the table and where the results go */
    private function takeAt(DataTable $data, ?float $timeLimit, bool $verbose, callable $call): Results
    {
        $model = $this->handle();
        $out = $this->ffi->new('bart_results*');
        $data->use(function (CData $table) use ($model, $out, $timeLimit, $verbose, $call): void {
            Native::warning($verbose, fn (?CData $buffer, CData $size): int => $this->ffi->bart_extended_new_data_warning($model, $table, $buffer, $size));
            Native::run(static fn (): int => $call($model, $table, FFI::addr($out)), null, $timeLimit, false);
        });
        return new Results($out);
    }
}
