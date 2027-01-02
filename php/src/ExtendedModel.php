<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A model whose sampler does more than the trees, as R's bartMachine() with linear_covariates, random_intercepts, censored or y_upper, heteroskedastic,
 * nonparametric_errors, or an ordered factor of three or more levels as the response: see ExtendedOptions.
 *
 * Results are Results objects, listed in bindings/c/bart.h at bart_extended_predict() and the functions after it. The model is saved as version 3 of the
 * model file, which R reads; Bart::bartMachineLoad() reads any file. Its memory is freed when the object is destroyed, or by close().
 */
final class ExtendedModel
{
    use ModelChecks;

    private ?CData $model;
    private readonly FFI $ffi;
    /** Which kind of model it is, the first that applies of a quantile, a log response, ordinal, with nonparametric errors, heteroskedastic, with random intercepts, with a linear part, censored */
    public readonly ModelKind $kind;
    /** Whether the model is one of two classes; false for regression and ordinal models */
    public readonly bool $isClassification;
    public readonly bool $isCensored;
    /** Whether the standard deviation of the noise depends on the predictors */
    public readonly bool $isHeteroskedastic;
    /** Whether it is a model of log(y) (ResponseTransform::Log): "mean", "lower", "upper", "draws" and the prediction interval of predict() are on the scale of y;
     * the standard deviation of the noise, the linear part, trees(), the summary, fitResults() and the check of normality on that of log(y) */
    public readonly bool $isLogResponse;
    /** The probability of the quantile of the response that the model is of (Options::$quantile), or null. "mean", "lower", "upper" and "draws" of predict() are then of that quantile,
     * and the sigma^2 of trees() is the variance of the working (asymmetric Laplace) errors, not that of the noise. There is no prediction interval: for one that contains a new
     * response with probability 0.9, build two models, of the quantiles 0.05 and 0.95, and take the predictions of both. */
    public readonly ?float $quantile;
    /** Whether the errors are a Dirichlet-process mixture of normals (Options::$nonparametricErrors). "mean" of predict() is then E(y | x), in every draw f(x) plus the
     * mean of the errors; the prediction intervals are quantiles of the mixture; and the variance of the errors is where sigma^2 is for normal errors */
    public readonly bool $hasNonparametricErrors;
    /** The number of posterior draws */
    public readonly int $numDraws;
    /** @var list<string> the labels of an ordinal model from the lowest, or of two classes, that whose probability is predicted first; none for regression */
    public readonly array $labels;
    /** @var list<string> the covariates that enter linearly, in the order of the columns of "beta" of getLinearPart() */
    public readonly array $linearCovariates;
    /** The column whose levels have random intercepts, or null */
    public readonly ?string $randomIntercepts;
    /** @var list<string> the groups, in the order of the columns of "random_intercepts" of getLinearPart() */
    public readonly array $groups;

    private function __construct(CData $model)
    {
        $this->ffi = $ffi = Library::ffi();
        $this->model = $model;
        $this->kind = ModelKind::of($ffi->bart_extended_kind($model));
        $this->isClassification = $ffi->bart_extended_is_classification($model) !== 0;
        $this->isCensored = $ffi->bart_extended_is_censored($model) !== 0;
        $this->isHeteroskedastic = $ffi->bart_extended_is_heteroskedastic($model) !== 0;
        $this->isLogResponse = $ffi->bart_extended_is_log_response($model) !== 0;
        $quantile = $ffi->bart_extended_quantile($model);
        $this->quantile = is_nan($quantile) ? null : $quantile;
        $this->hasNonparametricErrors = $ffi->bart_extended_has_nonparametric_errors($model) !== 0;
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

    /** @internal takes over a model that the engine built */
    public static function of(CData $model): self
    {
        return new self($model);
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
     * @param bool $verbose whether to raise R's warnings (E_USER_WARNING): about columns and levels that the training data did not have and, of a model of log(y), about means that a few
     *     extreme draws rule
     * @param string $summarizePosteriorVia what "y_hat" is of the posterior draws of a regression: "mean", "median" or "mode", the peak of a kernel density of them (R's
     *     summarize_posterior_via). For a model of log(y) whose noise depends on the predictors take "median": a few extreme draws can make the mean far too large
     * @return Results "mean" (the response, the probability of the positive class, or the latent mean of an ordinal model), "lower" and "upper" (its credible
     *     interval); regression: "y_hat" (the prediction) and, of a model of log(y) with "mean", "unreliable_means" (one number: of how many rows a few extreme draws rule the
     *     mean), "prediction_lower", "prediction_upper" (the interval of a new response) and "sd_mean" (the standard deviation of the noise), but not of a $quantile;
     *     ordinal: "class_probs" (rows x labels) and "class" (the place of the most probable label in $labels, from 0). With $keepDraws also "draws" (rows x
     *     draws), "sd_draws", "class_draws" (rows x (draws * labels), label after label)
     */
    public function predict(DataTable $data, float $confLevel = 0.95, bool $keepDraws = false, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false, string $summarizePosteriorVia = 'mean'): Results
    {
        $via = Native::summarizePosteriorVia($summarizePosteriorVia);
        $results = $this->takeAt($data, $timeLimit, $verbose, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_extended_predict_via($model, $table, $confLevel, (int) $keepDraws, $via, Native::threads($numThreads), $out));
        Native::warnOfUnreliableMeans($results, $data->rows, $verbose);
        return $results;
    }

    /**
     * R's bart_predict_for_test_data() of a model of a $quantile: the predictions of rows whose response is known, and their errors. Those of the other models are in
     * summaryValues() with $newData and $newY.
     *
     * @param list<int|float> $newY the responses, one per row
     * @param bool $verbose as for predict()
     * @param string $summarizePosteriorVia as for predict(), of the draws of the quantile; the errors are those of these predictions
     */
    public function bartPredictForTestData(DataTable $newData, array $newY, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false,
        string $summarizePosteriorVia = 'mean'): QuantileTestPredictions
    {
        if ($this->quantile === null) {
            throw new \LogicException('bartPredictForTestData is for quantile models here: summaryValues() with newData and newY has the errors of the others');
        }
        if (count($newY) !== $newData->rows) {
            throw new \InvalidArgumentException('there are ' . count($newY) . " responses and $newData->rows rows");
        }
        $yHat = $this->predict($newData, 0.95, false, $numThreads, $timeLimit, $verbose, $summarizePosteriorVia)->values('y_hat');
        $e = array_map(static fn (int|float $y, float $p): float => $y - $p, array_values($newY), $yHat);
        return new QuantileTestPredictions($yHat, $e, Bart::quantileErrors($newY, $yHat, $this->quantile));
    }

    /**
     * R's bart_machine_get_sd_posterior(): the posterior draws of the standard deviation of the noise at every row, a row per row and a column per draw; R's
     * sd_hat is the mean of a row's draws. Only for a heteroskedastic model.
     * This is the noise of such a model, whose sigsq is a constant. The summary prints the smallest,
     * largest and median posterior mean of it over the training rows.
     *
     * @param bool $verbose as for predict()
     */
    public function bartMachineGetSdPosterior(DataTable $newData, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): Matrix
    {
        if (!$this->isHeteroskedastic) {
            throw new \LogicException('This model was not built with heteroskedastic: true.');
        }
        return $this->predict($newData, 0.95, true, $numThreads, $timeLimit, $verbose)->matrix('sd_draws');
    }

    /**
     * The most probable label of every row, of an ordinal model.
     *
     * @param bool $verbose as for predict()
     * @return list<string>
     */
    public function predictClass(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): array
    {
        if ($this->kind !== ModelKind::Ordinal) {
            throw new \LogicException('only an ordinal model gives the most probable label; for two classes compare the mean of predict() with a cutoff');
        }
        return array_map(fn (int $c): string => $this->labels[$c], $this->predict($data, 0.95, false, $numThreads, $timeLimit, $verbose)->integers('class'));
    }

    /**
     * R's bart_machine_convergence_diagnostics() and its print(), as of a Model, with f(x) of the whole model: the linear part and the random intercepts are in
     * it, unlike in that of trees(). It is the latent mean of an ordinal model, and on the scale of log(y) for a model of log(y), for which the result
     * log_response is 1. Without the training data f(x) is not checked.
     * The sigsq of a heteroskedastic model is a constant, so it has no R-hat (not a number), as
     * the printed line says; look at that of f(x).
     *
     * @param ?DataTable $training the data the model was fitted to with all their columns (a model does not keep them), to check f(x) at training rows; null not to
     * @param int $numRows the number of evenly spaced training rows checked (R's num_rows)
     * @param ?list<int> $rows the training rows to check instead, counted from 0
     * @param int $maxRowsShown the most flagged rows that the text lists
     */
    public function bartMachineConvergenceDiagnostics(
        ?DataTable $training = null,
        int $numRows = 50,
        ?array $rows = null,
        float $rhatThreshold = 1.01,
        float $gewekeFrac1 = 0.1,
        float $gewekeFrac2 = 0.5,
        float $gewekeZThreshold = 1.96,
        int $maxRowsShown = 10,
        int $numThreads = 1,
    ): ConvergenceDiagnostics {
        $model = $this->handle();
        $ffi = $this->ffi;
        return ConvergenceDiagnostics::of($training, $numRows, $rows, static fn (?CData $table, int $count, ?CData $at, CData $out): int =>
            $ffi->bart_extended_convergence_diagnostics($model, $table, $count, $at, $rhatThreshold, $gewekeFrac1, $gewekeFrac2, $gewekeZThreshold,
                Native::threads($numThreads), $out),
            static fn (CData $results, ?CData $buffer, CData $size): int => $ffi->bart_convergence_text($results, $maxRowsShown, $buffer, $size));
    }

    /**
     * R's get_linear_part(): what the model has of "beta" (draws x linear covariates, per unit of each), "random_intercepts" (draws x groups) and "tau_sq" (their
     * variance, per draw), on the scale of the response (the probit scale of classification and ordinal models).
     */
    public function getLinearPart(): Results
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_linear_part($model, $out));
    }

    /** R's get_cutpoints() of an ordinal model: a row per draw and a column per cutpoint, one less than labels. */
    public function getCutpoints(): Matrix
    {
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_cutpoints($model, $out))->matrix('cutpoints');
    }

    /**
     * R's get_error_density() of a model with nonparametric errors: the density of the errors y - E(y | x), on the scale of the response.
     *
     * @param ?list<int|float> $grid the errors at which the density is wanted; null: 201 equally spaced points between the 0.001 and the 0.999 quantile of an error
     * @param float $confLevel the probability of the credible intervals of the density
     * @return Results "grid"; "density" (its posterior mean, the predictive density of an error); "intervals" (points x 2); "density_posterior_samples" (points x
     *     draws); and by draw "num_clusters", the number of clusters of the training rows, and "concentration"
     */
    public function getErrorDensity(?array $grid = null, float $confLevel = 0.95, int $numThreads = 1): Results
    {
        if ($grid === []) {
            throw new \InvalidArgumentException('the grid must have a point');
        }
        $points = $grid === null ? null : Native::doubles($grid);
        return $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_error_density($model, $points, count($grid ?? []), $confLevel,
            Native::threads($numThreads), $out));
    }

    /**
     * R's bart_machine_aft_survival(): survival curves of a censored model of a time or of its logarithm (an accelerated failure time model).
     *
     * @param list<int|float> $times increasing times
     * @param bool $logScale whether the response is the logarithm of the time
     * @param ?float $rmstHorizon the end of the restricted mean survival time; null for the last of the times
     * @param bool $keepDraws whether to return the draws of the median and of the restricted mean too
     * @param bool $verbose as for predict()
     * @return Results the names of WrapperModel::predictSurvival(): "survival_mean" (times x rows), "median_estimate", "rmst_mean", ...
     */
    public function bartMachineAftSurvival(DataTable $data, array $times, bool $logScale = true, ?float $rmstHorizon = null, float $confLevel = 0.95, bool $keepDraws = false,
        int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): Results
    {
        $at = Native::doubles(array_values($times));
        return $this->takeAt($data, $timeLimit, $verbose, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_extended_aft_survival($model, $table, $at, count($times), (int) $logScale, $rmstHorizon ?? NAN, $confLevel, (int) $keepDraws,
                Native::threads($numThreads), $out));
    }

    /**
     * What only fitting gives (none after loading): "in_sample_mean"; ordinal also "class_probs", "class" (from 0) and "misclassification_error"; of a
     * quantile "check_loss", "PseudoR1" and "share_below".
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

    /**
     * R's pd_plot() of an ordinal model: the averages over the rows of the data of the probability of every level and of the latent mean when a feature has each of some values.
     *
     * @param DataTable $data the rows to average over: R's are the training data
     * @param string|int $j the name of a feature of trees() or of a linear covariate, or its position from 0 in the names of the former followed by those of the latter
     * @param list<int|float> $values the values to set it to
     * @param float $confLevel the probability of the credible intervals that the plot shows
     * @param bool $plot whether to draw R's plot of the probabilities too
     */
    public function pdPlot(DataTable $data, string|int $j, array $values, float $confLevel = 0.95, bool $plot = true, int $numThreads = 1,
        ?float $timeLimit = null): OrdinalPartialDependence
    {
        if ($this->kind !== ModelKind::Ordinal) {
            throw new \InvalidArgumentException('pdPlot is for ordinal models here: R has none for the others with additions to the sampler');
        }
        $trees = $this->trees();
        $names = [...$trees->featureNames, ...$this->linearCovariates];
        $trees->close();
        $at = Model::featureAt($names, $j);
        $values = array_map(floatval(...), array_values($values));
        $v = Native::doubles($values);
        $r = $this->takeAt($data, $timeLimit, false, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_ordinal_partial_dependence($model, $table, $at, $v, count($values), Native::threads($numThreads), $out));
        $block = 8 * count($values) * $this->numDraws;
        $averages = [];
        foreach (str_split($r->matrix('averages')->bytes(), max(1, $block)) as $k => $bytes) {
            $averages[$this->labels[$k]] = new Matrix(count($values), $this->numDraws, $bytes);
        }
        return new OrdinalPartialDependence($values, $averages, $r->matrix('latent'),
            $plot ? Plots::pdPlotMulticlass($values, $averages, $names[$at], $confLevel) : null);
    }

    /**
     * The text R's summary() and print() show for the model, line for line, ending in a newline.
     *
     * @param ?DataTable $newData as for Model::summary(). The errors are on the scale of the response for a model of its logarithm; of an ordinal model they are the
     *     share misclassified and the multiclass Brier score; a censored model has none
     * @param ?list<int|float|string|bool> $newY as for Model::summary()
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) if a few extreme draws rule some of the means of a model of log(y), and so the RMSE
     */
    public function summary(?DataTable $newData = null, ?array $newY = null, int $numThreads = 1, bool $verbose = false): string
    {
        $model = $this->handle();
        $text = Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_extended_summary($model, $buffer, $size));
        return $this->heldOut($newData, $newY, $text, $numThreads, $verbose)?->text ?? $text;
    }

    private function heldOut(?DataTable $newData, ?array $newY, string $text, int $numThreads, bool $verbose): ?HeldOut
    {
        $classes = $this->kind === ModelKind::Ordinal ? $this->labels : ($this->isClassification ? [$this->labels[1], $this->labels[0]] : null);
        $held = HeldOut::of($newData, $newY, $text, $classes, false, fn (CData $table, CData $y, CData $out): int =>
            $this->ffi->bart_extended_held_out_errors($this->handle(), $table, $y, Native::threads($numThreads), $out));
        if ($held !== null) {
            Native::warnOfUnreliableMeans($held->errors, $newData->rows, $verbose);
        }
        return $held;
    }

    /**
     * The list that R's summary() returns, unrounded: the numbers behind summary(). An ordinal model has misclassification_error, but no rhat. With $newData a model of
     * log(y) also has unreliable_means, as the results of predict().
     *
     * @param ?DataTable $newData as for summary()
     * @param ?list<int|float|string|bool> $newY as for summary()
     * @param bool $verbose as for summary()
     */
    public function summaryValues(?DataTable $newData = null, ?array $newY = null, int $numThreads = 1, bool $verbose = false): SummaryValues
    {
        $errors = $newData === null && $newY === null ? null : $this->heldOut($newData, $newY, $this->summary(), $numThreads, $verbose)->errors;
        $predType = $this->kind === ModelKind::Ordinal ? 'ordinal' : ($this->isClassification ? 'classification' : 'regression');
        return SummaryValues::of($predType, $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_extended_summary_values($model, $out))->with($errors));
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

    /** @return array{int, CData, ?list<string>} for ModelChecks: BART_OF_EXTENDED of bart.h, the model and the labels by their codes */
    private function checked(): array
    {
        return [1, $this->handle(), $this->kind === ModelKind::Ordinal ? $this->labels : ($this->isClassification ? [$this->labels[1], $this->labels[0]] : null)];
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
