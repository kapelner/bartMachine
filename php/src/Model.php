<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A fitted model: draws from the posterior distribution of a sum of trees.
 *
 * Its memory is outside PHP's (it does not count for memory_limit) and is freed when the object is destroyed, or by close(). Predictions are on
 * the scale of the response or, for classification, the probability of the positive class.
 *
 * serialize() and unserialize() work. bartMachineSave() writes the file that the packages for all languages read. Both keep the names of the classes.
 */
final class Model
{
    use ModelChecks;

    private const NO_LABELS = 'the file of the model has no names of its classes: give them to Bart::bartMachineLoad()';

    private ?CData $model;
    /** Kept so that the library outlives the model at the end of the script */
    private readonly FFI $ffi;
    public readonly bool $isClassification;
    public readonly int $numDraws;
    public readonly int $numTrees;
    /** @var list<string> the features that the trees split on: the columns of numbers, an indicator for every level of a factor, such as
     * region_north, and, if asked for, indicators of missing values, such as M_age */
    public readonly array $featureNames;
    /** @var list<TrainingColumn> the columns of the data that the model was built with, which new data need too */
    public readonly array $trainingColumns;
    /** @var ?array{string, string} the names of the classes: the other one, and the one whose probability is predicted; null for regression, and for a model
     * from a file without them */
    public readonly ?array $classLabels;

    /**
     * @param ?array{string, string} $classLabels
     */
    private function __construct(CData $model, ?array $classLabels)
    {
        $this->ffi = $ffi = Library::ffi();
        $this->model = $model;
        $this->isClassification = $ffi->bart_is_classification($model) !== 0;
        if ($classLabels !== null) { // for the engine, which writes them into the file; an error if the file has others, or these in the other order
            [$names, $texts] = DataTable::texts([$classLabels[1], $classLabels[0]]);
            try {
                Native::check($ffi->bart_set_labels($model, $names));
            } catch (\Throwable $e) {
                $this->close();
                throw $e;
            }
            unset($texts);
        } elseif ($ffi->bart_num_labels($model) === 2) {
            $classLabels = [$ffi->bart_label($model, 1), $ffi->bart_label($model, 0)];
        }
        $this->classLabels = $classLabels;
        $this->numDraws = $ffi->bart_num_samples($model);
        $this->numTrees = $ffi->bart_num_trees($model);
        $features = [];
        for ($j = 0, $p = $ffi->bart_num_features($model); $j < $p; $j++) {
            $features[] = $ffi->bart_feature_name($model, $j);
        }
        $this->featureNames = $features;
        $columns = [];
        for ($j = 0, $p = $ffi->bart_num_columns($model); $j < $p; $j++) {
            $levels = [];
            for ($l = 0, $k = $ffi->bart_column_num_levels($model, $j); $l < $k; $l++) {
                $levels[] = $ffi->bart_column_level($model, $j, $l);
            }
            $columns[] = new TrainingColumn($ffi->bart_column_name($model, $j), $levels);
        }
        $this->trainingColumns = $columns;
    }

    /**
     * Takes over a model that the engine built.
     *
     * @param ?array{string, string} $classLabels
     * @internal
     */
    public static function of(CData $model, ?array $classLabels): self
    {
        return new self($model, $classLabels);
    }

    /**
     * Reads a model from the bytes that toBytes() gives.
     *
     * @param ?array{string, string} $classLabels as for Bart::bartMachineLoad()
     */
    public static function fromBytes(string $bytes, ?array $classLabels = null): self
    {
        if ($classLabels !== null && (count($classLabels) !== 2 || !array_is_list($classLabels) || $classLabels[0] === $classLabels[1])) {
            throw new \InvalidArgumentException('classLabels must be two different names: the other class and the one whose probability is predicted');
        }
        $ffi = Library::ffi();
        $out = $ffi->new('bart_model*');
        $buffer = $ffi->new('unsigned char[' . max(1, strlen($bytes)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($buffer, $bytes, strlen($bytes));
        }
        Native::check($ffi->bart_deserialize($buffer, strlen($bytes), FFI::addr($out)));
        return new self($out, $classLabels === null ? null : array_map(strval(...), $classLabels));
    }

    /**
     * Saves the model in a file that the packages for all languages read. It has the names of the classes of a classification model, but not
     * the training data.
     *
     * @param ?int $version of the model file: null for that which holds all of the model (3 for a classification with names, else 2), 2 (compact trees) or
     *     1 (the layout of bartMachine 2.2, for programs that read only that), which hold no names of classes, or 3. The engine reads all of them.
     */
    public function bartMachineSave(string $file, ?int $version = null): void
    {
        if (@file_put_contents($file, $this->toBytes($version)) === false) {
            throw new BartException("cannot write the file $file");
        }
    }

    /**
     * The content of the file that bartMachineSave() writes.
     *
     * @param ?int $version as for bartMachineSave()
     */
    public function toBytes(?int $version = null): string
    {
        $model = $this->handle();
        $size = $this->ffi->new('size_t');
        $serialize = $version === null
            ? fn (?CData $buffer): int => $this->ffi->bart_serialize($model, $buffer, FFI::addr($size))
            : fn (?CData $buffer): int => $this->ffi->bart_serialize_version($model, $version, $buffer, FFI::addr($size));
        Native::check($serialize(null));
        $buffer = $this->ffi->new('unsigned char[' . max(1, $size->cdata) . ']');
        Native::check($serialize($buffer));
        return FFI::string($buffer, $size->cdata);
    }

    /** Which kind of model it is: ModelKind::Regression or ModelKind::Classification. */
    public function kind(): ModelKind
    {
        return $this->isClassification ? ModelKind::Classification : ModelKind::Regression;
    }

    public function __serialize(): array
    {
        return ['model' => $this->toBytes(), 'classLabels' => $this->classLabels];
    }

    public function __unserialize(array $data): void
    {
        if (!is_string($data['model'] ?? null) || !(($data['classLabels'] ?? null) === null || is_array($data['classLabels']))) {
            throw new \InvalidArgumentException('this is not a serialized model');
        }
        $loaded = self::fromBytes($data['model'], $data['classLabels']);
        foreach (get_object_vars($loaded) as $name => $value) {
            $this->$name = $value;
        }
        $loaded->model = null; // this object has it now
    }

    /**
     * The posterior mean at every row or, of a regression, the median or the mode of its posterior draws.
     *
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about columns and levels that the training data did not have
     * @param string $summarizePosteriorVia "mean", "median" or "mode", the peak of a kernel density of the draws (R's summarize_posterior_via); classification takes only "mean"
     * @return list<float>
     */
    public function predict(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false, string $summarizePosteriorVia = 'mean'): array
    {
        $via = Native::summarizePosteriorVia($summarizePosteriorVia);
        $this->warn($data, $verbose);
        return Native::unpackDoubles($this->results($data, $data->rows, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_predict_via($model, $table, $via, Native::threads($numThreads), $out)));
    }

    /**
     * The class of every row: the positive one if its probability is above $probRuleClass (R's prob_rule_class).
     *
     * @param bool $verbose as for predict()
     * @return list<string>
     */
    public function predictClass(DataTable $data, float $probRuleClass = 0.5, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false): array
    {
        if (!$this->isClassification) {
            throw new \LogicException('a regression model has no classes');
        }
        if ($this->classLabels === null) {
            throw new \LogicException(self::NO_LABELS);
        }
        return $this->labelled($this->predict($data, $numThreads, $timeLimit, $verbose), $probRuleClass);
    }

    /**
     * @param list<float> $pHat
     * @return list<string>
     */
    private function labelled(array $pHat, float $probRuleClass): array
    {
        [$negative, $positive] = $this->classLabels;
        return array_map(static fn (float $p): string => $p > $probRuleClass ? $positive : $negative, $pHat);
    }

    /**
     * Every posterior draw at every row: a row per row of the data and a column per draw.
     *
     * @param bool $verbose as for predict()
     */
    public function bartMachineGetPosterior(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): Matrix
    {
        $this->warn($data, $verbose);
        $bytes = $this->results($data, Native::size($data->rows, $this->numDraws), $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_posterior($model, $table, Native::threads($numThreads), $out));
        return new Matrix($data->rows, $this->numDraws, $bytes);
    }

    /**
     * Central intervals for the expected response (or the probability), which say how well the model knows it.
     *
     * @param bool $verbose as for predict()
     */
    public function calcCredibleIntervals(DataTable $data, float $confLevel = 0.95, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false): Intervals
    {
        $this->warn($data, $verbose);
        return $this->intervals($data, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_credible_intervals($model, $table, $confLevel, Native::threads($numThreads), $out));
    }

    /**
     * Central intervals for a new response, with its noise. Regression only.
     *
     * @param int $numDrawsPerRow 0 for the exact quantiles of the posterior predictive distribution, else the number of simulated responses per row
     *     whose quantiles are taken
     * @param bool $verbose as for predict()
     */
    public function calcPredictionIntervals(
        DataTable $data,
        float $confLevel = 0.95,
        int $numDrawsPerRow = 0,
        int $numThreads = 1,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): Intervals {
        $this->warn($data, $verbose);
        return $this->intervals($data, $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_prediction_intervals($model, $table, $confLevel, $numDrawsPerRow, Native::threads($numThreads), $out));
    }

    /**
     * R's pd_plot(), partial dependence: the average prediction over the rows of the data when a feature has each of the values in all rows, with the
     * figure. For classification it is on the probit scale.
     *
     * @param DataTable $data the data to average over, such as the training data
     * @param string|int $j the feature: one of $featureNames, or its place among them, from 0
     * @param list<int|float> $values the values of the feature (R's levs are quantiles of it)
     * @param float $confLevel the probability of the credible band of the figure
     * @param bool $plot whether the result has the figure
     */
    public function pdPlot(DataTable $data, string|int $j, array $values, float $confLevel = 0.95, bool $plot = true, int $numThreads = 1,
        ?float $timeLimit = null): PartialDependence
    {
        $at = self::featureAt($this->featureNames, $j);
        $values = array_map(floatval(...), array_values($values));
        $given = Native::doubles($values);
        $bytes = $this->results($data, Native::size(count($values), $this->numDraws), $timeLimit, fn (CData $model, CData $table, CData $out): int =>
            $this->ffi->bart_partial_dependence($model, $table, $at, $given, count($values), Native::threads($numThreads), $out));
        $averages = new Matrix(count($values), $this->numDraws, $bytes);
        return new PartialDependence($values, $averages,
            $plot ? Plots::pdPlotOf($values, $averages, $this->featureNames[$at], $this->isClassification, $confLevel) : null);
    }

    /**
     * @param list<string> $names
     * @return int the place of a feature given by its name or its place
     * @internal
     */
    public static function featureAt(array $names, string|int $j): int
    {
        $at = is_int($j) ? (isset($names[$j]) ? $j : false) : array_search($j, $names, true);
        return $at === false ? throw new \InvalidArgumentException("the model has no feature \"$j\"; it has " . implode(', ', $names)) : $at;
    }

    /**
     * R's bart_predict_for_test_data(): the predictions of rows whose response is known, and their errors, those of Bart::regressionErrors() or
     * Bart::classificationErrors().
     *
     * @param list<int|float|string|bool> $newY the response of every row: numbers, or the classes of a classification model
     * @param float $probRuleClass classification: the positive class is predicted where its probability is above this
     * @param bool $verbose as for predict()
     * @param string $summarizePosteriorVia as for predict(); the errors are those of these predictions
     */
    public function bartPredictForTestData(DataTable $newData, array $newY, float $probRuleClass = 0.5, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false, string $summarizePosteriorVia = 'mean'): TestPredictions
    {
        if (count($newY) !== $newData->rows) {
            throw new \InvalidArgumentException('newY has ' . count($newY) . " values, the data {$newData->rows} rows");
        }
        if (!$this->isClassification) {
            $yHat = $this->predict($newData, $numThreads, $timeLimit, $verbose, $summarizePosteriorVia);
            $e = array_map(static fn (int|float $y, float $p): float => $y - $p, array_values($newY), $yHat);
            return new TestPredictions($yHat, null, null, $e, Bart::regressionErrors($newY, $yHat), null);
        }
        [$negative, $positive] = $this->classLabels ?? throw new \LogicException(self::NO_LABELS);
        $names = Response::knownNames($newY, [$negative, $positive]);
        $ones = array_map(static fn (string $name): int => (int) ($name === $positive), $names);
        $pHat = $this->predict($newData, $numThreads, $timeLimit, $verbose, $summarizePosteriorVia);
        return new TestPredictions(null, $this->labelled($pHat, $probRuleClass), $pHat, null, null, Bart::classificationErrors($ones, $pHat, $probRuleClass));
    }

    /**
     * The draws of the error variance. Regression only.
     *
     * @return list<float>
     */
    public function getSigsqs(): array
    {
        $out = $this->ffi->new("double[{$this->numDraws}]");
        Native::check($this->ffi->bart_sigsqs($this->handle(), $out));
        return Native::readDoubles($out, $this->numDraws);
    }

    /**
     * The number of splits on every feature in every draw, or the number of trees that split on it (R's get_var_counts_over_chain()).
     *
     * @param CountType $type what to count: the splits on a feature or the trees that split on it
     * @return list<list<int>> an array per draw, with a count per feature
     */
    public function getVarCountsOverChain(CountType $type = CountType::Splits): array
    {
        $p = count($this->featureNames);
        $out = $this->ffi->new('int32_t[' . Native::size($this->numDraws, $p) . ']');
        Native::check($this->ffi->bart_inclusion_counts($this->handle(), (int) ($type === CountType::Trees), $out));
        return self::rows(Native::readInts($out, $this->numDraws * $p), $this->numDraws, $p);
    }

    /**
     * The share of every feature among all splits: a measure of how much the model uses it (R's get_var_props_over_chain()).
     *
     * @param CountType $type what to count: the splits on a feature or the trees that split on it
     * @return array<string, float> by the names of the features
     */
    public function getVarPropsOverChain(CountType $type = CountType::Splits): array
    {
        return $this->byFeature(fn (CData $model, CData $out): int => $this->ffi->bart_inclusion_shares($model, (int) ($type === CountType::Trees), $out));
    }

    /**
     * The posterior means of the split probabilities of the sparse prior (R's split_probs). An InvalidArgumentException if the model has none: it was
     * built with sparse: false, or loaded from a file, which does not keep them.
     *
     * @return array<string, float> by the names of the features
     */
    public function splitProbabilities(): array
    {
        return $this->byFeature(fn (CData $model, CData $out): int => $this->ffi->bart_split_probabilities($model, $out));
    }

    /**
     * The concentration of the Dirichlet distribution of the split probabilities after every iteration of every chain, the burn-in included (R's
     * split_concentrations): a row per iteration, from the start (row 0), and a column per chain. An error as for splitProbabilities().
     */
    public function splitConcentrations(): Matrix
    {
        return $this->record(fn (CData $model, CData $out): int => $this->ffi->bart_split_concentrations($model, $out));
    }

    /** @return array<string, float> */
    private function byFeature(callable $call): array
    {
        $p = count($this->featureNames);
        $out = $this->ffi->new('double[' . max(1, $p) . ']');
        Native::check($call($this->handle(), $out));
        return array_combine($this->featureNames, Native::readDoubles($out, $p));
    }

    /**
     * How many trees split on one feature below a split on another, over all draws.
     *
     * @return list<list<int>> [i][j] for features i <= j; 0 below the diagonal
     */
    public function interactionCounts(): array
    {
        $p = count($this->featureNames);
        $out = $this->ffi->new('int32_t[' . Native::size($p, $p) . ']');
        Native::check($this->ffi->bart_interaction_counts($this->handle(), $out));
        return self::rows(Native::readInts($out, $p * $p), $p, $p);
    }

    /** How well the chains mixed. */
    public function convergence(): Convergence
    {
        $out = $this->ffi->new('double[3]');
        Native::check($this->ffi->bart_convergence($this->handle(), $out));
        return new Convergence($out[0], $out[1], $out[2]);
    }

    /**
     * The text R's summary() and print() show for the model, line for line: the settings, the size of the training data, how long the build took,
     * sigma^2, the largest split R-hat of f(x) at 50 training rows and, for a model built in this script, how well it fits its training data (for classification the confusion
     * matrix). A model that was loaded does not keep its training data, so its text says so, as in R. (string) $model stays one line.
     *
     * @param ?array{string, string} $classLabels the names of the classes, the other one first, as for Bart::bartMachineLoad(); null: those the model knows, else
     *     "0" and "1". Ignored for regression.
     * @param float $probRuleClass the probability above which the confusion matrix predicts the positive class (R's prob_rule_class)
     * @param ?DataTable $newData rows that the model was not fitted to (this is not checked), for the held-out errors as R's summary(new_data = , new_y = ): the RMSE
     *     and the coverage of the 95% prediction intervals or, for classification, the share misclassified and the Brier score; null: none
     * @param ?list<int|float|string|bool> $newY their responses
     * @param int $numThreads the threads of the predictions of these rows
     * @return string the text, ending in a newline
     */
    public function summary(?array $classLabels = null, float $probRuleClass = 0.5, ?DataTable $newData = null, ?array $newY = null, int $numThreads = 1): string
    {
        $names = $this->isClassification ? ($classLabels ?? $this->classLabels) : null;
        $one = $names === null ? null : (string) $names[1];
        $zero = $names === null ? null : (string) $names[0];
        $model = $this->handle();
        $text = Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_summary($model, $one, $zero, $probRuleClass, $buffer, $size));
        return $this->heldOut($newData, $newY, $text, $names, $probRuleClass, $numThreads)?->text ?? $text;
    }

    /** @param ?array{string, string} $names */
    private function heldOut(?DataTable $newData, ?array $newY, string $text, ?array $names, float $probRuleClass, int $numThreads): ?HeldOut
    {
        if ($this->isClassification && $names === null && $newData !== null) {
            throw new \LogicException(self::NO_LABELS);
        }
        $classes = $this->isClassification && $names !== null ? array_map(strval(...), array_values($names)) : null;
        return HeldOut::of($newData, $newY, $text, $classes, false, fn (CData $table, CData $y, CData $out): int =>
            $this->ffi->bart_held_out_errors($this->handle(), $table, $y, $probRuleClass, Native::threads($numThreads), $out));
    }

    /**
     * The list that R's summary() returns, unrounded: the numbers behind summary().
     *
     * @param float $probRuleClass as for summary()
     * @param ?DataTable $newData as for summary(): the list then has held_out_n and held_out_rmse, held_out_coverage or held_out_misclassification_error,
     *     held_out_brier_score
     * @param ?list<int|float|string|bool> $newY as for summary()
     */
    public function summaryValues(float $probRuleClass = 0.5, ?DataTable $newData = null, ?array $newY = null, int $numThreads = 1): SummaryValues
    {
        $values = $this->take(fn (CData $model, CData $out): int => $this->ffi->bart_summary_values($model, $probRuleClass, $out));
        $errors = $newData === null && $newY === null ? null
            : $this->heldOut($newData, $newY, $this->summary(null, $probRuleClass), $this->classLabels, $probRuleClass, $numThreads)->errors;
        return SummaryValues::of($this->isClassification ? 'classification' : 'regression', $values->with($errors));
    }

    /** R's generics::glance(): the size, fit and convergence of the model in one row. */
    public function glance(): Glance
    {
        return $this->summaryValues()->glance();
    }

    /**
     * R's generics::tidy(): how much the trees use every feature, the most used first.
     *
     * @param CountType $type what to count: the splits on a feature or the trees that split on it
     * @return list<FeatureUse>
     */
    public function tidy(CountType $type = CountType::Splits): array
    {
        $shares = array_values($this->getVarPropsOverChain($type));
        $counts = $this->getVarCountsOverChain($type);
        $rows = [];
        foreach ($this->featureNames as $j => $name) {
            $rows[] = new FeatureUse($name, $shares[$j], (int) array_sum(array_column($counts, $j)));
        }
        usort($rows, static fn (FeatureUse $a, FeatureUse $b): int => $b->inclusionProportion <=> $a->inclusionProportion); // stable: ties in the features' order
        return $rows;
    }

    /**
     * R's check_assumption_homoskedasticity(): tests whether the noise has the same variance everywhere. breusch_pagan sees a variance that changes linearly
     * with the predictors, white one that changes with the mean, and bart, a permutation test of a BART model of the squared residuals, one that depends on
     * the predictors in any way. The result has R's plot, the tested residuals against their fitted values. If a test rejects, a model with
     * ExtendedOptions::$heteroskedastic may give better intervals. Only for a regression that was fitted in this script.
     *
     * @param DataTable $training the data the model was fitted to
     * @param list<string> $tests R's names of the tests to run; empty: all three
     * @param string $residuals the residuals to test: 'in_sample', or 'out_of_fold' for those of models of $kFolds folds, with which the tests reject too often
     * @param int $kFolds the number of folds of the out-of-fold residuals
     * @param int $numPermutations of the test bart: the number of permuted fits
     * @param int $numTrees of the test bart: the number of trees of its models
     * @param ?int $seed the seed of the folds and of the test bart; null for a fresh one
     * @param string $heteroPlot what the residuals are drawn against: 'yhats', the fitted values, or 'ys', the response
     * @param bool $plot whether the result has the figure
     * @param ?callable(float): mixed $progress as for Bart::bartMachine()
     */
    public function checkAssumptionHomoskedasticity(
        DataTable $training,
        array $tests = [],
        string $residuals = 'in_sample',
        int $kFolds = 5,
        int $numPermutations = 50,
        int $numTrees = 20,
        ?int $seed = null,
        string $heteroPlot = 'yhats',
        bool $plot = true,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): AssumptionChecks {
        if (!in_array($heteroPlot, ['yhats', 'ys'], true)) {
            throw new \InvalidArgumentException("heteroPlot must be 'yhats' or 'ys', not '$heteroPlot'");
        }
        if (!in_array($residuals, ['in_sample', 'out_of_fold'], true)) {
            throw new \InvalidArgumentException("residuals must be 'in_sample' or 'out_of_fold', not '$residuals'");
        }
        if ($residuals === 'out_of_fold' && $kFolds < 2) {
            throw new \InvalidArgumentException('kFolds must be at least 2');
        }
        $numFolds = $residuals === 'out_of_fold' ? $kFolds : 0;
        $model = $this->handle();
        $ffi = $this->ffi;
        $codes = AssumptionChecks::codes($tests);
        $given = $seed === null ? null : Native::ints([$seed]);
        $out = $ffi->new('bart_results*');
        $training->use(static fn (CData $table) => Native::run(static fn (?CData $callback): int => $ffi->bart_check_homoskedasticity($model, $table, $codes,
            count($tests), $numFolds, $numPermutations, $numTrees, $given, Native::threads($numThreads), $callback, null, FFI::addr($out)), $progress, $timeLimit));
        $checks = AssumptionChecks::of(new Results($out));
        if (!$plot) {
            return $checks;
        }
        $fitted = $heteroPlot === 'yhats'; // the response is the sum of the fitted values and the residuals
        $x = $fitted ? $checks->fitted : array_map(static fn (float $a, float $b): float => $a + $b, $checks->fitted, $checks->residuals);
        return $checks->with(Plots::checkAssumptionHomoskedasticity($x, $checks->residuals, $fitted));
    }

    /**
     * R's check_assumption_independence(): tests whether the noise of different rows is independent, along an order of the rows, groups of them or their
     * places; give at least one. If a test rejects: for groups, fit with ExtendedOptions::$randomIntercepts; for an order or places, add them to the
     * predictors. Only for a regression that was fitted in this script.
     *
     * @param ?list<int|float> $order a number per training row, such as a time, for the tests ljung_box, durbin_watson and bart_order; ties keep the order of
     *     the rows
     * @param ?list<string|int> $groups the group of every training row, for the tests groups and bart_groups; the groups are sorted, texts by their bytes
     * @param ?list<list<int|float>> $coordinates the place of every training row, a list of numbers per row, for the tests morans_i and bart_coordinates; scale
     *     them first if their units differ
     * @param list<string> $tests R's names of the tests to run; empty: every one that the structures given allow
     * @param int $maxLag the largest lag of ljung_box; 0: the smaller of 10 and a fifth of the rows
     * @param int $kNeighbors the number of nearest neighbours of a row in morans_i
     * @param int $numPermutations of durbin_watson, groups and morans_i, which are cheap
     * @param int $bartPermutations the permuted fits of each BART test
     * @param int $numTrees the trees of the BART models of the residuals
     * @param ?int $seed the seed of the permutations and of the BART tests; null for a fresh one
     * @param ?callable(float): mixed $progress as for Bart::bartMachine()
     */
    public function checkAssumptionIndependence(
        ?array $order = null,
        ?array $groups = null,
        ?array $coordinates = null,
        array $tests = [],
        int $maxLag = 0,
        int $kNeighbors = 8,
        int $numPermutations = 199,
        int $bartPermutations = 39,
        int $numTrees = 20,
        ?int $seed = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): AssumptionChecks {
        $model = $this->handle();
        $n = $this->numRows(); // 0 for a loaded model, which the engine refuses with its reason
        foreach (['order' => $order, 'groups' => $groups, 'coordinates' => $coordinates] as $what => $values) {
            if ($n > 0 && $values !== null && count($values) !== $n) {
                throw new \InvalidArgumentException("$what must have a value per training row, $n, not " . count($values));
            }
        }
        $by = $order === null ? null : Native::doubles(array_values($order));
        $codes = null;
        if ($groups !== null) {
            $sorted = array_keys(array_flip($groups));
            sort($sorted, array_filter($groups, is_string(...)) === [] ? SORT_NUMERIC : SORT_STRING);
            $codeOf = array_flip($sorted);
            $codes = Native::ints(array_map(static fn (string|int $g): int => $codeOf[$g], array_values($groups)));
        }
        $dimensions = $coordinates === null || $coordinates === [] ? 0 : count(reset($coordinates));
        $flat = [];
        for ($j = 0; $j < $dimensions; $j++) {
            foreach ($coordinates as $place) {
                $flat[] = count($place) === $dimensions ? array_values($place)[$j]
                    : throw new \InvalidArgumentException('every place must have the same number of coordinates');
            }
        }
        $at = $coordinates === null ? null : Native::doubles($flat);
        $which = AssumptionChecks::codes($tests);
        $given = $seed === null ? null : Native::ints([$seed]);
        $out = $this->ffi->new('bart_results*');
        Native::run(fn (?CData $callback): int => $this->ffi->bart_check_independence($model, $by, $codes, $at, $dimensions, $which, count($tests), $maxLag,
            $kNeighbors, $numPermutations, $bartPermutations, $numTrees, $given, Native::threads($numThreads), $callback, null, FFI::addr($out)), $progress,
            $timeLimit);
        return AssumptionChecks::of(new Results($out));
    }

    /**
     * R's check_assumption_error_normality(): the Shapiro-Wilk test of the residuals and the t-test of their mean being zero, with R's plot, the
     * normal QQ plot of the residuals. Only for a regression that was fitted in this script.
     *
     * @param bool $plot whether the result has the figure
     */
    public function checkAssumptionErrorNormality(bool $plot = true): AssumptionChecks
    {
        $checks = AssumptionChecks::of($this->take(fn (CData $model, CData $out): int => $this->ffi->bart_check_error_normality($model, $out)));
        return $plot ? $checks->with(Plots::checkAssumptionErrorNormality($checks->residuals)) : $checks;
    }

    /** @param callable(CData, CData): int $call gets the model and where the results go */
    private function take(callable $call): Results
    {
        $model = $this->handle();
        $out = $this->ffi->new('bart_results*');
        Native::check($call($model, FFI::addr($out)));
        return new Results($out);
    }

    /** The number of rows of the training data of a model built in this script; 0 for a model that was loaded. */
    public function numRows(): int
    {
        return $this->ffi->bart_num_rows($this->handle());
    }

    /** The kind and size of the model, on one line; summary() gives R's text. */
    public function __toString(): string
    {
        return sprintf('BartModel[%s, %d trees, %d draws, %d features]', $this->isClassification ? 'classification' : 'regression', $this->numTrees,
            $this->numDraws, count($this->featureNames));
    }

    /**
     * R's bart_machine_convergence_diagnostics() and its print(). Without the training data f(x) is not checked; a model that was loaded has the kept
     * draws only, as in R.
     * R-hat above 1.01 is usual for BART: with 4 chains of the default length, the largest one was typically 1.3 to
     * 1.8 in regressions on real data and 1.15 in binary classification. No value separates good fits from bad ones.
     * Worry if the predictions, or their error out of sample, change from seed to seed; then use more chains or
     * draws.
     *
     * @param ?DataTable $training the data the model was fitted to (a model does not keep them), to check f(x) at training rows; null not to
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
            $ffi->bart_convergence_diagnostics($model, $table, $count, $at, $rhatThreshold, $gewekeFrac1, $gewekeFrac2, $gewekeZThreshold,
                Native::threads($numThreads), $out),
            static fn (CData $results, ?CData $buffer, CData $size): int => $ffi->bart_convergence_text($results, $maxRowsShown, $buffer, $size));
    }

    /**
     * The leaf that every row reaches in every tree of every posterior draw, by its position in the tree (the node column of extractRawNodeData()), from 0
     * for the root.
     *
     * @return list<int> rows x numDraws x numTrees numbers: that of row i, draw g and tree m at i + rows * (g + numDraws * m)
     */
    public function leaves(DataTable $data): array
    {
        $model = $this->handle();
        $ffi = $this->ffi;
        $n = $data->rows * $this->numDraws * $this->numTrees;
        $out = $ffi->new('int32_t[' . Native::size(max(1, $n)) . ']');
        $data->use(static fn (CData $table) => Native::check($ffi->bart_leaves($model, $table, $out)));
        return Native::readInts($out, $n);
    }

    /**
     * R's node_prediction_training_data_indices(): whether a row of new data and a training row reach the same leaf of each tree of each draw.
     * leaves() gives the same in far less memory.
     *
     * @param ?DataTable $newData other rows with the model's columns, or null for the training rows
     * @return string nStar x numDraws x numTrees x n bytes, chr(1) or chr(0): that of row s of the new data, draw g, tree m and training row i at
     *     s + nStar * (g + numDraws * (m + numTrees * i))
     */
    public function nodePredictionTrainingDataIndices(DataTable $training, ?DataTable $newData = null): string
    {
        $model = $this->handle();
        $ffi = $this->ffi;
        $n = ($newData ?? $training)->rows * $this->numDraws * $this->numTrees * $training->rows;
        $out = $ffi->new('uint8_t[' . Native::size(max(1, $n)) . ']');
        $training->use(static function (CData $table) use ($ffi, $model, $newData, $out): void {
            $newData === null ? Native::check($ffi->bart_same_leaf($model, $table, null, $out))
                : $newData->use(static fn (CData $other) => Native::check($ffi->bart_same_leaf($model, $table, $other, $out)));
        });
        return FFI::string($out, $n);
    }

    /**
     * R's get_projection_weights(): for each row of new data, the weight of each training row in its prediction, averaged over the draws (the sum
     * over the trees of 1 / (numTrees x the training rows in the leaf) for the training rows in the leaf). With $y they are R's with regression_kludge = TRUE: times the slope of the least-squares line of the
     * predictions at the new data on the averages of the response with these weights.
     *
     * @param DataTable $training the data the model was fitted to
     * @param ?list<int|float> $y their response, to scale the weights (regression only), or null
     * @param ?DataTable $newData other rows with the model's columns, or null for the training rows
     * @return Matrix a row per row of the new data and a column per training row
     */
    public function getProjectionWeights(DataTable $training, ?array $y = null, ?DataTable $newData = null, int $numThreads = 1): Matrix
    {
        if ($y !== null && count($y) !== $training->rows) {
            throw new \InvalidArgumentException('y has ' . count($y) . " values, the training data {$training->rows} rows");
        }
        $response = $y === null ? null : Native::doubles(array_values($y));
        $threads = Native::threads($numThreads);
        return $this->weights($training, $newData, fn (CData $model, CData $table, ?CData $other, CData $out): int =>
            $response === null
            ? $this->ffi->bart_projection_weights($model, $table, $other, $threads, $out)
            : $this->ffi->bart_scaled_projection_weights($model, $table, $response, $other, $threads, $out));
    }

    /** @param callable(CData, CData, ?CData, CData): int $call gets the model, the training table, that of the new data and where the result goes */
    private function weights(DataTable $training, ?DataTable $newData, callable $call): Matrix
    {
        $model = $this->handle();
        $nStar = ($newData ?? $training)->rows;
        $n = $nStar * $training->rows;
        $out = $this->ffi->new('double[' . Native::size(max(1, $n)) . ']');
        $training->use(static function (CData $table) use ($model, $newData, $out, $call): void {
            $newData === null ? Native::check($call($model, $table, null, $out))
                : $newData->use(static fn (CData $other) => Native::check($call($model, $table, $other, $out)));
        });
        return new Matrix($nStar, $training->rows, FFI::string($out, 8 * $n));
    }

    /**
     * R's extract_raw_node_data() of one posterior draw as a table: a row per node of every tree, the trees in their order and the nodes of a tree root
     * first. The columns, one number per node (NAN for none): tree, node (the position in the tree, 0 for the root), depth, is_leaf, left (the left
     * daughter; the right one is next), split_feature (0-based, as $featureNames), split_value, missing_right, leaf_value (on the scale of the trees),
     * num_records, y_avg (with Options::$keepLeafYAvg), posterior_mean and posterior_variance of a leaf value (they need the training data, the mean
     * also y_avg; NAN for a loaded model). Trees, nodes, daughters and features are numbered from 0, as every index of this package; depth counts
     * from 0 at the root.
     *
     * @param ?DataTable $training the data the model was fitted to, or null (no numbers of records, no posterior moments)
     * @param int $g the posterior draw, from 0 (R's g counts from 1)
     */
    public function extractRawNodeData(?DataTable $training, int $g): Results
    {
        $model = $this->handle();
        $ffi = $this->ffi;
        $out = $ffi->new('bart_results*');
        $run = static fn (?CData $table) => Native::check($ffi->bart_node_table($model, $table, $g, FFI::addr($out)));
        $training === null ? $run(null) : $training->use($run);
        return new Results($out);
    }

    /**
     * The depth of the deepest leaf of every tree.
     *
     * @return list<list<int>> an array per draw, with a depth per tree
     */
    public function treeDepths(): array
    {
        return $this->shapes(true);
    }

    /**
     * The number of nodes of every tree.
     *
     * @return list<list<int>> an array per draw, with a number per tree
     */
    public function treeNumNodes(): array
    {
        return $this->shapes(false);
    }

    private function shapes(bool $depths): array
    {
        $out = $this->ffi->new('int32_t[' . Native::size($this->numDraws, $this->numTrees) . ']');
        Native::check($this->ffi->bart_tree_shapes($this->handle(), $depths ? $out : null, $depths ? null : $out));
        return self::rows(Native::readInts($out, $this->numDraws * $this->numTrees), $this->numDraws, $this->numTrees);
    }

    /**
     * The number of iterations of each chain, the burn-in included, or 0 if the model does not have the record of its sampler: it has it only in
     * the script that built it, not after Bart::bartMachineLoad() or unserialize().
     */
    public function numIterations(): int
    {
        return $this->ffi->bart_num_iterations($this->handle());
    }

    public function numChains(): int
    {
        return $this->ffi->bart_num_chains($this->handle());
    }

    /** The number of iterations of each chain that were thrown away. */
    public function numBurnIn(): int
    {
        return $this->ffi->bart_num_burn_in($this->handle());
    }

    /**
     * sigma^2 after every iteration of every chain, the burn-in included: a row per iteration, from the start (row 0), and a column per chain.
     * Regression only, and only with the record of the sampler.
     */
    public function sigsqRecord(): Matrix
    {
        return $this->record(fn (CData $model, CData $out): int => $this->ffi->bart_sigsq_record($model, $out));
    }

    /**
     * The share of the trees whose proposal was accepted in every iteration of every chain, in the same shape. Only with the record of the
     * sampler.
     */
    public function acceptanceRecord(): Matrix
    {
        return $this->record(fn (CData $model, CData $out): int => $this->ffi->bart_acceptance_record($model, $out));
    }

    /** @param callable(CData, CData): int $call gets the model and where the result goes */
    private function record(callable $call): Matrix
    {
        $rows = $this->numIterations() + 1;
        $columns = $this->numChains();
        $size = Native::size($rows, $columns);
        $out = $this->ffi->new('double[' . max(1, $size) . ']');
        Native::check($call($this->handle(), $out));
        return new Matrix($rows, $columns, FFI::string($out, 8 * $size));
    }

    /** Frees the model's memory now. Afterwards its methods throw a ClosedModelException. */
    public function close(): void
    {
        if ($this->model !== null) {
            $this->ffi->bart_free($this->model);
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

    /** @return array{int, CData, ?list<string>} for ModelChecks: BART_OF_MODEL of bart.h, the model and the labels by their codes */
    private function checked(): array
    {
        return [0, $this->handle(), $this->isClassification ? ($this->classLabels ?? ['0', '1']) : null];
    }

    /** @internal */
    public function handle(): CData
    {
        return $this->model ?? throw new ClosedModelException('the model is closed');
    }

    /**
     * @param callable(CData, CData, CData): int $call gets the model, the table and where the result goes
     * @return string the numbers of the result as bytes
     */
    private function results(DataTable $data, int $size, ?float $timeLimit, callable $call): string
    {
        $model = $this->handle();
        $out = $this->ffi->new('double[' . max(1, $size) . ']');
        $data->use(static fn (CData $table) => Native::run(static fn (): int => $call($model, $table, $out), null, $timeLimit, false));
        return $size === 0 ? '' : FFI::string($out, 8 * $size);
    }

    private function warn(DataTable $data, bool $verbose): void
    {
        $model = $this->handle();
        if ($verbose) {
            $data->use(fn (CData $table) => Native::warning(true, fn (?CData $buffer, CData $size): int =>
                $this->ffi->bart_new_data_warning($model, $table, $buffer, $size)));
        }
    }

    private function intervals(DataTable $data, ?float $timeLimit, callable $call): Intervals
    {
        $ends = Native::unpackDoubles($this->results($data, 2 * $data->rows, $timeLimit, $call));
        return new Intervals(array_slice($ends, 0, $data->rows), array_slice($ends, $data->rows));
    }

    /** The rows of a matrix that C gives column by column. */
    private static function rows(array $values, int $rows, int $columns): array
    {
        $out = [];
        for ($i = 0; $i < $rows; $i++) {
            $row = [];
            for ($j = 0; $j < $columns; $j++) {
                $row[] = $values[$i + $rows * $j];
            }
            $out[] = $row;
        }
        return $out;
    }
}
