<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A model of three or more classes, as R's bartMachine() with a factor of more than two levels: K - 1 sequential binary probit models, the
 * multinomial probit with independent utilities (R's default), or with correlated utilities. The file holds the class labels, so a loaded model
 * has them. Its memory is freed when the object is destroyed, or by close().
 */
final class MulticlassModel
{
    use ModelChecks;

    private const METHODS = ['sequential', 'probit_independent', 'probit', 'logit'];

    private ?CData $model;
    private readonly FFI $ffi;
    public readonly ModelKind $kind;
    /** "sequential", "probit_independent", "probit" or "logit" */
    public readonly string $method;
    /** @var list<string> the classes, in the order of the columns of the probabilities */
    public readonly array $classLabels;
    /** The number of posterior draws */
    public readonly int $numDraws;
    /** The number of trees of every forest */
    public readonly int $numTrees;
    /** @var list<string> the class of every forest and then the last class: sequential, the order of the binary models; probit, the classes of the
     * utilities and then the reference class */
    public readonly array $classOrder;
    /** Probit: the class whose utility is 0; else null */
    public readonly ?string $referenceClass;
    /** @var list<string> the features that the trees split on */
    public readonly array $featureNames;
    /** @var list<TrainingColumn> the columns of the data that the model was built with, which new data need too */
    public readonly array $trainingColumns;

    private function __construct(CData $model)
    {
        $this->ffi = $ffi = Library::ffi();
        $this->model = $model;
        $this->kind = ModelKind::of($ffi->bart_multiclass_kind($model));
        $this->method = self::METHODS[$ffi->bart_multiclass_method($model)];
        $labels = [];
        for ($k = 0, $num = $ffi->bart_multiclass_num_classes($model); $k < $num; $k++) {
            $labels[] = (string) $ffi->bart_multiclass_class_label($model, $k);
        }
        $this->classLabels = $labels;
        $this->numDraws = $ffi->bart_multiclass_num_samples($model);
        $this->numTrees = $ffi->bart_multiclass_num_trees($model);
        $order = $ffi->new('int32_t[' . count($labels) . ']');
        $n = $ffi->bart_multiclass_class_order($model, $order);
        $this->classOrder = array_map(static fn (int $k): string => $labels[$k], Native::readInts($order, $n));
        $reference = $ffi->bart_multiclass_reference_class($model);
        $this->referenceClass = $reference < 0 ? null : $labels[$reference];
        $features = [];
        for ($j = 0, $p = $ffi->bart_multiclass_num_features($model); $j < $p; $j++) {
            $features[] = (string) $ffi->bart_multiclass_feature_name($model, $j);
        }
        $this->featureNames = $features;
        $covariates = [];
        for ($j = 0, $p = $ffi->bart_multiclass_num_columns($model); $j < $p; $j++) {
            $levels = [];
            for ($l = 0, $k = $ffi->bart_multiclass_column_num_levels($model, $j); $l < $k; $l++) {
                $levels[] = (string) $ffi->bart_multiclass_column_level($model, $j, $l);
            }
            $columns[] = new TrainingColumn((string) $ffi->bart_multiclass_column_name($model, $j), $levels);
        }
        $this->trainingColumns = $columns;
    }

    /** @internal takes over a model that the engine built */
    public static function of(CData $model): self
    {
        return new self($model);
    }

    /**
     * @param Response|array<string|int|bool> $response
     * @param callable(FFI, CData, CData, CData, int, CData, CData): void $call gets the library, the table, the codes and the labels of the classes, their
     *     number, and the addresses of the two structs of options
     * @internal
     */
    public static function build(DataTable $data, Response|array $response, ?Options $options, ?MulticlassOptions $multiclassOptions, callable $call): void
    {
        $response = $response instanceof Response ? $response : Response::classes($response);
        if (!$response->isMulticlass()) {
            throw new \InvalidArgumentException('a multiclass model needs three or more classes; use Bart::bartMachine() for two');
        }
        if (count($response->values) !== $data->rows) {
            throw new \InvalidArgumentException('the response has ' . count($response->values) . " values, the data {$data->rows} rows");
        }
        $ffi = Library::ffi();
        $classes = $response->classes;
        $y = Native::ints(array_map(intval(...), $response->values));
        [$labels, $texts] = DataTable::texts($classes);
        [$o, $keep] = ($options ?? new Options())->forCall($data, false);
        [$m, $keepToo] = ($multiclassOptions ?? new MulticlassOptions())->forCall($classes);
        $data->use(static fn (CData $table) => $call($ffi, $table, $y, $labels, count($classes), FFI::addr($o), FFI::addr($m)));
        unset($keep, $keepToo, $texts);
    }

    /** Reads a model from the bytes that toBytes() gives. */
    public static function fromBytes(string $bytes): self
    {
        $ffi = Library::ffi();
        $out = $ffi->new('bart_multiclass*');
        $buffer = $ffi->new('unsigned char[' . max(1, strlen($bytes)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($buffer, $bytes, strlen($bytes));
        }
        Native::check($ffi->bart_multiclass_deserialize($buffer, strlen($bytes), FFI::addr($out)));
        return new self($out);
    }

    /** Saves the model (version 3 of the model file, with the class labels), which the packages of every language and R read. */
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
        Native::check($this->ffi->bart_multiclass_serialize($model, null, FFI::addr($size)));
        $buffer = $this->ffi->new('unsigned char[' . max(1, $size->cdata) . ']');
        Native::check($this->ffi->bart_multiclass_serialize($model, $buffer, FFI::addr($size)));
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
        $loaded->model = null;
    }

    /**
     * The posterior mean probability of every class at every row: a row per row of the data and a column per class (classLabels).
     *
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about columns and levels that the training data did not have
     */
    public function predict(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): Matrix
    {
        $this->warn($data, $verbose);
        $model = $this->handle();
        $k = count($this->classLabels);
        $size = Native::size($data->rows, $k);
        $out = $this->ffi->new('double[' . max(1, $size) . ']');
        $data->use(fn (CData $table) => Native::run(fn (): int =>
            $this->ffi->bart_multiclass_probabilities($model, $table, Native::threads($numThreads), $out, null), null, $timeLimit, false));
        return new Matrix($data->rows, $k, FFI::string($out, 8 * $size));
    }

    /**
     * Every posterior draw of the probabilities of every class.
     *
     * @param bool $verbose as for predict()
     * @return array<string, Matrix> by class: a row per row of the data and a column per draw
     */
    public function bartMachineGetPosterior(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): array
    {
        $this->warn($data, $verbose);
        $model = $this->handle();
        $block = Native::size($data->rows, $this->numDraws);
        $size = Native::size($block, count($this->classLabels));
        $out = $this->ffi->new('double[' . max(1, $size) . ']');
        $data->use(fn (CData $table) => Native::run(fn (): int =>
            $this->ffi->bart_multiclass_probabilities($model, $table, Native::threads($numThreads), null, $out), null, $timeLimit, false));
        $bytes = FFI::string($out, 8 * $size);
        $draws = [];
        foreach ($this->classLabels as $k => $label) {
            $draws[$label] = new Matrix($data->rows, $this->numDraws, substr($bytes, 8 * $block * $k, 8 * $block));
        }
        return $draws;
    }

    /**
     * Partial dependence of the class probabilities on a feature (R's pd_plot()): the averages over the rows of the data when the feature has each of the values,
     * and a figure of a panel per class.
     *
     * @param DataTable $data the data to average over, such as the training data
     * @param string|int $j the feature: one of $featureNames, or its place among them, from 0
     * @param list<int|float> $values the values of the feature (R's levs are quantiles of it)
     * @param float $confLevel the probability of the credible band of the figure
     * @param bool $plot whether the result has the figure
     */
    public function pdPlot(DataTable $data, string|int $j, array $values, float $confLevel = 0.95, bool $plot = true, int $numThreads = 1,
        ?float $timeLimit = null): MulticlassPartialDependence
    {
        $at = Model::featureAt($this->featureNames, $j);
        $values = array_map(floatval(...), array_values($values));
        $model = $this->handle();
        $v = Native::doubles($values);
        $block = Native::size(count($values), $this->numDraws);
        $size = Native::size($block, count($this->classLabels));
        $out = $this->ffi->new('double[' . max(1, $size) . ']');
        $data->use(fn (CData $table) => Native::run(fn (): int =>
            $this->ffi->bart_multiclass_partial_dependence($model, $table, $at, $v, count($values), Native::threads($numThreads), $out), null, $timeLimit, false));
        $bytes = FFI::string($out, 8 * $size);
        $averages = [];
        foreach ($this->classLabels as $k => $label) {
            $averages[$label] = new Matrix(count($values), $this->numDraws, substr($bytes, 8 * $block * $k, 8 * $block));
        }
        return new MulticlassPartialDependence($values, $averages,
            $plot ? Plots::pdPlotMulticlass($values, $averages, $this->featureNames[$at], $confLevel) : null);
    }

    /**
     * R's bart_predict_for_test_data() for three or more classes: the predictions of rows whose class is known, and their errors, those of errors().
     *
     * @param list<string|int|bool> $newY the class of every row
     * @param bool $verbose as for predict()
     */
    public function bartPredictForTestData(DataTable $newData, array $newY, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false): MulticlassTestPredictions
    {
        if (count($newY) !== $newData->rows) {
            throw new \InvalidArgumentException('newY has ' . count($newY) . " values, the data {$newData->rows} rows");
        }
        $names = Response::knownNames($newY, $this->classLabels);
        $pHat = $this->predict($newData, $numThreads, $timeLimit, $verbose);
        return new MulticlassTestPredictions($this->mostProbable($pHat), $pHat, self::errors($names, $pHat, $this->classLabels));
    }

    /**
     * How much every forest of the model uses each feature (R's investigate_var_importance() of a multiclass model, which fits no other models). A loaded model
     * has it too.
     *
     * @param CountType $type what to count: the splits on a feature or the trees that split on it
     */
    public function investigateVarImportance(CountType $type = CountType::Splits): MulticlassImportance
    {
        $out = $this->ffi->new('bart_results*');
        Native::check($this->ffi->bart_multiclass_inclusion($this->handle(), (int) ($type === CountType::Trees), FFI::addr($out)));
        $r = new Results($out);
        $suffix = $this->method === 'sequential' ? ' vs later' : '';
        $forests = array_map(fn (int $k): string => $this->classLabels[$k] . $suffix, $r->integers('forest_class'));
        return new MulticlassImportance($this->featureNames, $forests, $r->matrix('by_forest'), $r->values('mean'));
    }

    /**
     * R's cov_importance_test() for three or more classes: compares the in-sample multiclass Brier score of the model of the data with those of models of
     * permuted data. R has no early stop here.
     *
     * @param Response $response of three or more classes
     * @param list<string> $covariates the columns whose rows are permuted together; empty to permute the response instead
     * @param ?callable(float): mixed $progress as for Bart::bartMachine()
     * @return PermutationTest the scores and the p-value; the smaller a score, the better the fit
     */
    public static function covImportanceTest(
        DataTable $data,
        Response $response,
        ?Options $options = null,
        ?MulticlassOptions $multiclassOptions = null,
        array $covariates = [],
        int $numPermutations = 100,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): PermutationTest {
        $ffi = Library::ffi();
        $at = Native::ints(array_map($data->indexOf(...), array_values($covariates)));
        [$fit, $p] = [$ffi->new('double'), $ffi->new('double')];
        $permuted = $ffi->new('double[' . max(1, $numPermutations) . ']');
        self::build($data, $response, $options, $multiclassOptions, static function (FFI $ffi, CData $table, CData $y, CData $labels, int $numClasses, CData $o,
            CData $m) use ($at, $covariates, $numPermutations, $numThreads, $fit, $permuted, $p, $progress, $timeLimit): void {
            Native::run(static fn (?CData $callback): int => $ffi->bart_multiclass_permutation_test($table, $y, $labels, $numClasses, $o, $m, $at, count($covariates),
                $numPermutations, Native::threads($numThreads), $callback, null, FFI::addr($fit), $permuted, FFI::addr($p)), $progress, $timeLimit);
        });
        return new PermutationTest($fit->cdata, Native::readDoubles($permuted, $numPermutations), $p->cdata);
    }

    /**
     * Central intervals of the probability of every class.
     *
     * @param bool $verbose as for predict()
     * @return array<string, Intervals> by class
     */
    public function calcCredibleIntervals(DataTable $data, float $confLevel = 0.95, int $numThreads = 1, ?float $timeLimit = null,
        bool $verbose = false): array
    {
        $this->warn($data, $verbose);
        $model = $this->handle();
        $n = $data->rows;
        $size = Native::size(2 * $n, count($this->classLabels));
        $out = $this->ffi->new('double[' . max(1, $size) . ']');
        $data->use(fn (CData $table) => Native::run(fn (): int =>
            $this->ffi->bart_multiclass_credible_intervals($model, $table, $confLevel, Native::threads($numThreads), $out), null, $timeLimit, false));
        $all = Native::readDoubles($out, $size);
        $intervals = [];
        foreach ($this->classLabels as $k => $label) {
            $intervals[$label] = new Intervals(array_slice($all, 2 * $n * $k, $n), array_slice($all, 2 * $n * $k + $n, $n));
        }
        return $intervals;
    }

    /**
     * The most probable class of every row.
     *
     * @param bool $verbose as for predict()
     * @return list<string>
     */
    public function predictClass(DataTable $data, int $numThreads = 1, ?float $timeLimit = null, bool $verbose = false): array
    {
        return $this->mostProbable($this->predict($data, $numThreads, $timeLimit, $verbose));
    }

    /** @return list<string> */
    private function mostProbable(Matrix $p): array
    {
        $out = [];
        for ($i = 0; $i < $p->rows; $i++) {
            $row = $p->row($i);
            $out[] = $this->classLabels[array_search(max($row), $row, true)];
        }
        return $out;
    }

    /**
     * The text R's summary() and print() show for the model, line for line: the method, the order of the classes or the reference class and the
     * mean covariance of the utilities, the size of the training data, how long the build took and the in-sample confusion matrix. A model that was
     * loaded does not keep its training data, so its text says so, as in R.
     *
     * @param ?DataTable $newData rows that the model was not fitted to (this is not checked), for the held-out errors as R's summary(new_data = , new_y = ): the share misclassified
     *     and the multiclass Brier score; null: none
     * @param ?list<int|float|string|bool> $newY their responses
     * @param int $numThreads the threads of the predictions of these rows
     * @return string the text, ending in a newline
     */
    public function summary(?DataTable $newData = null, ?array $newY = null, int $numThreads = 1): string
    {
        $model = $this->handle();
        $text = Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_multiclass_summary($model, $buffer, $size));
        return $this->heldOut($newData, $newY, $text, $numThreads)?->text ?? $text;
    }

    private function heldOut(?DataTable $newData, ?array $newY, string $text, int $numThreads): ?HeldOut
    {
        return HeldOut::of($newData, $newY, $text, $this->classLabels, true, fn (CData $table, CData $y, CData $out): int =>
            $this->ffi->bart_multiclass_held_out_errors($this->handle(), $table, $y, Native::threads($numThreads), $out));
    }

    /**
     * The list that R's summary() returns, the numbers behind summary(): n, num_trees, num_burn_in, num_samples, time_to_build and, unless the model was
     * loaded, confusion_matrix ((K + 1) x (K + 1)).
     *
     * @param ?DataTable $newData as for summary()
     * @param ?list<int|float|string|bool> $newY as for summary()
     */
    public function summaryValues(?DataTable $newData = null, ?array $newY = null, int $numThreads = 1): SummaryValues
    {
        $errors = $newData === null && $newY === null ? null : $this->heldOut($newData, $newY, $this->summary(), $numThreads)->errors;
        $out = $this->ffi->new('bart_results*');
        Native::check($this->ffi->bart_multiclass_summary_values($this->handle(), FFI::addr($out)));
        return new SummaryValues(Bart::engineVersion(), 'multiclass', null, $this->classLabels, $this->method, (new Results($out))->with($errors));
    }

    /**
     * R's bart_machine_convergence_diagnostics() of a multiclass model and its print(): the number of leaves of every forest and the probability of every
     * class at the rows. The results are those of a Model and class, the place of the class of each quantity in $classLabels, from 0 (for the leaves,
     * that of the forest). Only for a model that this script built: a file has no record of the chains.
     *
     * @param ?DataTable $training the data the model was fitted to, to check the probabilities at training rows; null not to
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
            $ffi->bart_multiclass_convergence_diagnostics($model, $table, $count, $at, $rhatThreshold, $gewekeFrac1, $gewekeFrac2, $gewekeZThreshold,
                Native::threads($numThreads), $out),
            static fn (CData $results, ?CData $buffer, CData $size): int =>
                $ffi->bart_multiclass_convergence_text($model, $results, $maxRowsShown, $buffer, $size));
    }

    private function warn(DataTable $data, bool $verbose): void
    {
        $model = $this->handle();
        if ($verbose) {
            $data->use(fn (CData $table) => Native::warning(true, fn (?CData $buffer, CData $size): int =>
                $this->ffi->bart_multiclass_new_data_warning($model, $table, $buffer, $size)));
        }
    }

    /**
     * What fitting gives (none after loading): p_hat_train (n x K), counts (K x K, actual by predicted), misclassified, brier, log_loss of the
     * in-sample probabilities, num_leaves_1, ... per forest and, for the probit, sigma22.
     */
    public function fitResults(): Results
    {
        $model = $this->handle();
        $out = $this->ffi->new('bart_results*');
        Native::check($this->ffi->bart_multiclass_fit_results($model, FFI::addr($out)));
        return new Results($out);
    }

    /**
     * Probit: the covariance of the utilities of every kept draw, in the order of classOrder.
     *
     * @return list<Matrix> a (K - 1) x (K - 1) matrix per draw
     */
    public function covariances(): array
    {
        $model = $this->handle();
        if ($this->method !== 'probit') {
            // the engine gives nothing for the other methods, without an error
            throw new \InvalidArgumentException("a model of the method $this->method has no covariances; only the probit has");
        }
        $d = count($this->classLabels) - 1;
        $out = $this->ffi->new('double[' . max(1, $d * $d * $this->numDraws) . ']');
        Native::check($this->ffi->bart_multiclass_covariances($model, $out));
        $bytes = FFI::string($out, 8 * $d * $d * $this->numDraws);
        return array_map(static fn (int $s): Matrix => new Matrix($d, $d, substr($bytes, 8 * $d * $d * $s, 8 * $d * $d)), range(0, $this->numDraws - 1));
    }

    /**
     * The errors of probabilities for the classes: counts (K x K, actual by predicted), misclassified, brier, log_loss.
     *
     * @param array<string|int|bool> $y the class of every row
     * @param Matrix $probabilities a row per row and a column per class, as predict() gives
     * @param list<string> $classLabels the classes of the columns
     */
    public static function errors(array $y, Matrix $probabilities, array $classLabels): Results
    {
        $ffi = Library::ffi();
        $codes = [];
        foreach ($y as $v) {
            $at = array_search(is_bool($v) ? ($v ? 'true' : 'false') : (string) $v, $classLabels, true);
            $codes[] = $at === false ? throw new \InvalidArgumentException("\"$v\" is not one of the classes") : $at;
        }
        if (count($codes) !== $probabilities->rows || count($classLabels) !== $probabilities->columns) {
            throw new \InvalidArgumentException('the probabilities must have a row per class given and a column per class label');
        }
        $prob = $ffi->new('double[' . max(1, strlen($probabilities->bytes()) / 8) . ']');
        if ($probabilities->bytes() !== '') {
            FFI::memcpy($prob, $probabilities->bytes(), strlen($probabilities->bytes()));
        }
        $out = $ffi->new('bart_results*');
        Native::check($ffi->bart_multiclass_errors(Native::ints($codes), $prob, count($codes), count($classLabels), FFI::addr($out)));
        return new Results($out);
    }

    /** Frees the model's memory now. Afterwards its methods throw a ClosedModelException. */
    public function close(): void
    {
        if ($this->model !== null) {
            $this->ffi->bart_multiclass_free($this->model);
            $this->model = null;
        }
    }

    public function __destruct()
    {
        $this->close();
    }

    public function __clone()
    {
        $this->model = null;
        throw new \LogicException('a model cannot be cloned: use unserialize(serialize($model))');
    }

    /** @return array{int, CData, ?list<string>} for ModelChecks: BART_OF_MULTICLASS of bart.h, the model and the labels by their codes */
    private function checked(): array
    {
        return [2, $this->handle(), $this->classLabels];
    }

    /** @internal */
    public function handle(): CData
    {
        return $this->model ?? throw new ClosedModelException('the model is closed');
    }
}
