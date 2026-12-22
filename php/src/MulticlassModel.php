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
    private const METHODS = ['sequential', 'probit_independent', 'probit'];

    private ?CData $model;
    private readonly FFI $ffi;
    public readonly ModelKind $kind;
    /** "sequential", "probit_independent" or "probit" */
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
        $columns = [];
        for ($j = 0, $p = $ffi->bart_multiclass_num_columns($model); $j < $p; $j++) {
            $levels = [];
            for ($l = 0, $k = $ffi->bart_multiclass_column_num_levels($model, $j); $l < $k; $l++) {
                $levels[] = (string) $ffi->bart_multiclass_column_level($model, $j, $l);
            }
            $columns[] = new TrainingColumn((string) $ffi->bart_multiclass_column_name($model, $j), $levels);
        }
        $this->trainingColumns = $columns;
    }

    /**
     * Builds a model.
     *
     * @param Response|array<string|int|bool> $response Response::classes() of three or more classes, or the class of every row
     * @param ?Options $options the settings of the fits; null: the defaults
     * @param ?MulticlassOptions $multiclassOptions the method and its settings; null: the defaults
     * @param ?callable(float): mixed $progress as for Model::fit()
     */
    public static function fit(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        ?MulticlassOptions $multiclassOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): self {
        $response = $response instanceof Response ? $response : Response::classes($response);
        if (!$response->isMulticlass()) {
            throw new \InvalidArgumentException('a multiclass model needs three or more classes; use Model::fit() for two');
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
        $out = $ffi->new('bart_multiclass*');
        $data->use(static fn (CData $table) => Native::run(static fn (?CData $callback): int =>
            $ffi->bart_fit_multiclass($table, $y, $labels, count($classes), FFI::addr($o), FFI::addr($m), Native::threads($numThreads), $callback, null,
                FFI::addr($out)), $progress, $timeLimit));
        unset($keep, $keepToo, $texts);
        return new self($out);
    }

    /** Reads a multiclass model that this or any other package of bartMachine's engine, or R's bart_machine_save(), saved. */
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
        $out = $ffi->new('bart_multiclass*');
        $buffer = $ffi->new('unsigned char[' . max(1, strlen($bytes)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($buffer, $bytes, strlen($bytes));
        }
        Native::check($ffi->bart_multiclass_deserialize($buffer, strlen($bytes), FFI::addr($out)));
        return new self($out);
    }

    /** Saves the model (version 3 of the model file, with the class labels), which the packages of every language and R read. */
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

    /** The posterior mean probability of every class at every row: a row per row of the data and a column per class (classLabels). */
    public function probabilities(DataTable $data, int $numThreads = 1, ?float $timeLimit = null): Matrix
    {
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
     * @return array<string, Matrix> by class: a row per row of the data and a column per draw
     */
    public function probabilityDraws(DataTable $data, int $numThreads = 1, ?float $timeLimit = null): array
    {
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
     * Central intervals of the probability of every class.
     *
     * @return array<string, Intervals> by class
     */
    public function credibleIntervals(DataTable $data, float $confLevel = 0.95, int $numThreads = 1, ?float $timeLimit = null): array
    {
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
     * @return list<string>
     */
    public function classify(DataTable $data, int $numThreads = 1, ?float $timeLimit = null): array
    {
        $p = $this->probabilities($data, $numThreads, $timeLimit);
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
     * @return string the text, ending in a newline
     */
    public function summary(): string
    {
        $model = $this->handle();
        $size = $this->ffi->new('size_t');
        Native::check($this->ffi->bart_multiclass_summary($model, null, FFI::addr($size)));
        $buffer = $this->ffi->new('char[' . max(1, $size->cdata) . ']');
        Native::check($this->ffi->bart_multiclass_summary($model, $buffer, FFI::addr($size)));
        return FFI::string($buffer, $size->cdata - 1);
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
     * @param Matrix $probabilities a row per row and a column per class, as probabilities() gives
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

    /** @internal */
    public function handle(): CData
    {
        return $this->model ?? throw new ClosedModelException('the model is closed');
    }
}
