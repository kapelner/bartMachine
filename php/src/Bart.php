<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/** What builds many models: cross-validation, the permutation test and variable selection. */
final class Bart
{
    private function __construct()
    {
    }

    /** The version of the engine, which is not that of this package. */
    public static function engineVersion(): string
    {
        return Library::ffi()->bart_version();
    }

    /**
     * Reads a model file of any kind: a Model for regression and classification, a WrapperModel for the models built on the fits, a
     * MulticlassModel for three or more classes.
     *
     * @param string $file a file that a package of bartMachine (any language, or R's bart_machine_save()) wrote
     */
    public static function load(string $file): Model|WrapperModel|MulticlassModel
    {
        $bytes = @file_get_contents($file);
        if ($bytes === false) {
            throw new BartException("cannot read the file $file");
        }
        return self::fromBytes($bytes);
    }

    /**
     * Builds a model as R's bartMachine() does: regression for numbers, classification for two classes, a MulticlassModel for more.
     *
     * @param Response|array<int|float> $response as for Model::fit()
     * @param ?callable(float): mixed $progress as for Model::fit()
     */
    public static function fit(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): Model|MulticlassModel {
        $response = self::response($response);
        return $response->isMulticlass()
            ? MulticlassModel::fit($data, $response, $options, null, $numThreads, $progress, $timeLimit)
            : Model::fit($data, $response, $options, $numThreads, $progress, $timeLimit);
    }

    /** Reads a model of any kind from the content of its file. */
    public static function fromBytes(string $bytes): Model|WrapperModel|MulticlassModel
    {
        return match (self::kindOf($bytes)) {
            ModelKind::Regression, ModelKind::Classification => Model::fromBytes($bytes),
            ModelKind::MulticlassSequential, ModelKind::MulticlassProbitIndependent, ModelKind::MulticlassProbit => MulticlassModel::fromBytes($bytes),
            default => WrapperModel::fromBytes($bytes),
        };
    }

    /** The kind of model that the content of a model file holds, without reading the model. */
    public static function kindOf(string $bytes): ModelKind
    {
        $ffi = Library::ffi();
        $buffer = $ffi->new('unsigned char[' . max(1, strlen($bytes)) . ']');
        if ($bytes !== '') {
            FFI::memcpy($buffer, $bytes, strlen($bytes));
        }
        $kind = $ffi->new('int32_t');
        Native::check($ffi->bart_kind_of($buffer, strlen($bytes), FFI::addr($kind)));
        return ModelKind::of($kind->cdata);
    }

    /**
     * Predicts every row by models that did not see it, at every combination of the values of a grid.
     *
     * @param Response|array<int|float> $response
     * @param Options $options the settings that the grid does not change
     * @param array{k?: list<float>, q?: list<float>, nu?: list<float>, alpha?: list<float>, numTrees?: list<int>}|list<array<string, list<int|float>>> $grid
     *     the values to compare. In this order of the settings, the last one changes fastest. A list of such grids, which must all set the same
     *     settings, is their points in their order: points that differ only in nu and q share their models when they are in one grid (as in R's
     *     bartMachineCV), so R's default grid for regression, with the pairs (3, 0.9), (3, 0.99) and (10, 0.75) of nu and q, is a list of three.
     * @param int|list<int> $folds the number of random folds (with a seed, always the same ones), or the fold of every row, from 1
     */
    public static function crossValidate(
        DataTable $data,
        Response|array $response,
        Options $options,
        array $grid,
        int|array $folds = 5,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): CrossValidation {
        $response = self::response($response);
        $parts = $grid !== [] && array_is_list($grid) ? $grid : [$grid];
        $points = [];
        foreach ($parts as $part) {
            if (!is_array($part) || array_diff(array_keys($part), array_keys($parts[0])) || array_diff(array_keys($parts[0]), array_keys($part))) {
                throw new \InvalidArgumentException('the grids of a list must set the same settings');
            }
            array_push($points, ...self::points($part));
        }
        $grid = $parts[0];
        $ffi = Library::ffi();
        $g = $ffi->new('bart_grid');
        $g->num_points = count($points);
        $keep = [];
        foreach (['k' => 'k', 'q' => 'q', 'nu' => 'nu', 'alpha' => 'alpha', 'numTrees' => 'num_trees'] as $setting => $member) {
            if (array_key_exists($setting, $grid)) {
                $values = array_column($points, $setting);
                $keep[] = $array = $setting === 'numTrees' ? Native::ints($values) : Native::doubles($values);
                $g->$member = $ffi->cast($setting === 'numTrees' ? 'const int32_t*' : 'const double*', FFI::addr($array));
            }
        }
        if (is_array($folds)) {
            if (count($folds) !== $data->rows) {
                throw new \InvalidArgumentException('there must be one fold per row');
            }
            $fold = Native::ints(array_values($folds));
            $numFolds = max($folds);
        } else {
            $fold = null;
            $numFolds = $folds;
        }
        $size = Native::size($data->rows, count($points));
        $out = $ffi->new("double[$size]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_cross_validate($table, $y, FFI::addr($o), FFI::addr($g), $fold, $numFolds, Native::threads($numThreads), $callback, null, $out));
        $predictions = new Matrix($data->rows, count($points), FFI::string($out, 8 * $size));
        $errors = [];
        foreach ($points as $at => $_) {
            $sum = 0.0;
            foreach ($predictions->column($at) as $i => $p) {
                $y = $response->values[$i];
                $sum += $response->isClassification() ? (($p > 0.5) === ($y === 1.0) ? 0 : 1) : ($p - $y) ** 2;
            }
            $errors[] = $response->isClassification() ? $sum / $data->rows : sqrt($sum / $data->rows);
        }
        return new CrossValidation($predictions, $errors, array_search(min($errors), $errors, true),
            array_map(static fn (array $point): Options => $options->with(...$point), $points));
    }

    /**
     * Every combination of the values of a grid.
     *
     * @param array<string, mixed> $grid
     * @return list<array<string, int|float>>
     */
    private static function points(array $grid): array
    {
        $points = [[]];
        foreach (['k', 'q', 'nu', 'alpha', 'numTrees'] as $setting) {
            if (!array_key_exists($setting, $grid)) {
                continue;
            }
            if (!is_array($grid[$setting]) || $grid[$setting] === []) {
                throw new \InvalidArgumentException("the grid has no values of $setting");
            }
            $longer = [];
            foreach ($points as $point) {
                foreach ($grid[$setting] as $value) {
                    $longer[] = $point + [$setting => $value];
                }
            }
            $points = $longer;
        }
        if ($unknown = array_diff(array_keys($grid), ['k', 'q', 'nu', 'alpha', 'numTrees'])) {
            throw new \InvalidArgumentException('a grid can have k, q, nu, alpha and numTrees, not ' . implode(', ', $unknown));
        }
        return $points;
    }

    /**
     * Tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted
     * together.
     *
     * @param Response|array<int|float> $response
     * @param list<string> $columns the names of the columns to test; none for all of them, by permuting the response
     * @param int $numPermutations the number of models of permuted data; the p-value is at least 1 / ($numPermutations + 1)
     */
    public static function permutationTest(
        DataTable $data,
        Response|array $response,
        Options $options,
        array $columns,
        int $numPermutations,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): PermutationTest {
        $ffi = Library::ffi();
        $at = Native::ints(array_map($data->indexOf(...), array_values($columns)));
        $fit = $ffi->new('double');
        $p = $ffi->new('double');
        $permuted = $ffi->new('double[' . max(1, $numPermutations) . ']');
        self::build($data, self::response($response), $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_permutation_test($table, $y, FFI::addr($o), $at, count($columns), $numPermutations, Native::threads($numThreads), $callback, null,
                FFI::addr($fit), $permuted, FFI::addr($p)));
        return new PermutationTest($fit->cdata, Native::readDoubles($permuted, max(0, $numPermutations)), $p->cdata);
    }

    /**
     * Selects features by comparing how often the trees split on them with how often they do when the response is permuted (Bleich et al. 2014).
     *
     * @param Response|array<int|float> $response
     * @param Options $options the settings of the models, except for the number of trees
     * @param int $numForAverage the number of models whose shares of splits are averaged
     * @param int $numPermutations the number of models of a permuted response; nothing can be chosen if 1 / ($numPermutations + 1) > $alpha
     * @param int $numTrees the number of trees of every model: few, so that the features compete
     * @param float $alpha the level of the rules
     */
    public static function selectVariables(
        DataTable $data,
        Response|array $response,
        Options $options,
        int $numForAverage,
        int $numPermutations,
        int $numTrees,
        float $alpha = 0.05,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): VariableSelection {
        $ffi = Library::ffi();
        $response = self::response($response);
        $features = self::featureNames($data, $options, $response->isClassification());
        $p = count($features);
        $inclusion = $ffi->new("double[$p]");
        $chosen = $ffi->new('int32_t[' . 3 * $p . ']');
        $local = $ffi->new("double[$p]");
        $globalSe = $ffi->new("double[$p]");
        $globalMax = $ffi->new('double');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_select_variables_with_cutoffs($table, $y, FFI::addr($o), $numForAverage, $numPermutations, $numTrees, $alpha,
                Native::threads($numThreads), $callback, null, $inclusion, $chosen, $local, FFI::addr($globalMax), $globalSe));
        $flags = Native::readInts($chosen, 3 * $p);
        // the engine's order of the rules: local, global max, global SE
        $rule = static fn (int $r): array => array_values(array_filter($features, static fn (int $j): bool => $flags[$r * $p + $j] !== 0, ARRAY_FILTER_USE_KEY));
        return new VariableSelection($features, Native::readDoubles($inclusion, $p), $rule(0), $rule(2), $rule(1), Native::readDoubles($local, $p),
            Native::readDoubles($globalSe, $p), $globalMax->cdata);
    }

    /**
     * The features that a model of these data would have.
     *
     * @return list<string>
     */
    public static function featureNames(DataTable $data, ?Options $options = null, bool $classification = false): array
    {
        $ffi = Library::ffi();
        $names = '';
        $data->use(static function (CData $table) use ($ffi, $data, $options, $classification, &$names): void {
            [$o, $keep] = ($options ?? new Options())->forCall($data, $classification);
            $size = $ffi->new('size_t');
            Native::check($ffi->bart_feature_names_of($table, FFI::addr($o), null, FFI::addr($size)));
            $buffer = $ffi->new('char[' . max(1, $size->cdata) . ']');
            Native::check($ffi->bart_feature_names_of($table, FFI::addr($o), $buffer, FFI::addr($size)));
            $names = FFI::string($buffer, $size->cdata);
            unset($keep);
        });
        return $names === '' ? [] : explode("\0", rtrim($names, "\0"));
    }

    /**
     * How much models of the same data use each feature (R's investigate_var_importance()).
     *
     * @param Response|array<int|float> $response
     * @param int $numModels the number of models
     * @param bool $countTrees whether to count the trees that use a feature instead of the splits on it
     */
    public static function variableImportance(
        DataTable $data,
        Response|array $response,
        Options $options,
        int $numModels,
        bool $countTrees = false,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): VariableImportance {
        $response = self::response($response);
        $features = self::featureNames($data, $options, $response->isClassification());
        $size = Native::size(max(1, $numModels), count($features));
        $out = Library::ffi()->new("double[$size]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_replicate_inclusion($table, $y, FFI::addr($o), $numModels, (int) $countTrees, Native::threads($numThreads), $callback, null, $out));
        return new VariableImportance($features, new Matrix($numModels, count($features), FFI::string($out, 8 * $numModels * count($features))));
    }

    /**
     * How often pairs of features interact in models of the same data (R's interaction_investigator()).
     *
     * @param Response|array<int|float> $response
     * @param int $numModels the number of models
     */
    public static function interactions(
        DataTable $data,
        Response|array $response,
        Options $options,
        int $numModels,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): Interactions {
        $response = self::response($response);
        $features = self::featureNames($data, $options, $response->isClassification());
        $p = count($features);
        $size = Native::size($p, $p);
        $mean = Library::ffi()->new("double[$size]");
        $sd = Library::ffi()->new("double[$size]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_replicate_interactions($table, $y, FFI::addr($o), $numModels, Native::threads($numThreads), $callback, null, $mean, $sd));
        return new Interactions($features, new Matrix($p, $p, FFI::string($mean, 8 * $size)), new Matrix($p, $p, FFI::string($sd, 8 * $size)), $numModels);
    }

    /**
     * The error of models with different numbers of trees (R's rmse_by_num_trees()). Regression only.
     *
     * @param Response|array<int|float> $response
     * @param Options $options the settings of the models, except for the number of trees
     * @param list<int> $numTrees the numbers of trees to compare
     * @param int $numReplicates the number of models of every size
     * @param bool $inSample whether the error is that on the training data; otherwise on rows held out at random
     * @param float $heldOut the share of the rows that is held out
     * @return Matrix the root mean squared error of every replicate (rows) for every number of trees (columns)
     */
    public static function rmseByNumTrees(
        DataTable $data,
        Response|array $response,
        Options $options,
        array $numTrees,
        int $numReplicates,
        bool $inSample = false,
        float $heldOut = 0.2,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): Matrix {
        $sizes = Native::ints(array_values($numTrees));
        $size = Native::size(max(1, $numReplicates), max(1, count($numTrees)));
        $out = Library::ffi()->new("double[$size]");
        self::build($data, self::response($response), $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_rmse_by_num_trees($table, $y, FFI::addr($o), $sizes, count($numTrees), $numReplicates, (int) $inSample, $heldOut,
                Native::threads($numThreads), $callback, null, $out));
        return new Matrix($numReplicates, count($numTrees), FFI::string($out, 8 * $numReplicates * count($numTrees)));
    }

    /**
     * The Shapiro-Wilk test of normality, for example of residuals.
     *
     * @param list<int|float> $x 3 to 5000 numbers
     */
    public static function shapiroWilk(array $x): ShapiroWilk
    {
        $ffi = Library::ffi();
        $w = $ffi->new('double');
        $p = $ffi->new('double');
        Native::check($ffi->bart_shapiro_wilk(Native::doubles(array_values($x)), count($x), FFI::addr($w), FFI::addr($p)));
        return new ShapiroWilk($w->cdata, $p->cdata);
    }

    /** @internal */
    public static function response(Response|array $response): Response
    {
        return $response instanceof Response ? $response : Response::numeric($response);
    }

    /**
     * A call of a function that builds models.
     *
     * @param callable(FFI, CData, CData, CData, ?CData): int $call gets the library, the table, the response, the options and the progress function
     * @internal
     */
    public static function build(DataTable $data, Response $response, ?Options $options, ?callable $progress, ?float $timeLimit, callable $call): void
    {
        if (count($response->values) !== $data->rows) {
            throw new \InvalidArgumentException('the response has ' . count($response->values) . " values, the data {$data->rows} rows");
        }
        $ffi = Library::ffi();
        $y = Native::doubles($response->values);
        [$o, $keep] = ($options ?? new Options())->forCall($data, $response->isClassification());
        $data->use(static fn (CData $table) => Native::run(static fn (?CData $callback): int => $call($ffi, $table, $y, $o, $callback), $progress, $timeLimit));
        unset($keep);
    }
}
