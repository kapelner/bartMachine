<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/** What builds many models: cross-validation, the choice of the settings by it, the permutation test and variable selection. */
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
     * How the engine's library was built (what R's bart_machine_build_info() gives of it): version, compiler, openmp (true or false), kernels (the
     * vectorized version of the inner loops in use on this processor) and fast_math (always false).
     *
     * @return array<string, string>
     */
    public static function buildInfo(): array
    {
        $info = [];
        foreach (explode("\n", trim(Native::textOf(static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_build_info($buffer, $size)))) as $line) {
            [$name, $value] = explode('=', $line, 2);
            $info[$name] = $value;
        }
        return $info;
    }

    /**
     * The mean of numbers as R's summaries compute it, such as the average of the draws of sigma^2 (Model::sigsqs()): a plain sum in order,
     * divided once by the count (the engine's reduction, the same bits as R on every platform).
     *
     * @param list<int|float> $values
     */
    public static function mean(array $values): float
    {
        return Native::reduce(pack('d*', ...array_map(floatval(...), $values)), count($values), 1, false, true, false)[0];
    }

    /**
     * More models of the same data with the same settings, with other trees: with the model that Model::fit() builds from these data and settings
     * first, they are R's bartMachineArr(model, R = $numModels + 1), to the last bit (their seeds follow from the settings' seed). Average their
     * predictions with averagePrediction().
     *
     * @param Response|array<int|float> $response as for Model::fit()
     * @param ?Options $options the settings; null for the defaults
     * @param int $numModels how many more models: 9 by default, which with the model itself are R's default of 10
     * @param ?callable(float): mixed $progress as for Model::fit()
     * @return list<Model>
     */
    public static function replicates(DataTable $data, Response|array $response, ?Options $options = null, int $numModels = 9, int $numThreads = 1,
        ?callable $progress = null, ?float $timeLimit = null): array
    {
        $response = self::response($response);
        if ($numModels < 1) {
            throw new \InvalidArgumentException('numModels must be at least 1');
        }
        if ($response->isMulticlass()) {
            throw new \InvalidArgumentException('replicates are of regression and classification models, not of ' . count($response->classes) . ' classes');
        }
        $out = Library::ffi()->new("bart_model*[$numModels]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_replicates($table, $y, FFI::addr($o), $numModels, Native::threads($numThreads), $callback, null, $out));
        $models = [];
        for ($i = 0; $i < $numModels; $i++) {
            $models[] = Model::of($out[$i], $response->labels);
        }
        return $models;
    }

    /**
     * R's bartMachineArr: the model of these data and settings and $numModels - 1 more with other trees, to the last bit R's
     * bartMachineArr(bartMachine(...), R = $numModels). Average their predictions with averagePrediction(). With a model already built,
     * replicates() gives the others.
     *
     * @param Response|array<int|float> $response as for Model::fit()
     * @return list<Model>
     */
    public static function modelArray(DataTable $data, Response|array $response, ?Options $options = null, int $numModels = 10, int $numThreads = 1): array
    {
        return [Model::fit($data, $response, $options, $numThreads), ...self::replicates($data, $response, $options, $numModels - 1, $numThreads)];
    }

    /**
     * The average of the posterior means of several models at every row, as R's predict() of a bartMachineArr computes it (by the engine): for
     * example of models of the same data built with different seeds, which average over the modes of the posterior that each sampler visits.
     *
     * @param list<Model> $models models with the same columns, all for regression or all for classification
     * @return list<float> a value per row
     */
    public static function averagePrediction(array $models, DataTable $data, int $numThreads = 1, ?float $timeLimit = null): array
    {
        if ($models === []) {
            throw new \InvalidArgumentException('there are no models to average');
        }
        $ffi = Library::ffi();
        $handles = $ffi->new('bart_model*[' . count($models) . ']');
        foreach (array_values($models) as $i => $model) {
            if (!$model instanceof Model) {
                throw new \InvalidArgumentException('the models must be Model objects');
            }
            $handles[$i] = $model->handle();
        }
        $out = $ffi->new('double[' . max(1, $data->rows) . ']');
        $count = count($models);
        $threads = Native::threads($numThreads);
        $data->use(static fn (CData $table) => Native::run(static fn (): int =>
            $ffi->bart_average_prediction($handles, $count, $table, $threads, $out), null, $timeLimit, false));
        $result = Native::readDoubles($out, $data->rows);
        unset($models); // the models were kept alive until here
        return $result;
    }

    /**
     * The errors of predictions of a numeric response, computed by the engine as R's summary() (in sample) and k_fold_cv() (out of fold) compute them.
     *
     * @param list<int|float> $y the response
     * @param list<int|float> $prediction a prediction per value of the response
     */
    public static function regressionErrors(array $y, array $prediction): RegressionErrors
    {
        [$ys, $ps] = self::pair($y, $prediction);
        $out = Library::ffi()->new('double[4]');
        Native::check(Library::ffi()->bart_regression_errors($ys, $ps, count($y), $out));
        return new RegressionErrors($out[0], $out[1], $out[2], $out[3]);
    }

    /**
     * The errors of predicted probabilities of a binary response, computed by the engine as R's summary() (in sample) and k_fold_cv() (out of fold)
     * compute them.
     *
     * @param list<int|float> $y 1 for the class whose probability is given (R's first level, the target), 0 for the other
     * @param list<int|float> $probability the probability of that class per row
     * @param float $probRule the class is predicted where its probability is above this (R's prob_rule_class)
     */
    public static function classificationErrors(array $y, array $probability, float $probRule = 0.5): ClassificationErrors
    {
        [$ys, $ps] = self::pair($y, $probability);
        $ffi = Library::ffi();
        $counts = $ffi->new('int32_t[4]');
        $out = $ffi->new('double[3]');
        Native::check($ffi->bart_classification_errors($ys, $ps, count($y), $probRule, $counts, $out));
        return new ClassificationErrors([[$counts[0], $counts[1]], [$counts[2], $counts[3]]], $out[0], $out[1], $out[2]);
    }

    /** @return array{CData, CData} */
    private static function pair(array $y, array $prediction): array
    {
        if (count($y) !== count($prediction)) {
            throw new \InvalidArgumentException('there are ' . count($y) . ' responses and ' . count($prediction) . ' predictions');
        }
        return [Native::doubles(array_values($y)), Native::doubles(array_values($prediction))];
    }

    /**
     * Reads a model file of any kind: a Model for regression and classification, a WrapperModel for the models built on the fits, a
     * MulticlassModel for three or more classes, an ExtendedModel for those with more than trees, a BcfModel for causal forests.
     *
     * @param string $file a file that a package of bartMachine (any language, or R's bart_machine_save()) wrote
     */
    public static function load(string $file): Model|WrapperModel|MulticlassModel|ExtendedModel|BcfModel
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
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     */
    public static function fit(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): Model|MulticlassModel {
        $response = self::response($response);
        return $response->isMulticlass()
            ? MulticlassModel::fit($data, $response, $options, null, $numThreads, $progress, $timeLimit, $verbose)
            : Model::fit($data, $response, $options, $numThreads, $progress, $timeLimit, $verbose);
    }

    /**
     * R's bartMachineCV(): tries settings by cross-validation and builds the model of all rows with the best one: a Model for numbers or two classes, a
     * MulticlassModel (with the default method) for more classes. Model::fitCv() and MulticlassModel::fitCv() do the same for one kind.
     *
     * @param Response|array<int|float> $response as for Model::fit()
     * @param ?Options $options the settings that the cross-validation does not choose; null: the defaults
     * @param ?CvOptions $cvOptions the settings to try, the folds, the loss and the search; null: the defaults
     * @param ?callable(float): mixed $progress as for Model::fit()
     * @param bool $verbose whether to print what R prints of the settings with verbose = TRUE, line for line
     */
    public static function fitCv(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        ?CvOptions $cvOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): CvFit {
        $response = self::response($response);
        return $response->isMulticlass()
            ? MulticlassModel::fitCv($data, $response, $options, null, $cvOptions, $numThreads, $progress, $timeLimit, $verbose)
            : Model::fitCv($data, $response, $options, $cvOptions, $numThreads, $progress, $timeLimit, $verbose);
    }

    /** Reads a model of any kind from the content of its file. */
    public static function fromBytes(string $bytes): Model|WrapperModel|MulticlassModel|ExtendedModel|BcfModel
    {
        return match (self::kindOf($bytes)) {
            ModelKind::Regression, ModelKind::Classification => Model::fromBytes($bytes),
            ModelKind::MulticlassSequential, ModelKind::MulticlassProbitIndependent, ModelKind::MulticlassProbit => MulticlassModel::fromBytes($bytes),
            ModelKind::LinearPart, ModelKind::RandomIntercepts, ModelKind::Ordinal, ModelKind::Heteroskedastic, ModelKind::Censored =>
                ExtendedModel::fromBytes($bytes),
            ModelKind::Bcf => BcfModel::fromBytes($bytes),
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
     * R's k_fold_cv() at every combination of the values of a grid: predicts every row by models that did not see it. As in R, a fold's model of a
     * regression has one chain unless numChains is set.
     *
     * @param Response|array<int|float> $response
     * @param Options $options the settings that the grid does not change
     * @param array{k?: list<float>, q?: list<float>, nu?: list<float>, alpha?: list<float>, numTrees?: list<int>}|list<array<string, list<int|float>>> $grid
     *     the values to compare. In this order of the settings, the last one changes fastest. A list of such grids, which must all set the same
     *     settings, is their points in their order: points that differ only in nu and q share their models when they are in one grid (as in R's
     *     bartMachineCV), so R's default grid for regression, with the pairs (3, 0.9), (3, 0.99) and (10, 0.75) of nu and q, is a list of three.
     * @param int|list<int> $folds the number of random folds (with a seed, always the same ones), or the fold of every row, from 0 to the number of
     *     folds - 1
     * @param string $loss for classification, the error that $oosError has and $best minimizes: "brier", "log" or "misclassification"
     * @param float $probRule the probability above which the positive class is predicted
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
        string $loss = 'brier',
        float $probRule = 0.5,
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
        [$fold, $numFolds] = is_array($folds) ? Native::folds($folds, $data->rows) : [null, $folds];
        $lossCode = CvOptions::lossCode($loss);
        $out = $ffi->new('bart_results*');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_k_fold_cv($table, $y, FFI::addr($o), FFI::addr($g), $fold, $numFolds, $lossCode, $probRule, Native::threads($numThreads), $callback,
                null, FFI::addr($out)));
        unset($keep);
        return CrossValidation::of(new Results($out), $response->labels, array_map(static fn (array $point): Options => $options->with(...$point), $points));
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
     * @param ?float $stopAlpha R's stop_alpha of cov_importance_test(): stop as soon as the p-value is above it whatever the remaining permutations
     *     give (the sequential p-value of Besag and Clifford 1991); the permuted fits are then those done. null: never stop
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
        ?float $stopAlpha = null,
    ): PermutationTest {
        $response = self::response($response);
        if ($response->isMulticlass()) {
            if ($stopAlpha !== null) {
                throw new \InvalidArgumentException('a test for three or more classes has no early stop, as in R');
            }
            return MulticlassModel::permutationTest($data, $response, $options, null, $columns, $numPermutations, $numThreads, $progress, $timeLimit);
        }
        $ffi = Library::ffi();
        $stopAfter = self::permutationStopAfter($stopAlpha ?? NAN, $numPermutations);
        $at = Native::ints(array_map($data->indexOf(...), array_values($columns)));
        $fit = $ffi->new('double');
        $p = $ffi->new('double');
        $done = $ffi->new('int32_t');
        $permuted = $ffi->new('double[' . max(1, $numPermutations) . ']');
        self::build($data, self::response($response), $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_permutation_test_ex($table, $y, FFI::addr($o), $at, count($columns), $numPermutations, $stopAfter, Native::threads($numThreads),
                $callback, null, FFI::addr($fit), $permuted, FFI::addr($done), FFI::addr($p)));
        return new PermutationTest($fit->cdata, Native::readDoubles($permuted, $done->cdata), $p->cdata);
    }

    /**
     * The number of permuted models at least as good as the model after which a permutation test with R's stop_alpha stops:
     * max(1, floor($stopAlpha * ($numPermutations + 1))), or 0 (never) for NAN.
     */
    public static function permutationStopAfter(float $stopAlpha, int $numPermutations): int
    {
        $ffi = Library::ffi();
        $out = $ffi->new('int32_t');
        Native::check($ffi->bart_permutation_stop_after($stopAlpha, $numPermutations, FFI::addr($out)));
        return $out->cdata;
    }

    /**
     * The residuals of the least-squares regression of y on the model matrix of the data (modelMatrix() with the default settings), as R's
     * linearity_test() computes them; NAN for rows with missing values, which the regression leaves out.
     *
     * @param list<int|float> $y the response
     * @return list<float> a residual per row
     */
    public static function olsResiduals(DataTable $data, array $y): array
    {
        if (count($y) !== $data->rows) {
            throw new \InvalidArgumentException('y has ' . count($y) . " values, the data {$data->rows} rows");
        }
        $ffi = Library::ffi();
        $values = Native::doubles(array_map(floatval(...), array_values($y)));
        $out = $ffi->new('double[' . max(1, $data->rows) . ']');
        $data->use(static fn (CData $table) => Native::check($ffi->bart_ols_residuals($table, $values, $out)));
        return Native::readDoubles($out, $data->rows);
    }

    /**
     * R's linearity_test(): whether BART finds anything in what a linear model leaves. A model of the residuals of olsResiduals() is compared
     * with models of null draws of them; a small p-value says that the response is not linear in the predictors.
     *
     * The null draws are sign flips, not permutations: each residual keeps its record and its size, divided by sqrt(1 - h_i) (h_i its leverage),
     * and gets a random sign, and the residuals of the same regression are taken again. If the noise is independent and symmetric about 0, a
     * random sign does not change its distribution whatever its variance, so the test keeps its level under heteroskedastic noise, which permuting
     * did not (the wild bootstrap: Wu 1986, Liu 1988, Mammen 1993; a sign-flip test: Hemerik, Goeman & Finos 2020; leverage scaling: Davidson &
     * Flachaire 2008; re-projection: Freedman & Lane 1983). It is exact for the noise and approximately so for the residuals, the more so the
     * smaller the leverages; strongly skewed noise can still look like non-linearity. In simulations (100 data sets, 19 draws) linear data were
     * rejected at 5% in 5% (n = 100) and 3% (n = 500) of data sets, heteroskedastic linear data in 7% and 8%.
     *
     * @param DataTable $data the predictors, without missing values
     * @param list<int|float> $y the response
     * @param ?float $stopAlpha R's stop_alpha: stop once the p-value is above it whatever the rest gives; null never to stop
     * @param ?callable(float): mixed $progress as for Model::fit()
     */
    public static function linearityTest(
        DataTable $data,
        array $y,
        ?Options $options = null,
        int $numPermutations = 100,
        ?float $stopAlpha = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): PermutationTest {
        if (count($y) !== $data->rows) {
            throw new \InvalidArgumentException('y has ' . count($y) . " values, the data {$data->rows} rows");
        }
        $stopAfter = self::permutationStopAfter($stopAlpha ?? NAN, $numPermutations);
        $fit = Library::ffi()->new('double');
        $p = Library::ffi()->new('double');
        $done = Library::ffi()->new('int32_t');
        $permuted = Library::ffi()->new('double[' . max(1, $numPermutations) . ']');
        self::build($data, Response::numeric($y), $options ?? new Options(), $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $values, CData $o, ?CData $callback): int =>
            $ffi->bart_linearity_test($table, $values, FFI::addr($o), $numPermutations, $stopAfter, Native::threads($numThreads), $callback, null,
                FFI::addr($fit), $permuted, FFI::addr($done), FFI::addr($p)));
        return new PermutationTest($fit->cdata, Native::readDoubles($permuted, $done->cdata), $p->cdata);
    }

    /**
     * The model matrix that the trees of a model of these data and settings split on (R's dummify_data() with the default settings): the numeric
     * columns, an indicator per level of every factor and, with useMissingData and missingIndicators, the indicators of missing values. Its columns
     * are featureNames(); NAN where a value is missing.
     *
     * @return Matrix a row per row of the data and a column per feature
     */
    public static function modelMatrix(DataTable $data, ?Options $options = null): Matrix
    {
        $ffi = Library::ffi();
        $options ??= new Options();
        $p = count(self::featureNames($data, $options));
        $n = $data->rows * $p;
        $out = $ffi->new('double[' . Native::size(max(1, $n)) . ']');
        $data->use(static function (CData $table) use ($ffi, $data, $options, $out): void {
            [$o, $keep] = $options->forCall($data, false);
            Native::check($ffi->bart_model_matrix($table, FFI::addr($o), $out));
            unset($keep);
        });
        return new Matrix($data->rows, $p, FFI::string($out, 8 * $n));
    }

    /**
     * Selects features by comparing how often the trees split on them with how often they do when the response is permuted (Bleich et al. 2014).
     *
     * The models always have uniform split probabilities, so $sparse in $options is ignored: the sparse prior piles the splits of every model, null
     * ones included, onto a few features, which raises the cutoffs until hardly anything is selected.
     *
     * How much the rules find depends on the data, and not always in the expected direction. In the package's calibration study
     * (calibration/inference/var_selection_study.R, 50 data sets per setting) the local rule found all five useful features of Friedman's function
     * with 250 and with 500 records, but the global max rule found 95% of them with 250 records and 89% with 500: with more records the weakest
     * useful feature fell below the global cutoff more often. With small linear effects the global rules found 30-40% of the useful features and in
     * classification 40-65%, where the local rule found 60-90%. The error rates kept to $alpha in every setting. This is a property of the
     * procedures, not of their implementation (run with the models of the R package dbarts they found the same): the global rules guard against any
     * false selection, which costs power for weak effects, so the local rule is the one to use when weak effects matter.
     *
     * @param Response|array<int|float> $response
     * @param Options $options the settings of the models, except for the number of trees
     * @param int $numReplicates the number of models whose shares of splits are averaged
     * @param int $numPermutations the number of models of a permuted response; nothing can be chosen if 1 / ($numPermutations + 1) > $alpha
     * @param int $numTrees the number of trees of every model: few, so that the features compete
     * @param float $alpha the level of the rules
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about too few permutations to select anything
     */
    public static function selectVariables(
        DataTable $data,
        Response|array $response,
        Options $options,
        int $numReplicates,
        int $numPermutations,
        int $numTrees,
        float $alpha = 0.05,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): VariableSelection {
        $ffi = Library::ffi();
        $response = self::response($response);
        Native::warning($verbose, static fn (?CData $buffer, CData $size): int =>
            $ffi->bart_permutations_warning($numPermutations, $alpha, $buffer, $size));
        $features = self::featureNames($data, $options, $response->isClassification());
        $p = count($features);
        $inclusion = $ffi->new("double[$p]");
        $chosen = $ffi->new('int32_t[' . 3 * $p . ']');
        $local = $ffi->new("double[$p]");
        $globalSe = $ffi->new("double[$p]");
        $globalMax = $ffi->new('double');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_select_variables_with_cutoffs($table, $y, FFI::addr($o), $numReplicates, $numPermutations, $numTrees, $alpha,
                Native::threads($numThreads), $callback, null, $inclusion, $chosen, $local, FFI::addr($globalMax), $globalSe));
        $flags = Native::readInts($chosen, 3 * $p);
        // the engine's order of the rules: local, global max, global SE
        $rule = static fn (int $r): array => array_values(array_filter($features, static fn (int $j): bool => $flags[$r * $p + $j] !== 0, ARRAY_FILTER_USE_KEY));
        return new VariableSelection($features, Native::readDoubles($inclusion, $p), $rule(0), $rule(2), $rule(1), Native::readDoubles($local, $p),
            Native::readDoubles($globalSe, $p), $globalMax->cdata);
    }

    /**
     * R's var_selection_by_permute_cv(): which of the three rules of selectVariables() selects the features that predict best out of fold, and what this
     * rule selects from all rows. The models that select have R's settings: one chain for regression, at most 250 iterations of burn-in, at least 100
     * samples, no sparse prior. For classification they have a chain per thread, as in R, so the result can depend on the number of threads.
     *
     * @param Response|array<int|float> $response
     * @param ?Options $options the settings of the models, except for the numbers of trees; null: the defaults
     * @param int|list<int> $folds the number of random folds (with a seed, always the same ones), or the fold of every row, from 0
     * @param int $numReplicates the number of models whose shares of splits are averaged
     * @param int $numPermutations the number of models of a permuted response
     * @param int $numTrees the number of trees of the models that select
     * @param float $alpha the level of the rules
     * @param int $numTreesFinal the number of trees of the models that predict
     * @param float $probRule classification: the probability above which the positive class is predicted
     * @param bool $verbose as for selectVariables()
     */
    public static function selectVariablesCv(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int|array $folds = 5,
        int $numReplicates = 5,
        int $numPermutations = 100,
        int $numTrees = 20,
        float $alpha = 0.05,
        int $numTreesFinal = 50,
        float $probRule = 0.5,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
    ): VariableSelectionCv {
        $ffi = Library::ffi();
        $response = self::response($response);
        Native::warning($verbose, static fn (?CData $buffer, CData $size): int =>
            $ffi->bart_permutations_warning($numPermutations, $alpha, $buffer, $size));
        [$fold, $numFolds] = is_array($folds) ? Native::folds($folds, $data->rows) : [null, $folds];
        $out = $ffi->new('bart_results*');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_select_variables_cv($table, $y, FFI::addr($o), $fold, $numFolds, $numReplicates, $numPermutations, $numTrees, $alpha, $numTreesFinal,
                $probRule, Native::threads($numThreads), $callback, null, FFI::addr($out)));
        $r = (new Results($out))->shifted(-1, 'folds');
        $features = self::featureNames($data, $options, $response->isClassification());
        $flags = $r->matrix('chosen');
        $chosen = [];
        foreach (VariableSelectionCv::METHODS as $rule => $name) {
            $of = $flags->column($rule);
            $chosen[$name] = array_values(array_filter($features, static fn (int $j): bool => $of[$j] !== 0.0, ARRAY_FILTER_USE_KEY));
        }
        return new VariableSelectionCv(VariableSelectionCv::METHODS[(int) $r->scalar('best_method')],
            array_map(static fn (int $j): string => $features[$j], $r->integers('important_vars_cv')), $r->matrix('error_by_method'), $r->integers('folds'),
            $features, $r->values('inclusion'), $chosen);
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
     * @param ?Options $options the settings of the models, except for the number of trees; null: the defaults
     * @param int $numReplicates the number of models
     * @param int $numTrees the number of trees of every model, in place of that of the options; the default is R's
     * @param bool $countTrees whether to count the trees that use a feature instead of the splits on it
     */
    public static function variableImportance(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numReplicates = 5,
        int $numTrees = 20,
        bool $countTrees = false,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): VariableImportance {
        $response = self::response($response);
        $options = ($options ?? new Options())->with(numTrees: $numTrees);
        $features = self::featureNames($data, $options, $response->isClassification());
        $size = Native::size(max(1, $numReplicates), count($features));
        $out = Library::ffi()->new("double[$size]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_replicate_inclusion($table, $y, FFI::addr($o), $numReplicates, (int) $countTrees, Native::threads($numThreads), $callback, null, $out));
        return new VariableImportance($features, new Matrix($numReplicates, count($features), FFI::string($out, 8 * $numReplicates * count($features))));
    }

    /**
     * How often pairs of features interact in models of the same data (R's interaction_investigator()).
     *
     * @param Response|array<int|float> $response
     * @param ?Options $options the settings of the models, except for the number of trees; null: the defaults
     * @param int $numReplicates the number of models
     * @param int $numTrees the number of trees of every model, in place of that of the options; the default is R's
     */
    public static function interactions(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numReplicates = 5,
        int $numTrees = 20,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): Interactions {
        $response = self::response($response);
        $options = ($options ?? new Options())->with(numTrees: $numTrees);
        $features = self::featureNames($data, $options, $response->isClassification());
        $p = count($features);
        $size = Native::size($p, $p);
        $mean = Library::ffi()->new("double[$size]");
        $sd = Library::ffi()->new("double[$size]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_replicate_interactions($table, $y, FFI::addr($o), $numReplicates, Native::threads($numThreads), $callback, null, $mean, $sd));
        return new Interactions($features, new Matrix($p, $p, FFI::string($mean, 8 * $size)), new Matrix($p, $p, FFI::string($sd, 8 * $size)), $numReplicates);
    }

    /**
     * The error of models with different numbers of trees (R's rmse_by_num_trees()). Regression only.
     *
     * @param Response|array<int|float> $response
     * @param ?Options $options the settings of the models, except for the number of trees; null: the defaults
     * @param list<int> $treeCounts the numbers of trees to compare; the defaults of this and the others are R's
     * @param int $numReplicates the number of models of every size
     * @param bool $inSample whether the error is that on the training data; otherwise on rows held out at random
     * @param float $holdoutShare the share of the rows that is held out
     * @return Matrix the root mean squared error of every replicate (rows) for every number of trees (columns)
     */
    public static function rmseByNumTrees(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        array $treeCounts = [5, 10, 20, 30, 40, 50, 100, 150, 200],
        int $numReplicates = 4,
        bool $inSample = false,
        float $holdoutShare = 0.3,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): Matrix {
        $counts = Native::ints(array_values($treeCounts));
        $size = Native::size(max(1, $numReplicates), max(1, count($treeCounts)));
        $out = Library::ffi()->new("double[$size]");
        self::build($data, self::response($response), $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_rmse_by_num_trees($table, $y, FFI::addr($o), $counts, count($treeCounts), $numReplicates, (int) $inSample, $holdoutShare,
                Native::threads($numThreads), $callback, null, $out));
        return new Matrix($numReplicates, count($treeCounts), FFI::string($out, 8 * $numReplicates * count($treeCounts)));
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
     * @param ?callable(CData, CData): void $before what to do first with the table and the options
     * @internal
     */
    public static function build(DataTable $data, Response $response, ?Options $options, ?callable $progress, ?float $timeLimit, callable $call,
        ?callable $before = null): void
    {
        if ($response->isMulticlass()) {
            throw new \InvalidArgumentException('this is for regression and two classes, not for a response of ' . count($response->classes) . ' classes');
        }
        if (count($response->values) !== $data->rows) {
            throw new \InvalidArgumentException('the response has ' . count($response->values) . " values, the data {$data->rows} rows");
        }
        $ffi = Library::ffi();
        $y = Native::doubles($response->values);
        [$o, $keep] = ($options ?? new Options())->forCall($data, $response->isClassification());
        $data->use(static function (CData $table) use ($ffi, $y, $o, $call, $before, $progress, $timeLimit): void {
            if ($before !== null) {
                $before($table, $o);
            }
            Native::run(static fn (?CData $callback): int => $call($ffi, $table, $y, $o, $callback), $progress, $timeLimit);
        });
        unset($keep);
    }
}
