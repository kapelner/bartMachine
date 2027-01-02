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
    public static function bartMachineBuildInfo(): array
    {
        $info = [];
        foreach (explode("\n", trim(Native::textOf(static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_build_info($buffer, $size)))) as $line) {
            [$name, $value] = explode('=', $line, 2);
            $info[$name] = $value;
        }
        return $info;
    }

    /**
     * Chooses whether predictions, posterior draws and credible intervals are computed on a GPU, for all models of the process (R's set_bart_machine_gpu()).
     * It needs the GPU library, whose path is the environment variable BARTMACHINE_GPU_LIBRARY. The CPU does the work whenever a GPU cannot:
     * bartMachineGpuStatus() says why.
     *
     * @param string $gpu "auto" for the best one there is, "nvidia", "amd", "intel", "apple", or "off", with which a process starts
     */
    public static function setBartMachineGpu(string $gpu = 'auto'): void
    {
        Native::check(Library::ffi()->bart_set_gpu($gpu));
    }

    /** The GPU that predicted last, or CPU and why; before the first prediction, what would be used (R's bart_machine_gpu_status()). */
    public static function bartMachineGpuStatus(): string
    {
        return Native::textOf(static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_gpu_status($buffer, $size));
    }

    /**
     * The GPUs of this computer, best first (R's bart_machine_gpu_devices()); none without the GPU library. precision is double or single, integrated
     * whether it is part of the processor, which "auto" leaves out, and memory in bytes.
     *
     * @return list<array{name: string, vendor: string, backend: string, precision: string, integrated: bool, memory: int}>
     */
    public static function bartMachineGpuDevices(): array
    {
        $devices = [];
        foreach (explode("\n", Native::textOf(static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_gpu_devices($buffer, $size))) as $line) {
            if ($line !== '') {
                [$name, $vendor, $backend, $precision, $integrated, $memory] = explode("\t", $line);
                $devices[] = ['name' => $name, 'vendor' => $vendor, 'backend' => $backend, 'precision' => $precision, 'integrated' => $integrated === 'true',
                    'memory' => (int) $memory];
            }
        }
        return $devices;
    }

    /**
     * The mean of numbers as R's summaries compute it, such as the average of the draws of sigma^2 (Model::getSigsqs()): a plain sum in order,
     * divided once by the count (the engine's reduction, the same bits as R on every platform).
     *
     * @param list<int|float> $values
     */
    public static function mean(array $values): float
    {
        return Native::reduce(pack('d*', ...array_map(floatval(...), $values)), count($values), 1, false, true, false)[0];
    }

    /**
     * More models of the same data with the same settings, with other trees: with the model that bartMachine() builds from these data and settings
     * first, they are R's bartMachineArr(model, R = $numModels + 1), to the last bit (their seeds follow from the settings' seed). Average their
     * predictions with predictBartMachineArr().
     *
     * @param Response|array<int|float> $response as for bartMachine()
     * @param ?Options $options the settings; null for the defaults
     * @param int $numModels how many more models: 9 by default, which with the model itself are R's default of 10
     * @param ?callable(float): mixed $progress as for bartMachine()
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
     * bartMachineArr(bartMachine(...), R = $numModels). Average their predictions with predictBartMachineArr(). With a model already built,
     * replicates() gives the others.
     *
     * @param Response|array<int|float> $response as for bartMachine()
     * @return list<Model>
     */
    public static function bartMachineArr(DataTable $data, Response|array $response, ?Options $options = null, int $numModels = 10, int $numThreads = 1): array
    {
        $others = self::replicates($data, $response, $options, $numModels - 1, $numThreads); // it refuses three or more classes
        return [self::bartMachine($data, $response, $options, $numThreads), ...$others];
    }

    /**
     * The average of the posterior means of several models at every row, as R's predict() of a bartMachineArr computes it (by the engine): for
     * example of models of the same data built with different seeds, which average over the modes of the posterior that each sampler visits.
     *
     * @param list<Model> $models models with the same columns, all for regression or all for classification
     * @return list<float> a value per row
     */
    public static function predictBartMachineArr(array $models, DataTable $data, int $numThreads = 1, ?float $timeLimit = null): array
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

    /** @internal */
    public static function quantileErrors(array $y, array $prediction, float $quantile): QuantileErrors
    {
        [$ys, $ps] = self::pair($y, $prediction);
        $out = Library::ffi()->new('double[3]');
        Native::check(Library::ffi()->bart_quantile_errors($ys, $ps, count($y), $quantile, $out));
        return new QuantileErrors($out[0], $out[1], $out[2]);
    }

    /**
     * The errors of predicted probabilities of a binary response, computed by the engine as R's summary() (in sample) and k_fold_cv() (out of fold)
     * compute them.
     *
     * @param list<int|float> $y 1 for the class whose probability is given (R's first level, the target), 0 for the other
     * @param list<int|float> $probability the probability of that class per row
     * @param float $probRuleClass the class is predicted where its probability is above this (R's prob_rule_class)
     */
    public static function classificationErrors(array $y, array $probability, float $probRuleClass = 0.5): ClassificationErrors
    {
        [$ys, $ps] = self::pair($y, $probability);
        $ffi = Library::ffi();
        $counts = $ffi->new('int32_t[4]');
        $out = $ffi->new('double[3]');
        Native::check($ffi->bart_classification_errors($ys, $ps, count($y), $probRuleClass, $counts, $out));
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
     * R's bartMachine(): builds a model, a Model for numbers (regression) and for two classes (classification), a MulticlassModel with the default method for
     * more classes; bartMachineMulticlass() takes the other methods.
     *
     * @param Response|array<int|float> $response what to predict, one value per row: numbers, or Response::classes()
     * @param ?Options $options null: the defaults
     * @param int $numThreads the most threads the engine uses
     * @param ?callable(float): mixed $progress is told the share of the work that is done; returning false stops the call. See
     *     docs/stopping.md before using it on a web server.
     * @param ?float $timeLimit seconds after which the call is stopped with an InterruptedException
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     * @param bool $printTreeIllustrations whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by
     *     side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and
     *     there are as many files as samples: use it with few trees and samples. Not for three or more classes, as in R.
     * @param bool $wait false returns a BartMachineBuild at once, while threads of the engine build the model: its bartMachineProgress() tells how far it is,
     *     bartMachineStop() ends it early and bartMachineWait() returns what wait: true returns. Without $progress and
     *     $timeLimit.
     */
    public static function bartMachine(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $printTreeIllustrations = false,
        bool $wait = true,
    ): Model|MulticlassModel|BartMachineBuild {
        $response = self::response($response);
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
            if ($response->isMulticlass()) {
                self::refuseTreeIllustrations($printTreeIllustrations);
                return self::bartMachineMulticlass($data, $response, $options, null, $numThreads, verbose: $verbose, wait: false);
            }
            $out = Library::ffi()->new('bart_build*');
            self::build($data, $response, $options, null, null, static fn (FFI $ffi, CData $table, CData $y, CData $o): int =>
                $ffi->bart_fit_start($table, $y, FFI::addr($o), Native::threads($numThreads), FFI::addr($out)),
                static fn (CData $table, CData $o) => self::printFitMessages($table, $o, $response, $verbose));
            $labels = $response->labels;
            return new BartMachineBuild($out, static fn (CData $build): Model => self::builtModel($build, $labels, $printTreeIllustrations, $verbose));
        }
        if ($response->isMulticlass()) {
            self::refuseTreeIllustrations($printTreeIllustrations);
            return self::bartMachineMulticlass($data, $response, $options, null, $numThreads, $progress, $timeLimit, $verbose);
        }
        $out = Library::ffi()->new('bart_model*');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_fit($table, $y, FFI::addr($o), Native::threads($numThreads), $callback, null, FFI::addr($out)),
            static fn (CData $table, CData $o) => self::printFitMessages($table, $o, $response, $verbose));
        $model = Model::of($out, $response->labels);
        self::illustrate($model, $printTreeIllustrations, $verbose, $timeLimit);
        return $model;
    }

    /**
     * R's bartMachineCV(): tries settings by cross-validation and builds the model of all rows with the best one, of the class that
     * bartMachine() chooses.
     *
     * @param Response|array<int|float> $response as for bartMachine()
     * @param ?Options $options the settings that the cross-validation does not choose; null: the defaults
     * @param ?CvOptions $cvOptions the settings to try, the folds, the loss and the search; null: the defaults
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose whether to print what R prints of the settings with verbose = TRUE, line for line
     * @param bool $printTreeIllustrations whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by
     *     side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and
     *     there are as many files as samples: use it with few trees and samples. Of the model that is built; not for three or more classes, as in R.
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal(). For regression, with $heteroskedastic all models have a noise whose
     *     standard deviation depends on the predictors, by a forest of $numVarianceTrees trees with the prior $variancePriorSd, which is also that of the heteroskedastic models that
     *     CvOptions::$heteroskedasticCvs compares with others; the other parts are not cross-validated. If the chosen setting is heteroskedastic, the model is an ExtendedModel.
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine(), whose bartMachineWait() returns the CvFit. Stopped during the cross-validation, it has none; later,
     *     the statistics are complete and the model has fewer draws.
     */
    public static function bartMachineCV(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        ?CvOptions $cvOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $printTreeIllustrations = false,
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
        bool $wait = true,
    ): CvFit|BartMachineBuild {
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
        }
        if ($labels !== null) {
            $fits = new OrdinalFits($data, $response, $labels, $options ?? new Options(), $extendedOptions);
            if (!$wait) {
                return self::cvBuild($fits->startCV($cvOptions ?? new CvOptions(), $numThreads), $verbose,
                    static fn (CData $build): ExtendedModel => self::builtExtended($build, $printTreeIllustrations, $verbose));
            }
            $fit = $fits->bartMachineCV($cvOptions ?? new CvOptions(), $numThreads, $progress, $timeLimit, $verbose);
            if ($printTreeIllustrations) {
                self::illustrate($fit->model->trees(), true, $verbose, $timeLimit);
            }
            return $fit;
        }
        $response = self::response($response);
        if ($response->isMulticlass()) {
            self::refuseTreeIllustrations($printTreeIllustrations);
            self::refuseHeteroskedastic($extendedOptions);
            return self::bartMachineMulticlassCV($data, $response, $options, null, $cvOptions, $numThreads, $progress, $timeLimit, $verbose, $wait);
        }
        if (!$wait) {
            return self::tuneInBackground('bart_fit_cv', $data, $response, $options, $extendedOptions, $cvOptions, $numThreads, $verbose, $printTreeIllustrations);
        }
        $fit = self::tune('bart_fit_cv', $data, $response, $options, $extendedOptions, $cvOptions, $numThreads, $progress, $timeLimit, $verbose);
        if ($printTreeIllustrations) {
            self::illustrate($fit->model instanceof ExtendedModel ? $fit->model->trees() : $fit->model, true, $verbose, $timeLimit);
        }
        return $fit;
    }

    /**
     * bartMachineCV() of a model of log(y): the options must have ResponseTransform::Log, unless the settings are heteroskedastic. The errors of the settings are those of
     * log(y), as in R, but "log_density" is of the density of y; the predictions of the model, an ExtendedModel, are on the scale of y. CvOptions::$heteroskedasticCvs and
     * $extendedOptions are as for bartMachineCV(): without ResponseTransform::Log the model is a Model if a setting with a constant variance is chosen.
     *
     * @param Response|array<int|float> $response the response, above 0
     * @param Options $options the settings that the cross-validation does not choose, with ResponseTransform::Log
     * @param ?CvOptions $cvOptions as for bartMachineCV()
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose as for bartMachineCV()
     * @param bool $printTreeIllustrations as for bartMachineCV(): the trees of the model that is built
     * @param ?ExtendedOptions $extendedOptions as for bartMachineCV() of a regression
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachineCV()
     */
    public static function bartMachineExtendedCV(
        DataTable $data,
        Response|array $response,
        Options $options,
        ?CvOptions $cvOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $printTreeIllustrations = false,
        ?ExtendedOptions $extendedOptions = null,
        bool $wait = true,
    ): CvFit|BartMachineBuild {
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
            return self::tuneInBackground('bart_fit_extended_cv', $data, self::response($response), $options, $extendedOptions, $cvOptions, $numThreads, $verbose,
                $printTreeIllustrations);
        }
        $fit = self::tune('bart_fit_extended_cv', $data, self::response($response), $options, $extendedOptions, $cvOptions, $numThreads, $progress, $timeLimit, $verbose);
        if ($printTreeIllustrations) {
            self::illustrate($fit->model instanceof ExtendedModel ? $fit->model->trees() : $fit->model, true, $verbose, $timeLimit);
        }
        return $fit;
    }

    /**
     * The settings of tune() for the engine: those of the cross-validation, those of the noise for bart_fit_regression_cv() or null for the other functions, and what they point to
     *
     * @return array{CData, ?CData, array<mixed>}
     */
    private static function tuning(DataTable $data, Response $response, ?ExtendedOptions $extendedOptions, ?CvOptions $cvOptions): array
    {
        if ($response->isClassification()) {
            self::refuseHeteroskedastic($extendedOptions);
        }
        $cvOptions ??= new CvOptions();
        [$cv, $keep] = $cvOptions->forCall($data->rows, heteroskedastic: $extendedOptions?->heteroskedastic ?? false);
        if ($response->isClassification() || ($extendedOptions === null && !in_array(true, $cvOptions->heteroskedasticCvs ?? [], true))) {
            return [$cv, null, [$keep]];
        }
        [$e, $keepParts] = ($extendedOptions ?? new ExtendedOptions())->forCall($response->values, $data->rows);
        $e->heteroskedastic = 0; // $cv has it, also for the messages
        return [$cv, $e, [$keep, $keepParts]];
    }

    /** tune() in the background */
    private static function tuneInBackground(string $function, DataTable $data, Response $response, ?Options $options, ?ExtendedOptions $extendedOptions, ?CvOptions $cvOptions,
        int $numThreads, bool $verbose, bool $printTreeIllustrations): BartMachineBuild
    {
        [$cv, $e, $keep] = self::tuning($data, $response, $extendedOptions, $cvOptions);
        $start = $e === null ? "{$function}_start" : 'bart_fit_regression_cv_start';
        $out = Library::ffi()->new('bart_build*');
        self::build($data, $response, $options, null, null, static fn (FFI $ffi, CData $table, CData $y, CData $o): int =>
            $ffi->$start(...[$table, $y, FFI::addr($o), ...($e === null ? [] : [FFI::addr($e)]), FFI::addr($cv), Native::threads($numThreads), FFI::addr($out)]));
        unset($keep);
        $labels = $response->labels;
        // no kind yet: the build ended before one was chosen, and the function for a plain model has the error
        return self::cvBuild($out, $verbose, static fn (CData $build): Model|ExtendedModel => Library::ffi()->bart_build_kind($build) === BartMachineBuild::OF_EXTENDED
            ? self::builtExtended($build, $printTreeIllustrations, $verbose) : self::builtModel($build, $labels, $printTreeIllustrations, $verbose));
    }

    /**
     * The build of a cross-validation, from the engine's.
     *
     * @param \Closure(CData): (Model|MulticlassModel|ExtendedModel) $model
     */
    private static function cvBuild(CData $build, bool $verbose, \Closure $model): BartMachineBuild
    {
        $made = new BartMachineBuild($build, static function (CData $build) use ($model): CvFit {
            $built = $model($build); // first: it has the error of a build without a model
            return CvFit::of($built, new Results(BartMachineBuild::made($build, 'stats', 'results')));
        });
        if ($verbose) {
            echo "bartMachine cross-validates in the background...\n";
        }
        return $made;
    }

    private static function builtModel(CData $build, ?array $labels, bool $printTreeIllustrations, bool $verbose): Model
    {
        $model = Model::of(BartMachineBuild::made($build, 'model'), $labels);
        self::illustrate($model, $printTreeIllustrations, $verbose, null);
        return $model;
    }

    private static function builtExtended(CData $build, bool $printTreeIllustrations, bool $verbose): ExtendedModel
    {
        $model = ExtendedModel::of(BartMachineBuild::made($build, 'extended'));
        if ($printTreeIllustrations) {
            self::illustrate($model->trees(), true, $verbose, null);
        }
        return $model;
    }

    /**
     * bartMachineCV() by bart_fit_cv() or bart_fit_extended_cv(), or for a regression by bart_fit_regression_cv() if there are extended options or a heteroskedastic model is
     * to be tried
     */
    private static function tune(string $function, DataTable $data, Response $response, ?Options $options, ?ExtendedOptions $extendedOptions, ?CvOptions $cvOptions,
        int $numThreads, ?callable $progress, ?float $timeLimit, bool $verbose): CvFit
    {
        $ffi = Library::ffi();
        [$cv, $e, $keep] = self::tuning($data, $response, $extendedOptions, $cvOptions);
        $plain = $ffi->new('bart_model*');
        $extended = $ffi->new('bart_extended*');
        $stats = $ffi->new('bart_results*');
        $say = static fn (CData $o, ?CData $found) => Native::message($verbose, static fn (?CData $buffer, CData $size): int =>
            $ffi->bart_cv_messages(FFI::addr($o), FFI::addr($cv), $found, $buffer, $size));
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $e !== null
                ? $ffi->bart_fit_regression_cv($table, $y, FFI::addr($o), FFI::addr($e), FFI::addr($cv), Native::threads($numThreads), $callback, null,
                    FFI::addr($plain), FFI::addr($extended), FFI::addr($stats))
                : $ffi->$function($table, $y, FFI::addr($o), FFI::addr($cv), Native::threads($numThreads), $callback, null,
                    FFI::addr($function === 'bart_fit_cv' ? $plain : $extended), FFI::addr($stats)),
            static fn (CData $table, CData $o) => $say($o, null));
        try {
            $model = FFI::isNull($extended) ? Model::of($plain, $response->labels) : ExtendedModel::of($extended); // the engine sets one of them
            [$o, $keepToo] = ($options ?? new Options())->forCall($data, $response->isClassification());
            $say($o, $stats);
        } finally {
            $results = new Results($stats);
        }
        unset($keep, $keepToo);
        $fit = CvFit::of($model, $results);
        if ($verbose) { // R's order: the settings, the chosen one, the messages of its model
            [$best, $keep] = ($options ?? new Options())->withBest($fit->cvStats, !$response->isClassification())->forCall($data, $response->isClassification());
            $data->use(static fn (CData $table) => self::printFitMessages($table, $best, $response, true));
            unset($keep);
        }
        return $fit;
    }

    /** Draws the trees of a model that was just built to files in the working directory, if asked for. */
    private static function illustrate(Model $model, bool $wanted, bool $verbose, ?float $timeLimit): void
    {
        if (!$wanted) {
            return;
        }
        $ffi = Library::ffi();
        $handle = $model->handle();
        Native::message($verbose, static fn (?CData $buffer, CData $size): int => $ffi->bart_tree_illustrations_message($handle, $buffer, $size));
        // PHP's working directory, which can differ from that of the process
        Native::run(static fn (?CData $callback): int => $ffi->bart_print_tree_illustrations($handle, getcwd() ?: '.', $callback, null), null, $timeLimit);
    }

    /** For the models that R does not draw. */
    private static function refuseTreeIllustrations(bool $wanted): void
    {
        if ($wanted) {
            throw new \InvalidArgumentException('printTreeIllustrations is not available for models of three or more classes');
        }
    }

    /** For the responses that have no noise whose variance could depend on the predictors. */
    private static function refuseHeteroskedastic(?ExtendedOptions $extendedOptions): void
    {
        if ($extendedOptions?->heteroskedastic) {
            throw new \InvalidArgumentException('heteroskedastic is for regression: it needs a numeric response');
        }
    }

    private static function printFitMessages(CData $table, CData $o, Response $response, bool $verbose): void
    {
        Native::message($verbose, static fn (?CData $buffer, CData $size): int =>
            Library::ffi()->bart_fit_messages($table, FFI::addr($o), $response->labels[1] ?? null, (int) ($response->integers && $o->response_transform === 0),
                $buffer, $size)); // the logarithms of integers are none
    }

    /**
     * Builds a model of three or more classes, by the method of the options.
     *
     * @param Response|array<string|int|bool> $response Response::classes() of three or more classes, or the class of every row
     * @param ?Options $options the settings of the fits; null: the defaults
     * @param ?MulticlassOptions $multiclassOptions the method and its settings; null: the defaults
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineMulticlass(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        ?MulticlassOptions $multiclassOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $wait = true,
    ): MulticlassModel|BartMachineBuild {
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
        }
        $out = Library::ffi()->new($wait ? 'bart_multiclass*' : 'bart_build*');
        MulticlassModel::build($data, $response, $options, $multiclassOptions, static function (FFI $ffi, CData $table, CData $y, CData $labels, int $numClasses,
            CData $o, CData $m) use ($out, $numThreads, $progress, $timeLimit, $verbose, $wait): void {
            Native::message($verbose, static fn (?CData $buffer, CData $size): int => $ffi->bart_multiclass_fit_messages($numClasses, $m, $buffer, $size));
            if (!$wait) {
                Native::check($ffi->bart_fit_multiclass_start($table, $y, $labels, $numClasses, $o, $m, Native::threads($numThreads), FFI::addr($out)));
                return;
            }
            Native::run(static fn (?CData $callback): int => $ffi->bart_fit_multiclass($table, $y, $labels, $numClasses, $o, $m, Native::threads($numThreads),
                $callback, null, FFI::addr($out)), $progress, $timeLimit);
        });
        return $wait ? MulticlassModel::of($out)
            : new BartMachineBuild($out, static fn (CData $build): MulticlassModel => MulticlassModel::of(BartMachineBuild::made($build, 'multiclass')));
    }

    /**
     * R's bartMachineCV() for three or more classes: tries every combination of numbers of trees, k and alpha by cross-validation and builds the model of
     * all rows with the best one. The other values of CvOptions and the searches are for regression and two classes. The models of the folds have the
     * settings of the model that is then built, so k is fixed unless sampleK is true.
     *
     * @param Response|array<string|int|bool> $response as for bartMachineMulticlass()
     * @param ?Options $options the settings that the cross-validation does not choose; null: the defaults
     * @param ?MulticlassOptions $multiclassOptions the method and its settings; null: the defaults
     * @param ?CvOptions $cvOptions the settings to try, the folds and the loss; null: the defaults
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose whether to print what R prints of the settings with verbose = TRUE, line for line
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachineCV()
     */
    public static function bartMachineMulticlassCV(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        ?MulticlassOptions $multiclassOptions = null,
        ?CvOptions $cvOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $wait = true,
    ): CvFit|BartMachineBuild {
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
            $out = Library::ffi()->new('bart_build*');
            MulticlassModel::build($data, $response, $options, $multiclassOptions, static function (FFI $ffi, CData $table, CData $y, CData $labels, int $numClasses,
                CData $o, CData $m) use ($data, $cvOptions, $numThreads, $out): void {
                [$cv, $keep] = ($cvOptions ?? new CvOptions())->forCall($data->rows);
                Native::check($ffi->bart_fit_multiclass_cv_start($table, $y, $labels, $numClasses, $o, $m, FFI::addr($cv), Native::threads($numThreads), FFI::addr($out)));
                unset($keep);
            });
            return self::cvBuild($out, $verbose, static fn (CData $build): MulticlassModel => MulticlassModel::of(BartMachineBuild::made($build, 'multiclass')));
        }
        $result = null;
        MulticlassModel::build($data, $response, $options, $multiclassOptions, static function (FFI $ffi, CData $table, CData $y, CData $labels, int $numClasses,
            CData $o, CData $m) use ($data, $cvOptions, $numThreads, $progress, $timeLimit, $verbose, &$result): void {
            [$cv, $keep] = ($cvOptions ?? new CvOptions())->forCall($data->rows);
            $out = $ffi->new('bart_multiclass*');
            $stats = $ffi->new('bart_results*');
            $say = static fn (?CData $found) => Native::message($verbose, static fn (?CData $buffer, CData $size): int =>
                $ffi->bart_multiclass_cv_messages($o, $m, FFI::addr($cv), $found, $buffer, $size));
            $say(null);
            Native::run(static fn (?CData $callback): int => $ffi->bart_fit_multiclass_cv($table, $y, $labels, $numClasses, $o, $m, FFI::addr($cv),
                Native::threads($numThreads), $callback, null, FFI::addr($out), FFI::addr($stats)), $progress, $timeLimit);
            try {
                $model = MulticlassModel::of($out);
                $say($stats);
                Native::message($verbose, static fn (?CData $buffer, CData $size): int => $ffi->bart_multiclass_fit_messages($numClasses, $m, $buffer, $size));
            } finally {
                $results = new Results($stats);
            }
            unset($keep);
            $result = CvFit::of($model, $results);
        });
        return $result;
    }

    /**
     * Builds a model of numbers or two classes with at least one of the parts of ExtendedOptions, or a model of log(y): the options then have
     * ResponseTransform::Log, which combines with all parts but censoring. Or a model of a quantile (Options::$quantile), which combines with linear covariates and random
     * intercepts, or with nonparametric errors (Options::$nonparametricErrors), which combine with linear covariates only.
     *
     * @param DataTable $data the predictors, with the linear covariates and the groups among them
     * @param Response|array<int|float> $response as for bartMachine()
     * @param ?Options $options the settings of the trees and the sampler, whose weights and interaction constraints are by the columns of the data; null: the
     *     defaults
     * @param ExtendedOptions $extendedOptions the parts
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     * @param bool $printTreeIllustrations whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by
     *     side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and
     *     there are as many files as samples: use it with few trees and samples. The trees of f(x), without the other parts of the model.
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineExtended(
        DataTable $data,
        Response|array $response,
        ?Options $options,
        ExtendedOptions $extendedOptions,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $printTreeIllustrations = false,
        bool $wait = true,
    ): ExtendedModel|BartMachineBuild {
        $response = self::response($response);
        $labels = $response->labels;
        [$names, $texts] = DataTable::texts($labels === null ? [] : [$labels[1], $labels[0]]);
        [$e, $keep] = $extendedOptions->forCall($labels === null ? $response->values : null, $data->rows);
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
            $out = Library::ffi()->new('bart_build*');
            self::build($data, $response, $options, null, null, static fn (FFI $ffi, CData $table, CData $y, CData $o): int =>
                $ffi->bart_fit_extended_start($table, $y, $labels === null ? null : $names, FFI::addr($o), FFI::addr($e), Native::threads($numThreads), FFI::addr($out)),
                static fn (CData $table, CData $o) => self::printExtendedFitMessages($table, $o, $e, false, $labels[1] ?? null, $response->integers, $verbose));
            unset($keep, $texts);
            return new BartMachineBuild($out, static fn (CData $build): ExtendedModel => self::builtExtended($build, $printTreeIllustrations, $verbose));
        }
        $out = Library::ffi()->new('bart_extended*');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_fit_extended($table, $y, $labels === null ? null : $names, FFI::addr($o), FFI::addr($e), Native::threads($numThreads), $callback, null,
                FFI::addr($out)), static fn (CData $table, CData $o) => self::printExtendedFitMessages($table, $o, $e, false, $labels[1] ?? null, $response->integers, $verbose));
        unset($keep, $texts);
        $model = ExtendedModel::of($out);
        if ($printTreeIllustrations) {
            self::illustrate($model->trees(), true, $verbose, $timeLimit);
        }
        return $model;
    }

    /**
     * Builds a model of an ordinal response, as R's bartMachine() with an ordered factor: a cumulative probit or cloglog model of the level.
     *
     * @param array<string|int> $response the label of every row
     * @param list<string|int> $labels the labels from the lowest to the highest, at least three, each of which occurs
     * @param ?Options $options the settings of the trees and the sampler; null: the defaults
     * @param ?ExtendedOptions $extendedOptions the link, and a linear part or random intercepts, if any; null: the probit link and neither
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     * @param bool $printTreeIllustrations whether to also draw the trees to PNG files in the working directory, a file per posterior sample with its trees side by
     *     side: BART_sample_00001.png, BART_sample_00002.png, ... At a split is its rule, which sends a row to the left, at a leaf its value. This is slow, and
     *     there are as many files as samples: use it with few trees and samples. The trees of f(x), without the other parts of the model.
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineOrdinal(
        DataTable $data,
        array $response,
        array $labels,
        ?Options $options = null,
        ?ExtendedOptions $extendedOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $printTreeIllustrations = false,
        bool $wait = true,
    ): ExtendedModel|BartMachineBuild {
        $fits = new OrdinalFits($data, $response, $labels, $options ?? new Options(), $extendedOptions);
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
            return new BartMachineBuild($fits->start($numThreads, $verbose),
                static fn (CData $build): ExtendedModel => self::builtExtended($build, $printTreeIllustrations, $verbose));
        }
        $model = $fits->bartMachine($numThreads, $progress, $timeLimit, $verbose);
        if ($printTreeIllustrations) {
            self::illustrate($model->trees(), true, $verbose, $timeLimit);
        }
        return $model;
    }

    private static function printExtendedFitMessages(CData $table, CData $o, CData $e, bool $ordinal, ?string $target, bool $integers, bool $verbose): void
    {
        Native::message($verbose, static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_extended_fit_messages($table, FFI::addr($o), FFI::addr($e),
            (int) $ordinal, $target, (int) ($integers && $o->response_transform === 0), $buffer, $size));
    }

    /**
     * Causal effects of a binary treatment on a response (R's bart_machine_causal()): BART models of the outcome and, by default, of the propensity
     * score; the conditional effect of every row (CATE) and the average effects ATE, ATT and ATC.
     *
     * @param array<int|float> $treatment 0 or 1 per row
     * @param array<int|float> $y the response
     * @param ?Options $options the settings of the fits (classification is not one of them; sparse is false here unless it is given); null: the defaults
     * @param ?callable(float): mixed $progress is told the share of the work that is done; returning false stops the call
     * @param ?float $timeLimit seconds after which the call is stopped with an InterruptedException
     * @param bool $verbose has no effect: as in R, these models print nothing when they are built
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine(). Stopped while the propensity scores are estimated, it has no model.
     */
    public static function bartMachineCausal(DataTable $covariates, array $treatment, array $y, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false,
        bool $wait = true): WrapperModel|BartMachineBuild
    {
        if (count($treatment) !== count($y)) {
            throw new \InvalidArgumentException('the treatment has ' . count($treatment) . ' values, the response ' . count($y));
        }
        $z = Native::doubles(array_values($treatment));
        $ys = Native::doubles(array_values($y));
        $wrapperOptions ??= new WrapperOptions();
        $added = $wrapperOptions->propensity === WrapperOptions::PROPENSITY_NONE ? ['treatment'] : ['treatment', 'propensity_score'];
        return WrapperModel::build('bart_fit_causal', $covariates, [$z, $ys], count($y), $options, $wrapperOptions, $numThreads, $progress, $timeLimit, $added, $wait);
    }

    /**
     * Survival (R's bart_machine_survival()): a discrete-time BART model of the hazard on a grid of times.
     *
     * @param array<int|float> $time the positive time of every row
     * @param array<int> $event 1 for an event, 0 for censoring, per row
     * @param ?callable(float): mixed $progress as for bartMachineCausal()
     * @param bool $verbose as for bartMachineCausal()
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineSurvival(DataTable $covariates, array $time, array $event, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false,
        bool $wait = true): WrapperModel|BartMachineBuild
    {
        foreach ($event as $e) {
            if ($e !== 0 && $e !== 1) {
                throw new \InvalidArgumentException('the events of survival are 0 (censored) or 1; use bartMachineCompetingRisks() for more types');
            }
        }
        return self::fitEvents($covariates, $time, $event, $options, $wrapperOptions, $numThreads, $progress, $timeLimit, $wait);
    }

    /**
     * Competing risks (R's bart_machine_competing_risks()): a discrete-time BART model of the cause-specific hazards on a grid of times.
     *
     * @param array<int|float> $time the positive time of every row
     * @param array<int> $event the type of event, 1, 2, ..., or 0 for censoring, per row; at least two types
     * @param ?callable(float): mixed $progress as for bartMachineCausal()
     * @param bool $verbose as for bartMachineCausal()
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineCompetingRisks(DataTable $covariates, array $time, array $event, ?Options $options = null,
        ?WrapperOptions $wrapperOptions = null, int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false,
        bool $wait = true): WrapperModel|BartMachineBuild
    {
        if ($event === [] || max($event) < 2) {
            throw new \InvalidArgumentException('competing risks need at least two types of event (codes 1, 2, ...); use bartMachineSurvival() for one');
        }
        return self::fitEvents($covariates, $time, $event, $options, $wrapperOptions, $numThreads, $progress, $timeLimit, $wait);
    }

    /**
     * Recurrent events (R's bart_machine_recurrent()): a BART model of the intensity of events given the history of each subject.
     *
     * @param array<array<int|float>> $eventTimes the times of the events of every subject (a row of the covariates), increasing and not after its
     *     end time; an empty array for none
     * @param array<int|float> $endTime the end of the observation of every subject
     * @param ?callable(float): mixed $progress as for bartMachineCausal()
     * @param bool $verbose as for bartMachineCausal()
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineRecurrent(DataTable $covariates, array $eventTimes, array $endTime, ?Options $options = null,
        ?WrapperOptions $wrapperOptions = null, int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false,
        bool $wait = true): WrapperModel|BartMachineBuild
    {
        if (count($eventTimes) !== count($endTime)) {
            throw new \InvalidArgumentException('there are ' . count($eventTimes) . ' histories and ' . count($endTime) . ' end times');
        }
        [$offsets, $times] = WrapperModel::histories($eventTimes);
        $end = Native::doubles(array_values($endTime));
        return WrapperModel::build('bart_fit_recurrent', $covariates, [$offsets, $times, $end], count($endTime), $options, $wrapperOptions, $numThreads, $progress, $timeLimit,
            ['time', 'num_previous', 'time_since'], $wait);
    }

    /**
     * A hurdle model (R's bart_machine_hurdle()) of a response that is zero or positive: a BART model of whether it is zero and one of its positive
     * values.
     *
     * @param array<int|float> $y the response, not negative, with zeros and at least 5 positive values
     * @param ?callable(float): mixed $progress as for bartMachineCausal()
     * @param bool $verbose as for bartMachineCausal()
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineHurdle(DataTable $covariates, array $y, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false,
        bool $wait = true): WrapperModel|BartMachineBuild
    {
        $ys = Native::doubles(array_values($y));
        return WrapperModel::build('bart_fit_hurdle', $covariates, [$ys], count($y), $options, $wrapperOptions, $numThreads, $progress, $timeLimit, [], $wait);
    }

    /**
     * Poisson or negative binomial regression of counts with log-linear BART (Murray 2021; R's bart_machine_count()): the logarithm of the rate is a sum of trees, and the mean
     * of a row is its exposure times its rate. WrapperModel::predictCount() predicts.
     *
     * @param array<int|float> $y the counts: whole numbers, not negative and not all 0
     * @param ?Options $options but sampleK: true, numWarmStart, dispersedStarts and those of the error variance (q, nu, varianceEstimate, sigSqEst), which a count model does not have
     * @param ?WrapperOptions $wrapperOptions its family, exposure, priorSd, dispersionPrior and confLevel
     * @param ?callable(float): mixed $progress as for bartMachineCausal()
     * @param bool $verbose as for bartMachineCausal()
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine()
     */
    public static function bartMachineCount(DataTable $covariates, array $y, ?Options $options = null, ?WrapperOptions $wrapperOptions = null,
        int $numThreads = 1, ?callable $progress = null, ?float $timeLimit = null, bool $verbose = false,
        bool $wait = true): WrapperModel|BartMachineBuild
    {
        if ($wrapperOptions?->exposure !== null && count($wrapperOptions->exposure) !== $covariates->rows) {
            throw new \InvalidArgumentException('the exposure must have a value per row of the covariates');
        }
        $ys = Native::doubles(array_values($y));
        return WrapperModel::build('bart_fit_count', $covariates, [$ys], count($y), $options, $wrapperOptions, $numThreads, $progress, $timeLimit, [], $wait);
    }

    private static function fitEvents(DataTable $covariates, array $time, array $event, ?Options $options, ?WrapperOptions $wrapperOptions,
        int $numThreads, ?callable $progress, ?float $timeLimit, bool $wait): WrapperModel|BartMachineBuild
    {
        if (count($time) !== count($event)) {
            throw new \InvalidArgumentException('the times have ' . count($time) . ' values, the events ' . count($event));
        }
        foreach ($event as $e) {
            if (!is_int($e)) {
                throw new \InvalidArgumentException('the events must be integers');
            }
        }
        $t = Native::doubles(array_values($time));
        $e = Native::ints(array_values($event));
        return WrapperModel::build('bart_fit_events', $covariates, [$t, $e], count($time), $options, $wrapperOptions, $numThreads, $progress, $timeLimit, ['time'], $wait);
    }

    /**
     * R's bart_machine_bcf(): builds a Bayesian causal forest.
     *
     * @param DataTable $covariates the covariates. Missing values are imputed: see BcfOptions::$impute. A column of numbers named "propensity", as the column that the model adds,
     *     is called "x_propensity" in the trees, with a warning (E_USER_WARNING); new data keep the name
     * @param array<int|float> $treatment 0 or 1 per row, both present
     * @param array<int|float> $y the response
     * @param ?Options $options the settings of the forest of mu and of the sampler; null: BcfModel::defaultOptions(), from which others should start
     * @param ?BcfOptions $bcfOptions the settings of the forest of the effect, the propensity scores and the average effects; null: the defaults
     * @param ?callable(float): mixed $progress as for bartMachine()
     * @param bool $verbose whether to print what R prints with verbose = TRUE, line for line
     * @param bool $wait false returns a BartMachineBuild at once, as for bartMachine(). Stopped while the propensity scores are estimated, it has no model.
     */
    public static function bartMachineBcf(
        DataTable $covariates,
        array $treatment,
        array $y,
        ?Options $options = null,
        ?BcfOptions $bcfOptions = null,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        bool $wait = true,
    ): BcfModel|BartMachineBuild {
        if (!$wait) {
            BartMachineBuild::check($progress, $timeLimit);
        }
        if (count($treatment) !== count($y)) {
            throw new \InvalidArgumentException('the treatment has ' . count($treatment) . ' values, the response ' . count($y));
        }
        $z = Native::doubles(array_values($treatment));
        [$b, $keep] = ($bcfOptions ?? new BcfOptions())->forCall($covariates->rows);
        $out = Library::ffi()->new($wait ? 'bart_bcf*' : 'bart_build*');
        self::build($covariates, Response::numeric($y), $options ?? BcfModel::defaultOptions(), $progress, $timeLimit,
            static fn (FFI $ffi, CData $table, CData $response, CData $o, ?CData $callback): int =>
                !$wait ? $ffi->bart_fit_bcf_start($table, $z, $response, FFI::addr($o), FFI::addr($b), Native::threads($numThreads), FFI::addr($out))
                : $ffi->bart_fit_bcf($table, $z, $response, FFI::addr($o), FFI::addr($b), Native::threads($numThreads), $callback, null, FFI::addr($out)),
            static fn () => Native::message($verbose, static fn (?CData $buffer, CData $size): int =>
                Library::ffi()->bart_bcf_fit_messages(FFI::addr($b), $buffer, $size)));
        unset($keep);
        return $wait ? BcfModel::fitted($out) : new BartMachineBuild($out, static fn (CData $build): BcfModel => BcfModel::fitted(BartMachineBuild::made($build, 'bcf')));
    }

    /**
     * R's bart_machine_load(): reads a model file of any kind: a Model for regression and classification, a WrapperModel for the models built on the fits, a
     * MulticlassModel for three or more classes, an ExtendedModel for those with more than trees, a BcfModel for causal forests.
     *
     * @param string $file a file that a package of bartMachine (any language, or R's bart_machine_save()) wrote
     * @param ?array{string, string} $classLabels the names of the classes, for the file of a classification Model without them (of bartMachine 2.2, or of
     *     version 1 or 2): the other class and the one whose probability is predicted. If the file has names, these must be the same in the same order
     */
    public static function bartMachineLoad(string $file, ?array $classLabels = null): Model|WrapperModel|MulticlassModel|ExtendedModel|BcfModel
    {
        $bytes = @file_get_contents($file);
        if ($bytes === false) {
            throw new BartException("cannot read the file $file");
        }
        return self::fromBytes($bytes, $classLabels);
    }

    /**
     * Reads a model of any kind from the content of its file.
     *
     * @param ?array{string, string} $classLabels as for bartMachineLoad()
     */
    public static function fromBytes(string $bytes, ?array $classLabels = null): Model|WrapperModel|MulticlassModel|ExtendedModel|BcfModel
    {
        $kind = self::kindOf($bytes);
        if ($classLabels !== null && $kind !== ModelKind::Regression && $kind !== ModelKind::Classification) {
            throw new \InvalidArgumentException('classLabels are for a model of two classes; the file of a model of kind ' . $kind->label() . ' holds its own');
        }
        return match ($kind) {
            ModelKind::Regression, ModelKind::Classification => Model::fromBytes($bytes, $classLabels),
            ModelKind::MulticlassSequential, ModelKind::MulticlassProbitIndependent, ModelKind::MulticlassProbit, ModelKind::MulticlassLogit => MulticlassModel::fromBytes($bytes),
            ModelKind::LinearPart, ModelKind::RandomIntercepts, ModelKind::Ordinal, ModelKind::Heteroskedastic, ModelKind::Censored, ModelKind::LogResponse,
            ModelKind::Quantile, ModelKind::NonparametricErrors =>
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
     * @param int $kFolds the number of random folds (with a seed, always the same ones)
     * @param ?string $lossFunction the error that $oosError has and $best minimizes: for classification "brier" (null), "log" or "misclassification"; for an ordinal
     *     response also "rps" (null), the ranked probability score; for regression "rmse" (null) or "log_density", minus the mean log predictive density of the responses on
     *     the scale of y, which judges the whole predictive distribution, not only its mean (the models of the folds then have other seeds, as in R)
     * @param float $probRuleClass the probability above which the positive class is predicted
     * @param ?list<int> $foldsVec the fold of every row, from 0 to the number of folds - 1, in place of random ones
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal(). For regression, with $heteroskedastic the models have a noise whose standard
     *     deviation depends on the predictors, by a forest of $numVarianceTrees trees with the prior $variancePriorSd; nu and q have no effect on them. The other parts are not cross-validated
     * @param string $summarizePosteriorVia for regression: whether the prediction of a row is the "mean", the "median" or the "mode" of its posterior draws, as for Model::predict(). The
     *     errors are those of these predictions
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) if a few extreme draws rule some of the means of models of log(y)
     */
    public static function kFoldCv(
        DataTable $data,
        Response|array $response,
        Options $options,
        array $grid,
        int $kFolds = 5,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        ?string $lossFunction = null,
        float $probRuleClass = 0.5,
        ?array $foldsVec = null,
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
        string $summarizePosteriorVia = 'mean',
        bool $verbose = false,
    ): CrossValidation {
        $via = Native::summarizePosteriorVia($summarizePosteriorVia);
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
        [$fold, $numFolds] = $foldsVec !== null ? Native::folds($foldsVec, $data->rows) : [null, $kFolds];
        $lossCode = CvOptions::lossCode($lossFunction ?? ($labels === null ? 'brier' : 'rps'));
        if ($labels !== null) {
            if ($via !== 0) {
                throw new \InvalidArgumentException('summarizePosteriorVia is for regression: the predictions of this model are the posterior means of class probabilities');
            }
            return (new OrdinalFits($data, $response, $labels, $options, $extendedOptions))->kFoldCv($g, $points, $fold, $numFolds, $lossCode, $numThreads, $progress, $timeLimit);
        }
        $response = self::response($response);
        $out = $ffi->new('bart_results*');
        if ($response->labels !== null || $response->isMulticlass()) {
            self::refuseHeteroskedastic($extendedOptions);
        }
        $e = null;
        if ($extendedOptions !== null && $response->labels === null) {
            [$e, $keep[]] = $extendedOptions->forCall($response->values, $data->rows);
        }
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_k_fold_cv_via($table, $y, FFI::addr($o), $e === null ? null : FFI::addr($e), FFI::addr($g), $fold, $numFolds, $lossCode, $probRuleClass, $via,
                Native::threads($numThreads), $callback, null, FFI::addr($out)));
        unset($keep);
        $results = new Results($out);
        Native::warnOfUnreliableMeans($results, $data->rows, $verbose);
        return CrossValidation::of($results, $response->labels, array_map(static fn (array $point): Options => $options->with(...$point), $points));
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
     * R's cov_importance_test(): tests whether some columns help to predict the response: the model is compared with models of data whose rows of these columns are permuted
     * together.
     * This is the test for whether a column matters given the others; a factor is permuted as a whole. The p-value
     * does not say how much it matters: for that, compare the error out of sample (kFoldCv) with and without the
     * column.
     *
     * @param Response|array<int|float> $response
     * @param list<string> $covariates the names of the columns to test; none for all of them, by permuting the response
     * @param int $numPermutations the number of models of permuted data; the p-value is at least 1 / ($numPermutations + 1)
     * @param ?float $stopAlpha R's stop_alpha of cov_importance_test(): stop as soon as the p-value is above it whatever the remaining permutations
     *     give (the sequential p-value of Besag and Clifford 1991); the permuted fits are then those done. null: never stop
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal()
     */
    public static function covImportanceTest(
        DataTable $data,
        Response|array $response,
        Options $options,
        array $covariates,
        int $numPermutations,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        ?float $stopAlpha = null,
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
    ): PermutationTest {
        if ($labels !== null) {
            $stopAfter = self::permutationStopAfter($stopAlpha ?? NAN, $numPermutations);
            return (new OrdinalFits($data, $response, $labels, $options, $extendedOptions))->covImportanceTest($covariates, $numPermutations, $stopAfter, $numThreads, $progress, $timeLimit);
        }
        $response = self::response($response);
        if ($response->isMulticlass()) {
            if ($stopAlpha !== null) {
                throw new \InvalidArgumentException('a test for three or more classes has no early stop, as in R');
            }
            return MulticlassModel::covImportanceTest($data, $response, $options, null, $covariates, $numPermutations, $numThreads, $progress, $timeLimit);
        }
        $ffi = Library::ffi();
        $stopAfter = self::permutationStopAfter($stopAlpha ?? NAN, $numPermutations);
        $at = Native::ints(array_map($data->indexOf(...), array_values($covariates)));
        $fit = $ffi->new('double');
        $p = $ffi->new('double');
        $done = $ffi->new('int32_t');
        $permuted = $ffi->new('double[' . max(1, $numPermutations) . ']');
        self::build($data, self::response($response), $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_permutation_test_ex($table, $y, FFI::addr($o), $at, count($covariates), $numPermutations, $stopAfter, Native::threads($numThreads),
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
     * The residuals of the least-squares regression of y on the model matrix of the data (dummifyData() with the default settings), as R's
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
     * @param ?callable(float): mixed $progress as for bartMachine()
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
    public static function dummifyData(DataTable $data, ?Options $options = null): Matrix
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
     * As in R, the models have one chain for a regression and one per thread for a classification, whatever $numChains says, at most 250
     * iterations of burn-in and at least 100 samples; so the result for a classification depends on $numThreads, also with a seed.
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
     * Not selected does not mean unimportant. The proportions sum to 1, so a few strong features, which take most of
     * the splits, push the others below their own proportions under permuted responses, however much they matter; and
     * every level of a factor is judged by itself. To ask whether a column matters, use covImportanceTest.
     *
     * @param Response|array<int|float> $response
     * @param Options $options the settings of the models, except for the number of trees
     * @param int $numReplicates the number of models whose shares of splits are averaged
     * @param int $numPermutations the number of models of a permuted response; nothing can be chosen if 1 / ($numPermutations + 1) > $alpha
     * @param int $numTrees the number of trees of every model: few, so that the features compete
     * @param float $alpha the level of the rules
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about too few permutations to select anything
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal()
     */
    public static function varSelectionByPermute(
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
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
    ): VariableSelection {
        $ffi = Library::ffi();
        Native::warning($verbose, static fn (?CData $buffer, CData $size): int =>
            $ffi->bart_permutations_warning($numPermutations, $alpha, $buffer, $size));
        if ($labels !== null) {
            return (new OrdinalFits($data, $response, $labels, $options, $extendedOptions))->varSelectionByPermute($numReplicates, $numPermutations, $numTrees, $alpha, $numThreads, $progress, $timeLimit);
        }
        $response = self::response($response);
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
     * R's var_selection_by_permute_cv(): which of the three rules of varSelectionByPermute() selects the features that predict best out of fold, and what this
     * rule selects from all rows. The models that select have R's settings: one chain for regression, at most 250 iterations of burn-in, at least 100
     * samples, no sparse prior. For classification they have a chain per thread, as in R, so the result can depend on the number of threads.
     *
     * @param Response|array<int|float> $response
     * @param ?Options $options the settings of the models, except for the numbers of trees; null: the defaults
     * @param int $kFolds the number of random folds (with a seed, always the same ones)
     * @param int $numReplicates the number of models whose shares of splits are averaged
     * @param int $numPermutations the number of models of a permuted response
     * @param int $numTrees the number of trees of the models that select
     * @param float $alpha the level of the rules
     * @param int $numTreesFinal the number of trees of the models that predict
     * @param float $probRuleClass classification: the probability above which the positive class is predicted
     * @param bool $verbose as for varSelectionByPermute()
     * @param ?list<int> $foldsVec the fold of every row, from 0 to the number of folds - 1, in place of random ones
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal()
     */
    public static function varSelectionByPermuteCv(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $kFolds = 5,
        int $numReplicates = 5,
        int $numPermutations = 100,
        int $numTrees = 20,
        float $alpha = 0.05,
        int $numTreesFinal = 50,
        float $probRuleClass = 0.5,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        bool $verbose = false,
        ?array $foldsVec = null,
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
    ): VariableSelectionCv {
        $ffi = Library::ffi();
        Native::warning($verbose, static fn (?CData $buffer, CData $size): int =>
            $ffi->bart_permutations_warning($numPermutations, $alpha, $buffer, $size));
        [$fold, $numFolds] = $foldsVec !== null ? Native::folds($foldsVec, $data->rows) : [null, $kFolds];
        if ($labels !== null) {
            return (new OrdinalFits($data, $response, $labels, $options ?? new Options(), $extendedOptions))->varSelectionByPermuteCv($fold, $numFolds, $numReplicates, $numPermutations, $numTrees, $alpha,
                $numTreesFinal, $numThreads, $progress, $timeLimit);
        }
        $response = self::response($response);
        $out = $ffi->new('bart_results*');
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_select_variables_cv($table, $y, FFI::addr($o), $fold, $numFolds, $numReplicates, $numPermutations, $numTrees, $alpha, $numTreesFinal,
                $probRuleClass, Native::threads($numThreads), $callback, null, FFI::addr($out)));
        return VariableSelectionCv::of(self::featureNames($data, $options, $response->isClassification()), new Results($out));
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
     * The proportions say how the trees use the features, not whether a feature matters: a factor has a proportion
     * per level (add them up for the column), and strong features take splits from the others. To ask whether a
     * column matters, use covImportanceTest.
     *
     * @param Response|array<int|float> $response
     * @param ?Options $options the settings of the models, except for the number of trees; null: the defaults
     * @param int $numReplicates the number of models
     * @param int $numTrees the number of trees of every model, in place of that of the options; the default is R's
     * @param CountType $type what to count: the splits on a feature or the trees that split on it
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal()
     */
    public static function investigateVarImportance(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numReplicates = 5,
        int $numTrees = 20,
        CountType $type = CountType::Splits,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
    ): VariableImportance {
        if ($labels !== null) {
            return (new OrdinalFits($data, $response, $labels, ($options ?? new Options())->with(numTrees: $numTrees), $extendedOptions))->investigateVarImportance($numReplicates, $type, $numThreads,
                $progress, $timeLimit);
        }
        $response = self::response($response);
        $options = ($options ?? new Options())->with(numTrees: $numTrees);
        $features = self::featureNames($data, $options, $response->isClassification());
        $size = Native::size(max(1, $numReplicates), count($features));
        $out = Library::ffi()->new("double[$size]");
        self::build($data, $response, $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_replicate_inclusion($table, $y, FFI::addr($o), $numReplicates, (int) ($type === CountType::Trees), Native::threads($numThreads), $callback, null, $out));
        return new VariableImportance($features, new Matrix($numReplicates, count($features), FFI::string($out, 8 * $numReplicates * count($features))));
    }

    /**
     * How often pairs of features interact in models of the same data (R's interaction_investigator()).
     *
     * @param Response|array<int|float> $response
     * @param ?Options $options the settings of the models, except for the number of trees; null: the defaults
     * @param int $numReplicates the number of models
     * @param int $numTrees the number of trees of every model, in place of that of the options; the default is R's
     * @param ?list<string|int> $labels for an ordinal response, whose $response has the label of every row: the labels from the lowest to the highest, as in
     *     bartMachineOrdinal()
     * @param ?ExtendedOptions $extendedOptions of an ordinal response, as in bartMachineOrdinal()
     */
    public static function interactionInvestigator(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        int $numReplicates = 5,
        int $numTrees = 20,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
        ?array $labels = null,
        ?ExtendedOptions $extendedOptions = null,
    ): Interactions {
        if ($labels !== null) {
            return (new OrdinalFits($data, $response, $labels, ($options ?? new Options())->with(numTrees: $numTrees), $extendedOptions))->interactionInvestigator($numReplicates, $numThreads, $progress,
                $timeLimit);
        }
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
     * @param list<int> $numTrees the numbers of trees to compare; the defaults of this and the others are R's
     * @param int $numReplicates the number of models of every size
     * @param bool $inSample whether the error is that on the training data; otherwise on rows held out at random
     * @param float $holdoutShare the share of the rows that is held out
     * @return Matrix the root mean squared error of every replicate (rows) for every number of trees (columns)
     */
    public static function rmseByNumTrees(
        DataTable $data,
        Response|array $response,
        ?Options $options = null,
        array $numTrees = [5, 10, 20, 30, 40, 50, 100, 150, 200],
        int $numReplicates = 4,
        bool $inSample = false,
        float $holdoutShare = 0.3,
        int $numThreads = 1,
        ?callable $progress = null,
        ?float $timeLimit = null,
    ): Matrix {
        $counts = Native::ints(array_values($numTrees));
        $size = Native::size(max(1, $numReplicates), max(1, count($numTrees)));
        $out = Library::ffi()->new("double[$size]");
        self::build($data, self::response($response), $options, $progress, $timeLimit, static fn (FFI $ffi, CData $table, CData $y, CData $o, ?CData $callback): int =>
            $ffi->bart_rmse_by_num_trees($table, $y, FFI::addr($o), $counts, count($numTrees), $numReplicates, (int) $inSample, $holdoutShare,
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
