<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * A Bayesian causal forest (Hahn, Murray and Carvalho 2020), R's bart_machine_bcf() and bart_machine_causal(method = "bcf"): the response is
 * mu(x, propensity) + b(x) treatment + noise, with a forest for mu and one for the effect b.
 *
 * Results are Results objects, named as those of a causal WrapperModel. The model is saved as version 3 of the model file, which R reads; Bart::bartMachineLoad() reads
 * any file. Its memory is freed when the object is destroyed, or by close().
 */
final class BcfModel
{
    use ModelChecks;

    private ?CData $model;
    private readonly FFI $ffi;
    /** ModelKind::Bcf */
    public readonly ModelKind $kind;
    /** The number of posterior draws */
    public readonly int $numDraws;
    /** The number of trees of the forest of mu */
    public readonly int $numTrees;
    /** The number of trees of the forest of the effect */
    public readonly int $numEffectTrees;
    /** Whether the model has a model of the propensity, so that new rows need no scores; false if it was given the scores */
    public readonly bool $estimatedPropensity;
    /** @var list<TrainingColumn> the columns of the covariates that the model was built with, which new data need too */
    public readonly array $trainingColumns;

    private function __construct(CData $model)
    {
        $this->ffi = $ffi = Library::ffi();
        $this->model = $model;
        $this->kind = ModelKind::Bcf;
        $this->numDraws = $ffi->bart_bcf_num_samples($model);
        $this->numTrees = $ffi->bart_bcf_num_trees($model);
        $this->numEffectTrees = $ffi->bart_bcf_num_effect_trees($model);
        $this->estimatedPropensity = $ffi->bart_bcf_estimated_propensity($model) !== 0;
        $columns = [];
        for ($j = 0, $p = $ffi->bart_bcf_num_columns($model); $j < $p; $j++) {
            $levels = [];
            for ($l = 0, $k = $ffi->bart_bcf_column_num_levels($model, $j); $l < $k; $l++) {
                $levels[] = (string) $ffi->bart_bcf_column_level($model, $j, $l);
            }
            $columns[] = new TrainingColumn((string) $ffi->bart_bcf_column_name($model, $j), $levels);
        }
        $this->trainingColumns = $columns;
    }

    /** @internal takes over a model that the engine built */
    public static function of(CData $model): self
    {
        return new self($model);
    }

    /** @internal takes over a model that was just fitted, with R's warning (E_USER_WARNING) of a covariate that has the name of the column that the model adds */
    public static function fitted(CData $model): self
    {
        $made = new self($model);
        Native::warning(true, static fn (?CData $buffer, CData $size): int => Library::ffi()->bart_bcf_fit_warning($model, $buffer, $size));
        return $made;
    }

    /**
     * The settings of the forest of mu and of the sampler that the engine starts from, R's of bart_machine_bcf() (200 trees, 500 iterations of burn-in, 1000
     * samples), which are not those of new Options(). Change them by `BcfModel::defaultOptions()->with(seed: 1)`.
     */
    public static function defaultOptions(): Options
    {
        return Options::of(BcfOptions::defaults()[0]);
    }

    /** Reads a model from the bytes that toBytes() gives. */
    public static function fromBytes(string $bytes): self
    {
        $ffi = Library::ffi();
        $out = $ffi->new('bart_bcf*');
        Native::check($ffi->bart_bcf_deserialize(Native::buffer($bytes), strlen($bytes), FFI::addr($out)));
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
        return Native::bytesOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_bcf_serialize($model, $buffer, $size));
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
     * The average effects over the training rows: "num_units", "num_treated", "ate_draws"; before loading also "att_draws", "atc_draws", "estimates" (3 x 4: ATE,
     * ATT, ATC by mean, sd, lower, upper), "num_averaged" and "num_flagged".
     */
    public function summaryValues(): Results
    {
        $out = $this->ffi->new('bart_results*');
        Native::check($this->ffi->bart_bcf_results($this->handle(), FFI::addr($out)));
        return new Results($out);
    }

    /** What only fitting gives, at the training rows (none after loading): "cate_draws", "cate_mean", ..., "propensity", "flagged". */
    public function fitResults(): Results
    {
        $out = $this->ffi->new('bart_results*');
        Native::check($this->ffi->bart_bcf_fit_results($this->handle(), FFI::addr($out)));
        return new Results($out);
    }

    /**
     * R's bcf_effects(): the effects at new rows.
     *
     * @param ?array<int|float> $propensity the rows' propensity scores, needed if the model was given its scores; else null
     * @param bool $verbose whether to raise R's warning (E_USER_WARNING) about columns and levels that the training data did not have
     * @return Results "ate_draws" (the mean effect over the rows, per draw), "cate_draws" (rows x draws), "cate_mean", "cate_sd", "cate_lower", "cate_upper",
     *     "mu_0", "mu_1", "sd_0", "sd_1"
     */
    public function bcfEffects(DataTable $covariates, ?array $propensity = null, float $confLevel = 0.95, int $numThreads = 1,
        ?float $timeLimit = null, bool $verbose = false): Results
    {
        $model = $this->handle();
        $scores = BcfOptions::scores($propensity, $covariates->rows);
        $out = $this->ffi->new('bart_results*');
        $covariates->use(function (CData $table) use ($model, $scores, $confLevel, $numThreads, $timeLimit, $verbose, $out): void {
            Native::warning($verbose, fn (?CData $buffer, CData $size): int => $this->ffi->bart_bcf_new_data_warning($model, $table, $buffer, $size));
            Native::run(fn (): int => $this->ffi->bart_bcf_effects($model, $table, $scores, $confLevel, Native::threads($numThreads), FFI::addr($out)), null,
                $timeLimit, false);
        });
        return new Results($out);
    }

    /** The text R's print() shows for the model, line for line, ending in a newline. */
    public function summary(): string
    {
        $model = $this->handle();
        return Native::textOf(fn (?CData $buffer, CData $size): int => $this->ffi->bart_bcf_summary_text($model, $buffer, $size));
    }

    /**
     * R's tidy() of a causal model with method = "bcf": the average effects ATE, ATT and ATC with their credible intervals. Only for a model that was fitted
     * in this script: a file holds the draws of the ATE only (summaryValues()).
     *
     * @return list<AverageEffect>
     */
    public function tidy(float $confLevel = 0.95): array
    {
        return AverageEffect::of($this->summaryValues(), $confLevel);
    }

    /**
     * R's augment() of a causal model with method = "bcf": the columns of WrapperModel::augment(). Only for a model that was fitted in this script.
     *
     * @param array<int|float> $treatment the treatment that the model was fitted to, which it does not keep
     * @return array<string, list<float>>
     */
    public function augment(array $treatment): array
    {
        return AverageEffect::augment($this->fitResults(), $treatment);
    }

    /** Frees the model's memory now. Afterwards its methods throw a ClosedModelException. */
    public function close(): void
    {
        if ($this->model !== null) {
            $this->ffi->bart_bcf_free($this->model);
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

    /** @return array{int, CData, ?list<string>} for ModelChecks: BART_OF_BCF of bart.h, the model and the labels by their codes */
    private function checked(): array
    {
        return [4, $this->handle(), null];
    }

    private function handle(): CData
    {
        return $this->model ?? throw new ClosedModelException('the model is closed');
    }
}
