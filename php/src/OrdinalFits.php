<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * An ordinal response with its data and settings: what the functions of Bart do when they are given the labels of the levels.
 *
 * @internal
 */
final class OrdinalFits
{
    private readonly FFI $ffi;
    private readonly CData $level;
    private readonly CData $names;
    /** @var list<string> */
    private readonly array $labels;
    private readonly CData $o;
    private readonly CData $e;
    /** What the structs point to */
    private readonly array $keep;

    /**
     * @param array<string|int> $response the label of every row
     * @param array<string|int> $labels the labels from the lowest to the highest
     */
    public function __construct(private readonly DataTable $data, Response|array $response, array $labels, private readonly Options $options,
        ?ExtendedOptions $extendedOptions)
    {
        if ($response instanceof Response) {
            throw new \InvalidArgumentException('the response of an ordinal model is an array of labels');
        }
        if (count($response) !== $data->rows) {
            throw new \InvalidArgumentException('the response has ' . count($response) . " values, the data {$data->rows} rows");
        }
        $this->labels = array_map(static fn (string|int $l): string => Native::text((string) $l, 'a label'), array_values($labels));
        $levels = [];
        foreach ($response as $v) {
            $at = array_search((string) $v, $this->labels, true);
            $levels[] = $at === false ? throw new \InvalidArgumentException("\"$v\" is not one of the labels") : $at;
        }
        $this->ffi = Library::ffi();
        $this->level = Native::ints($levels);
        [$this->names, $texts] = DataTable::texts($this->labels);
        [$this->o, $keep] = $options->forCall($data, false);
        [$this->e, $keepToo] = ($extendedOptions ?? new ExtendedOptions())->forCall(null, $data->rows);
        $this->keep = [$texts, $keep, $keepToo];
    }

    /** Runs a function of the engine: its first arguments, then those given, the threads, the progress function and what it writes to. */
    private function run(string $function, array $arguments, array $out, int $numThreads, ?callable $progress, ?float $timeLimit): void
    {
        $this->data->use(function (CData $table) use ($function, $arguments, $out, $numThreads, $progress, $timeLimit): void {
            $first = [$table, $this->level, $this->names, count($this->labels), FFI::addr($this->o), FFI::addr($this->e)];
            Native::run(fn (?CData $callback): int => $this->ffi->$function(...[...$first, ...$arguments, Native::threads($numThreads), $callback, null, ...$out]),
                $progress, $timeLimit);
        });
    }

    private function results(string $function, array $arguments, int $numThreads, ?callable $progress, ?float $timeLimit): Results
    {
        $out = $this->ffi->new('bart_results*');
        $this->run($function, $arguments, [FFI::addr($out)], $numThreads, $progress, $timeLimit);
        return new Results($out);
    }

    /** What the trees split on: linear covariates and the random intercepts are no features. */
    private function featureNames(): array
    {
        $names = '';
        $this->data->use(function (CData $table) use (&$names): void {
            $size = $this->ffi->new('size_t');
            Native::check($this->ffi->bart_ordinal_feature_names_of($table, FFI::addr($this->o), FFI::addr($this->e), null, FFI::addr($size)));
            $buffer = $this->ffi->new('char[' . max(1, $size->cdata) . ']');
            Native::check($this->ffi->bart_ordinal_feature_names_of($table, FFI::addr($this->o), FFI::addr($this->e), $buffer, FFI::addr($size)));
            $names = FFI::string($buffer, $size->cdata);
        });
        return $names === '' ? [] : explode("\0", rtrim($names, "\0"));
    }

    /** Prints what R prints of the fit of a model with verbose = TRUE. */
    private function printFitMessages(CData $o): void
    {
        $this->data->use(fn (CData $table) => Native::message(true, fn (?CData $buffer, CData $size): int =>
            $this->ffi->bart_extended_fit_messages($table, FFI::addr($o), FFI::addr($this->e), 1, null, 0, $buffer, $size)));
    }

    public function bartMachine(int $numThreads, ?callable $progress, ?float $timeLimit, bool $verbose): ExtendedModel
    {
        if ($verbose) {
            $this->printFitMessages($this->o);
        }
        $out = $this->ffi->new('bart_extended*');
        $this->run('bart_fit_ordinal', [], [FFI::addr($out)], $numThreads, $progress, $timeLimit);
        return ExtendedModel::of($out);
    }

    /** The engine's build of the model in the background. */
    public function start(int $numThreads, bool $verbose): CData
    {
        if ($verbose) {
            $this->printFitMessages($this->o);
        }
        $out = $this->ffi->new('bart_build*');
        $this->data->use(fn (CData $table) => Native::check($this->ffi->bart_fit_ordinal_start($table, $this->level, $this->names, count($this->labels), FFI::addr($this->o),
            FFI::addr($this->e), Native::threads($numThreads), FFI::addr($out))));
        return $out;
    }

    /** The engine's build of a cross-validation in the background. */
    public function startCV(CvOptions $cvOptions, int $numThreads): CData
    {
        [$cv, $keep] = $cvOptions->forCall($this->data->rows, 'rps');
        $out = $this->ffi->new('bart_build*');
        $this->data->use(fn (CData $table) => Native::check($this->ffi->bart_fit_ordinal_cv_start($table, $this->level, $this->names, count($this->labels), FFI::addr($this->o),
            FFI::addr($this->e), FFI::addr($cv), Native::threads($numThreads), FFI::addr($out))));
        unset($keep);
        return $out;
    }

    public function bartMachineCV(CvOptions $cvOptions, int $numThreads, ?callable $progress, ?float $timeLimit, bool $verbose): CvFit
    {
        [$cv, $keep] = $cvOptions->forCall($this->data->rows, 'rps');
        $say = fn (?CData $found) => Native::message($verbose, fn (?CData $buffer, CData $size): int =>
            $this->ffi->bart_ordinal_cv_messages(FFI::addr($this->o), FFI::addr($this->e), FFI::addr($cv), $found, $buffer, $size));
        $say(null);
        $out = $this->ffi->new('bart_extended*');
        $stats = $this->ffi->new('bart_results*');
        $this->run('bart_fit_ordinal_cv', [FFI::addr($cv)], [FFI::addr($out), FFI::addr($stats)], $numThreads, $progress, $timeLimit);
        try {
            $model = ExtendedModel::of($out);
            $say($stats);
        } finally {
            $results = new Results($stats);
        }
        unset($keep);
        $fit = CvFit::of($model, $results);
        if ($verbose) { // the messages of the model that is built with the chosen setting
            $cuts = $results->values('num_cuts')[0];
            $o = clone $this->o;
            $o->num_trees = (int) $results->values('num_trees')[0];
            $o->num_cuts = is_nan($cuts) ? 0 : (int) $cuts; // NaN: the values of the data
            $this->printFitMessages($o);
        }
        return $fit;
    }

    /** @param list<array<string, int|float>> $points those of the grid $g */
    public function kFoldCv(CData $g, array $points, ?CData $fold, int $numFolds, int $loss, int $numThreads, ?callable $progress, ?float $timeLimit): CrossValidation
    {
        $r = $this->results('bart_ordinal_k_fold_cv', [FFI::addr($g), $fold, $numFolds, $loss], $numThreads, $progress, $timeLimit);
        $size = count($this->labels);
        $split = static fn (string $name, int $rows, int $columns): array => array_map(static fn (string $m): Matrix => new Matrix($rows, $columns, $m),
            str_split($r->matrix($name)->bytes(), 8 * $rows * $columns));
        $best = $r->scalar('best');
        return new CrossValidation($r->matrix('y_hat'), $r->shifted(-1, 'folds')->integers('folds'), null, null, null, null,
            array_map(fn (Matrix $m): ConfusionMatrix => new ConfusionMatrix($this->labels, $m), $split('confusion_matrix', $size + 1, $size + 1)),
            $r->values('misclassification_error'), $r->values('brier_score'), $r->values('log_loss'), $r->values('oos_error'), is_nan($best) ? null : (int) $best,
            array_map(fn (array $point): Options => $this->options->with(...$point), $points), $split('phat', $this->data->rows, $size),
            $r->values('ranked_probability_score'));
    }

    public function covImportanceTest(array $covariates, int $numPermutations, int $stopAfter, int $numThreads, ?callable $progress, ?float $timeLimit): PermutationTest
    {
        $at = Native::ints(array_map($this->data->indexOf(...), array_values($covariates)));
        $fit = $this->ffi->new('double');
        $p = $this->ffi->new('double');
        $done = $this->ffi->new('int32_t');
        $permuted = $this->ffi->new('double[' . max(1, $numPermutations) . ']');
        $this->run('bart_ordinal_permutation_test', [$at, count($covariates), $numPermutations, $stopAfter],
            [FFI::addr($fit), $permuted, FFI::addr($done), FFI::addr($p)], $numThreads, $progress, $timeLimit);
        return new PermutationTest($fit->cdata, Native::readDoubles($permuted, $done->cdata), $p->cdata);
    }

    public function investigateVarImportance(int $numReplicates, CountType $type, int $numThreads, ?callable $progress, ?float $timeLimit): VariableImportance
    {
        $r = $this->results('bart_ordinal_replicate_inclusion', [$numReplicates, (int) ($type === CountType::Trees)], $numThreads, $progress, $timeLimit);
        return new VariableImportance($this->featureNames(), $r->matrix('inclusion'));
    }

    public function interactionInvestigator(int $numReplicates, int $numThreads, ?callable $progress, ?float $timeLimit): Interactions
    {
        $r = $this->results('bart_ordinal_replicate_interactions', [$numReplicates], $numThreads, $progress, $timeLimit);
        return new Interactions($this->featureNames(), $r->matrix('mean'), $r->matrix('sd'), $numReplicates);
    }

    public function varSelectionByPermute(int $numReplicates, int $numPermutations, int $numTrees, float $alpha, int $numThreads, ?callable $progress,
        ?float $timeLimit): VariableSelection
    {
        $r = $this->results('bart_ordinal_select_variables', [$numReplicates, $numPermutations, $numTrees, $alpha], $numThreads, $progress, $timeLimit);
        $features = $this->featureNames();
        $chosen = VariableSelectionCv::chosen($features, $r);
        return new VariableSelection($features, $r->values('inclusion'), $chosen['local'], $chosen['global_se'], $chosen['global_max'], $r->values('local_cutoffs'),
            $r->values('global_se_cutoffs'), $r->scalar('global_max_cutoff'));
    }

    public function varSelectionByPermuteCv(?CData $fold, int $numFolds, int $numReplicates, int $numPermutations, int $numTrees, float $alpha, int $numTreesFinal,
        int $numThreads, ?callable $progress, ?float $timeLimit): VariableSelectionCv
    {
        return VariableSelectionCv::of($this->featureNames(), $this->results('bart_ordinal_select_variables_cv',
            [$fold, $numFolds, $numReplicates, $numPermutations, $numTrees, $alpha, $numTreesFinal], $numThreads, $progress, $timeLimit));
    }
}
