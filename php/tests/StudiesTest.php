<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\CountType;
use Kapelner\BartMachine\CrossValidation;
use Kapelner\BartMachine\CvFit;
use Kapelner\BartMachine\CvOptions;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedModel;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\MulticlassModel;
use Kapelner\BartMachine\MulticlassOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\WrapperModel;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/**
 * Messages, cross-validation, the search for the settings, counts of trees, split probabilities and the multiclass diagnostics against
 * bindings/reference/studies (make_studies_reference.R), as cpp_tests/test_studies.py checks through the C interface.
 */
final class StudiesTest extends TestCase
{
    /** @var array<string, list<float>> the numbers of the file */
    private array $expected = [];
    /** @var array<string, true> the names that were compared */
    private array $compared = [];

    private static function directory(string $name): string
    {
        return dirname(__DIR__, 2) . "/bindings/reference/$name";
    }

    private function expect(string $kind): void
    {
        $this->expected = NodesTest::numbersOf(self::directory('studies') . "/$kind.txt");
        $this->compared = [];
    }

    private function same(string $name, array $values): void
    {
        NodesTest::same($this->expected, $name, $values);
        $this->compared[$name] = true;
    }

    /** Every number whose name starts with the prefix. */
    private function all(string $prefix, callable $values): void
    {
        $names = array_filter(array_keys($this->expected), static fn (string $n): bool => str_starts_with($n, $prefix));
        self::assertNotEmpty($names);
        foreach ($names as $name) {
            $this->same($name, $values(substr($name, strlen($prefix))));
        }
    }

    private function nothingLeft(): void
    {
        self::assertSame([], array_values(array_diff(array_keys($this->expected), array_keys($this->compared))));
    }

    /** @return array<string, list<string>> the lines after every "== name" of a file of texts */
    public static function textsOf(string $file): array
    {
        $texts = [];
        foreach (file($file, FILE_IGNORE_NEW_LINES) as $line) {
            if (str_starts_with($line, '== ')) {
                $current = substr($line, 3);
            } else {
                $texts[$current][] = $line;
            }
        }
        return $texts;
    }

    private static function sameText(string $name, string $text): void
    {
        self::assertSame(self::textsOf(self::directory('studies') . '/messages.txt')[$name], explode("\n", rtrim($text, "\n")), $name);
    }

    /** The settings, the chosen one and then the messages of a fit with it. */
    private static function cvText(Reference $r, CvOptions $cv, string $name, ?ExtendedOptions $extended = null): void
    {
        $best = $r->options;
        $text = self::printed(static function () use ($r, $cv, $extended, &$best): void {
            $s = Bart::bartMachineCV($r->data, $r->response, $r->options, $cv, 2, verbose: true, extendedOptions: $extended)->cvStats;
            $cuts = $s['num_cuts'][0];
            $best = $best->with(numTrees: (int) $s['num_trees'][0], k: $s['k'][0], alpha: $s['alpha'][0], numCuts: is_nan($cuts) ? 0 : (int) $cuts);
            if (!$r->response->isClassification()) {
                $best = $best->with(nu: $s['nu'][0], q: $s['q'][0]);
            }
        })[0];
        $fit = self::printed(static fn () => Bart::bartMachine($r->data, $r->response, $best, 2, verbose: true))[0];
        self::assertStringEndsWith($fit, $text);
        self::sameText($name, substr($text, 0, -strlen($fit)));
    }

    /** @return array{string, list<string>} what the call prints, and its warnings */
    public static function printed(callable $call): array
    {
        $warnings = [];
        set_error_handler(static function (int $level, string $message) use (&$warnings): bool {
            $warnings[] = $message;
            return true;
        }, E_USER_WARNING);
        ob_start();
        try {
            $call();
        } finally {
            $output = (string) ob_get_clean();
            restore_error_handler();
        }
        return [$output, $warnings];
    }

    public static function refused(string $part, callable $call, string $class = \InvalidArgumentException::class): void
    {
        try {
            $call();
        } catch (\Throwable $e) {
            self::assertInstanceOf($class, $e, $e->getMessage());
            self::assertStringContainsString($part, $e->getMessage());
            return;
        }
        self::fail("nothing was thrown about $part");
    }

    /** @return list<float> the numbers column by column */
    public static function flat(Matrix $m): array
    {
        return array_merge(...array_map($m->column(...), range(0, $m->columns - 1)));
    }

    private static function first(Reference $r, int $n): DataTable
    {
        return DataTable::builder()->numbers('x1', array_slice(Reference::numbers($r->raw['x1']), 0, $n))
            ->numbers('x2', array_slice(Reference::numbers($r->raw['x2']), 0, $n))->factor('group', array_slice($r->factor('group'), 0, $n))->build();
    }

    private static function fromOne(array $folds): array
    {
        return array_map(static fn (int $f): float => $f + 1.0, $folds);
    }

    private static function kFold(CrossValidation $cv): callable
    {
        return static fn (string $name): array => match ($name) {
            'y_hat' => self::flat($cv->predictions),
            'folds' => self::fromOne($cv->folds),
            'L1_err' => $cv->l1Err,
            'L2_err' => $cv->l2Err,
            'rmse' => $cv->rmse,
            'PseudoRsq' => $cv->pseudoRsq,
            'confusion_matrix' => self::flat($cv->confusionMatrix[0]->values),
            'misclassification_error' => $cv->misclassificationError,
            'brier_score' => $cv->brierScore,
            'log_loss' => $cv->logLoss,
            'log_density' => $cv->logDensity,
            'pointwise_log_density' => self::flat($cv->pointwiseLogDensity),
        };
    }

    private static function ofFit(CvFit $fit, array $prediction): callable
    {
        return static fn (string $name): array => match (true) {
            $name === 'prediction' => $prediction,
            $name === 'folds' => self::fromOne($fit->folds),
            str_starts_with($name, 'trial_') => $fit->cvTrials->values(substr($name, 6)),
            default => $fit->cvStats->values($name),
        };
    }

    /** @return array<string, mixed> arguments of CvOptions */
    private static function grid(bool $regression): array
    {
        return ['numTreesCvs' => [5, 10], 'kCvs' => [2, 3], 'nuQCvs' => $regression ? [[3, 0.9], [10, 0.75]] : null, 'kFolds' => 3];
    }

    private const FLAGS = ['sampleKCvs' => [false, true], 'sparseCvs' => [true, false]];

    private const NOISE = ['heteroskedasticCvs' => [false, true]];

    private const MORE = ['alphaCvs' => [0.95, 0.5], 'numCutsCvs' => [0, 20]];

    public static function kinds(): array
    {
        return [['regression'], ['classification']];
    }

    #[DataProvider('kinds')]
    public function testTheStudiesAreRs(string $kind): void
    {
        $r = new Reference($kind);
        $this->expect($kind);
        $regression = $kind === 'regression';
        $first = self::first($r, 9);

        foreach ([1, 3] as $threads) {
            $cv = Bart::kFoldCv($r->data, $r->response, $r->options, ['k' => [2]], 5, $threads);
            $this->all('k_fold.', self::kFold($cv));
            self::assertSame(0, $cv->best);
            self::assertSame($regression ? $cv->rmse : $cv->brierScore, $cv->oosError);
            self::assertSame($cv->oosError, $cv->errors);
            self::assertSame($regression, $cv->confusionMatrix === null);
            self::assertSame(!$regression, $cv->l1Err === null && $cv->rmse === null);
        }
        $oneChain = Bart::kFoldCv($r->data, $r->response, $r->options->with(numChains: 0), ['k' => [2]], 5, 2);
        $this->all('k_fold_one_chain.', self::kFold($oneChain));
        $given = Bart::kFoldCv($r->data, $r->response, $r->options, ['k' => [2]], numThreads: 2, lossFunction: 'misclassification',
            foldsVec: $oneChain->folds);
        self::assertSame($this->expected['k_fold.y_hat'], self::flat($given->predictions));
        if (!$regression) {
            self::assertEqualsWithDelta($given->misclassificationError[0], $given->oosError[0], 5e-4);
            self::assertSame(['1', '0'], $given->confusionMatrix[0]->classes);
            $log = Bart::kFoldCv($r->data, $r->response, $r->options, ['k' => [1, 2, 5]], 5, 2, lossFunction: 'log', probRuleClass: 0.7);
            self::assertSame($log->logLoss, $log->oosError);
            self::assertCount(3, $log->confusionMatrix);
            self::assertSame(min($log->logLoss), $log->logLoss[$log->best]);
        }

        $grid = self::grid($regression);
        $cases = [
            'cv' => $grid,
            'cv_more' => [...$grid, ...self::MORE, 'cvChainShare' => 0.5, 'lossFunction' => $regression ? 'brier' : 'log'],
            'random' => [...$grid, 'search' => 'random', 'searchBudget' => 6],
            'halving' => [...$grid, 'search' => 'halving', 'searchBudget' => 6],
            'bayesopt' => [...$grid, 'search' => 'bayesopt', 'searchBudget' => 6],
            'cv_flags' => [...$grid, ...self::FLAGS],
            'flags_random' => [...$grid, ...self::FLAGS, 'search' => 'random', 'searchBudget' => 2],
        ];
        foreach ($cases as $name => $settings) {
            $shares = [];
            $fit = Bart::bartMachineCV($r->data, $r->response, $r->options, new CvOptions(...$settings), 2, static function (float $share) use (&$shares): void {
                $shares[] = $share;
            });
            $this->all("$name.", self::ofFit($fit, $fit->model->predict($first, 2)));
            self::assertSame(str_starts_with($name, 'cv'), $fit->cvTrials === null);
            self::assertSame($r->response->labels, $fit->model->classLabels);
            $sorted = $shares;
            sort($sorted);
            self::assertNotEmpty($shares);
            self::assertSame($sorted, $shares);
            self::assertTrue($shares[0] >= 0 && end($shares) <= 1);
        }

        if ($regression) {
            $this->noiseIsRs($r, $grid, $first);
        }

        $plain = Bart::varSelectionByPermute($r->data, $r->response, $r->options, 2, 39, 10, numThreads: 2);
        $flags = static fn (array $rule): array => array_map(static fn (string $f): float => (float) in_array($f, $rule, true), $plain->featureNames);
        $this->same('select.inclusion', $plain->inclusion);
        $this->same('select.chosen', [...$flags($plain->local), ...$flags($plain->globalMax), ...$flags($plain->globalSe)]);
        $this->same('select.local_cutoffs', $plain->localCutoffs);
        $this->same('select.global_max_cutoff', [$plain->globalMaxCutoff]);
        $this->same('select.global_se_cutoffs', $plain->globalSeCutoffs);

        $settings = ['numReplicates' => 2, 'numPermutations' => 39, 'numTrees' => 10, 'numTreesFinal' => 10, 'numThreads' => 2];
        $selection = Bart::varSelectionByPermuteCv($r->data, $r->response, $r->options, 3, ...$settings);
        $this->same('selection.error_by_method', self::flat($selection->errorByMethod));
        $this->same('selection.best_method', [(float) array_search($selection->bestMethod, ['local', 'global_max', 'global_se'], true)]);
        $this->same('selection.important_vars_cv',
            array_map(static fn (string $v): float => (float) array_search($v, $selection->featureNames, true), $selection->importantVars));
        self::assertEqualsCanonicalizing($selection->chosen[$selection->bestMethod], $selection->importantVars);
        self::assertSameSize($selection->featureNames, $selection->inclusion);
        $again = Bart::varSelectionByPermuteCv($r->data, $r->response, $r->options, ...$settings, foldsVec: $selection->folds);
        self::assertSame($selection->errorByMethod->toArray(), $again->errorByMethod->toArray());

        $model = $r->fit(2);
        $counts = $model->getVarCountsOverChain(CountType::Trees);
        $this->same('tree_counts', array_map(floatval(...), array_merge(...array_map(static fn (int $j): array => array_column($counts, $j),
            array_keys($counts[0])))));
        $this->same('tree_shares', $model->getVarPropsOverChain(CountType::Trees));
        $this->same('split_shares', $model->getVarPropsOverChain());
        $this->same('split_probs', $model->splitProbabilities());
        self::assertSame($model->featureNames, array_keys($model->splitProbabilities()));
        $this->same('split_concentrations', self::flat($model->splitConcentrations()));
        $y = $r->response->values;
        if ($regression) {
            $weights = self::flat($model->getProjectionWeights($r->data, $y, $first, 2));
            self::assertSameSize($this->expected['scaled_weights'], $weights);
            foreach ($this->expected['scaled_weights'] as $i => $w) {
                self::assertEqualsWithDelta($w, $weights[$i], 1e-10 * abs($w));
            }
            $this->compared['scaled_weights'] = true;
            self::assertSame($r->data->rows, $model->getProjectionWeights($r->data, $y)->rows);
            self::refused('3 values', static fn () => $model->getProjectionWeights($r->data, [1, 2, 3], $first));
        } else {
            self::refused('regression', static fn () => $model->getProjectionWeights($r->data, $y, $first));
        }

        $three = DataTable::fromColumns(['x1' => array_slice(Reference::numbers($r->raw['x1']), 0, 3),
            'x2' => array_slice(Reference::numbers($r->raw['x2']), 0, 3), 'extra' => [1, 2, 3], 'group' => ['violet', 'blue', 'red']]);
        $calls = [
            static fn () => $model->predict($three, verbose: true),
            static fn () => $model->bartMachineGetPosterior($three, verbose: true),
            static fn () => $model->calcCredibleIntervals($three, verbose: true),
            $regression ? static fn () => $model->calcPredictionIntervals($three, verbose: true) : static fn () => $model->predictClass($three, verbose: true),
        ];
        foreach ($calls as $call) {
            [$output, $warnings] = self::printed($call);
            self::assertSame('', $output);
            self::assertCount(1, $warnings);
            self::sameText("$kind.new_data", $warnings[0]);
        }
        self::assertSame(['', []], self::printed(static fn () => $model->predict($three)));
        self::assertSame(['', []], self::printed(static fn () => $model->predict($first, verbose: true)));

        $loaded = Model::fromBytes($model->toBytes());
        self::refused('loaded', static fn () => $loaded->splitProbabilities());
        self::refused('loaded', static fn () => $loaded->splitConcentrations());
        self::assertSame($counts, $loaded->getVarCountsOverChain(CountType::Trees));
        $plain = Bart::bartMachine($r->data, $r->response, $r->options->with(sparse: false), 2);
        self::refused('sparse', static fn () => $plain->splitProbabilities());
        $this->nothingLeft();
    }

    /** The log density as the loss, and heteroskedastic models */
    private function noiseIsRs(Reference $r, array $grid, DataTable $first): void
    {
        $forest = new ExtendedOptions(numVarianceTrees: 5);
        $all = new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5);
        $cases = [
            'cv_density' => [['lossFunction' => 'log_density'], null],
            'density_bayesopt' => [['lossFunction' => 'log_density', 'search' => 'bayesopt', 'searchBudget' => 6], null],
            'cv_hetero' => [self::NOISE, $forest],
            'hetero_random' => [[...self::NOISE, 'search' => 'random', 'searchBudget' => 2, 'lossFunction' => 'rmse'], $forest],
            'cv_hetero_prior' => [self::NOISE, new ExtendedOptions(numVarianceTrees: 5, variancePriorSd: 0.5)],
            'cv_all_hetero' => [[], $all],
        ];
        foreach ($cases as $name => [$settings, $extended]) {
            $fit = Bart::bartMachineCV($r->data, $r->response, $r->options, new CvOptions(...$grid, ...$settings), 2, extendedOptions: $extended);
            $heteroskedastic = $name === 'cv_all_hetero' || (isset($fit->cvStats['heteroskedastic']) && $fit->cvStats['heteroskedastic'][0] === 1.0);
            self::assertInstanceOf($heteroskedastic ? ExtendedModel::class : Model::class, $fit->model);
            $prediction = $fit->model->predict($first);
            $this->all("$name.", self::ofFit($fit, $heteroskedastic ? $prediction->values('mean') : $prediction));
        }
        $prior = new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5, variancePriorSd: 0.5);
        foreach (['k_fold_density' => null, 'k_fold_hetero' => $all, 'k_fold_hetero_prior' => $prior] as $name => $extended) {
            $cv = Bart::kFoldCv($r->data, $r->response, $r->options, ['k' => [2]], 5, 2, lossFunction: 'log_density', extendedOptions: $extended);
            $this->all("$name.", self::kFold($cv));
            self::assertSame([-$cv->logDensity[0]], $cv->oosError);
        }
        $cv = Bart::kFoldCv($r->data, $r->response, $r->options, ['k' => [2]], 2, lossFunction: 'rmse');
        self::assertTrue($cv->logDensity === null && $cv->pointwiseLogDensity === null);
    }

    #[DataProvider('kinds')]
    public function testTheMessagesAreRs(string $kind): void
    {
        $r = new Reference($kind);
        $regression = $kind === 'regression';
        [$output, $warnings] = self::printed(static fn () => Bart::bartMachine($r->data, $r->response, $r->options, 2, verbose: true));
        self::sameText("$kind.fit", $output);
        self::assertSame([], $warnings);
        $all = $r->options->with(numTrees: 7, dispersedStarts: true, thin: 2, numCuts: 20, sigSqEst: $regression ? 2.0 : null);
        self::sameText("$kind.fit_all", self::printed(static fn () => Bart::bartMachine($r->data, $r->response, $all, 2, verbose: true))[0]);
        $grid = self::grid($regression);
        self::cvText($r, new CvOptions(...$grid), "$kind.cv");
        $random = new CvOptions(...$grid, ...self::MORE, search: 'random', searchBudget: 3);
        self::cvText($r, $random, "$kind.cv_random");
        self::cvText($r, new CvOptions(...$grid, ...self::FLAGS), "$kind.cv_flags");
        if ($regression) {
            $forest = new ExtendedOptions(numVarianceTrees: 5);
            self::cvText($r, new CvOptions(...$grid, ...self::NOISE), "$kind.cv_hetero", $forest);
            self::cvText($r, new CvOptions(...$grid, ...self::NOISE, numCutsCvs: [0, 20], search: 'random', lossFunction: 'rmse'), "$kind.hetero_random", $forest);
        }
        self::cvText($r, new CvOptions(...$grid, ...self::FLAGS, numCutsCvs: [0, 20], search: 'random'), "$kind.flags_random");
        self::assertSame(['', []], self::printed(static function () use ($r, $grid): void {
            Bart::bartMachine($r->data, $r->response, $r->options, 2);
            Bart::bartMachineCV($r->data, $r->response, $r->options, new CvOptions(...$grid), 2);
        }));
        if ($regression) {
            $y = array_slice($r->response->values, 0, 4);
            self::sameText('few_rows.fit', self::printed(static fn () => Bart::bartMachine(self::first($r, 4), $y, $r->options->with(numTrees: 5), 2, verbose: true))[0]);
            $integers = self::printed(static fn () => Bart::bartMachine($r->data, range(1, $r->data->rows), $r->options, 2, verbose: true))[0];
            self::assertStringContainsString('The response y is integer', $integers);
            foreach (['permutations.10_0.05' => [10, 0.05], 'permutations.100_0.001' => [100, 0.001]] as $name => [$permutations, $alpha]) {
                $warnings = self::printed(static fn () => Bart::varSelectionByPermute($r->data, $r->response, $r->options, 1, $permutations, 5, $alpha, 2,
                    verbose: true))[1];
                self::assertCount(1, $warnings);
                self::sameText($name, $warnings[0]);
            }
            $warnings = self::printed(static fn () => Bart::varSelectionByPermuteCv($r->data, $r->response, $r->options, 2, 1, 5, 5, 0.0, 5, 0.5, 2, verbose: true))[1];
            self::assertCount(1, $warnings);
            self::sameText('permutations.5_0', $warnings[0]);
            self::assertSame(['', []], self::printed(static fn () => Bart::varSelectionByPermute($r->data, $r->response, $r->options, 1, 10, 5, 0.05, 2)));
            self::assertSame(['', []],
                self::printed(static fn () => Bart::varSelectionByPermute($r->data, $r->response, $r->options, 1, 19, 5, 0.05, 2, verbose: true)));
        } else {
            $named = Response::classes(array_map(static fn (float $v): string => $v === 1.0 ? 'yes' : 'no', $r->response->values));
            self::assertStringContainsString('where "yes" is considered the target level',
                self::printed(static fn () => Bart::bartMachine($r->data, $named, $r->options, 2, verbose: true))[0]);
        }
    }

    /** @return array{array<string, list<string>>, Options, DataTable, DataTable} the columns as texts, the options, the data and their first 9 rows */
    private static function multiclass(): array
    {
        $lines = file(self::directory('multiclass') . '/data.csv', FILE_IGNORE_NEW_LINES);
        $names = explode(',', array_shift($lines));
        $rows = array_map(static fn (string $l): array => array_combine($names, explode(',', $l)), $lines);
        $levels = array_values(array_unique(array_column($rows, 'g')));
        $table = static fn (array $rows): DataTable => DataTable::builder()->numbers('x1', Reference::numbers(array_column($rows, 'x1')))
            ->numbers('x2', Reference::numbers(array_column($rows, 'x2')))->factor('g', array_column($rows, 'g'), $levels)->build();
        return [array_column($rows, 'y'), new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 2, seed: 7), $table($rows),
            $table(array_slice($rows, 0, 9))];
    }

    public function testTheMulticlassStudiesAreRs(): void
    {
        $this->expect('multiclass');
        [$y, $options, $data, $first] = self::multiclass();
        $methods = ['sequential' => new MulticlassOptions(multiclassMethod: 'sequential', classOrder: ['lo', 'mid', 'hi']),
            'probit_independent' => new MulticlassOptions(), 'probit' => new MulticlassOptions(multiclassMethod: 'probit', referenceClass: 'lo')];
        foreach ($methods as $method => $multiclassOptions) {
            $model = Bart::bartMachineMulticlass($data, $y, $options, $multiclassOptions, 2);
            $d = $model->bartMachineConvergenceDiagnostics($data, numRows: 4, numThreads: 2);
            $this->all("convergence_$method.", static fn (string $name): array => $name === 'row'
                ? array_map(static fn (float $v): float => $v + 1, $d->values->values($name)) : $d->values->values($name));
            self::sameText("multiclass.convergence_$method", $d->text);
            self::assertSameSize($d->values->values('rhat'), $d->values->values('class'));
            self::assertNotContains(4.0, $model->bartMachineConvergenceDiagnostics()->values->values('quantity'));
            self::assertSame(['', []], self::printed(static fn () => $model->predict($data, 2, verbose: true)));
            $loaded = MulticlassModel::fromBytes($model->toBytes());
            self::refused('no record', static fn () => $loaded->bartMachineConvergenceDiagnostics($data));
        }
        $cv = new CvOptions(numTreesCvs: [5, 10], kCvs: [1, 2], kFolds: 3);
        foreach ([1, 3] as $threads) {
            $fit = Bart::bartMachineCV($data, Response::classes($y), $options, $cv, $threads);
            self::assertInstanceOf(MulticlassModel::class, $fit->model);
            $this->all('cv.', self::ofFit($fit, self::flat($fit->model->predict($first))));
            self::assertNull($fit->cvTrials);
        }
        $this->nothingLeft();
        $chosen = self::printed(static fn () => Bart::bartMachine($data, Response::classes($y), $options, 2, verbose: true))[0];
        self::sameText('multiclass.fit', $chosen);
        $text = self::printed(static fn () => Bart::bartMachineMulticlassCV($data, $y, $options, null, $cv, 2, verbose: true))[0];
        self::assertStringEndsWith($chosen, $text);
        self::sameText('multiclass.cv', substr($text, 0, -strlen($chosen)));
        $extra = DataTable::fromColumns(['x1' => [0], 'x2' => [0], 'g' => ['zebra'], 'extra' => [0]]);
        $model = $fit->model;
        foreach (['predict', 'bartMachineGetPosterior', 'calcCredibleIntervals', 'predictClass'] as $method) {
            self::assertStringContainsString('extra, g_zebra', self::printed(static fn () => $model->$method($extra, verbose: true))[1][0]);
        }
        self::refused('grid', static fn () => Bart::bartMachineCV($data, Response::classes($y), $options, new CvOptions(search: 'random')));
        self::refused('3 classes', static fn () => Bart::kFoldCv($data, Response::classes($y), $options, ['k' => [2]], 3));
    }

    public function testWrappersWarnOfNewData(): void
    {
        $extra = DataTable::fromColumns(['x1' => [0], 'x2' => [0], 'g' => ['zebra'], 'extra' => [0]]);
        $of = static fn (string $kind): WrapperModel => Bart::bartMachineLoad(self::directory('wrappers') . "/$kind.bart");
        $calls = [
            static fn () => $of('hurdle')->predictHurdle($extra, seed: 1, verbose: true),
            static fn () => $of('survival')->predictSurvival($extra, verbose: true),
            static fn () => $of('causal')->predictCausal($extra, verbose: true),
            static fn () => $of('recurrent')->predictRecurrent($extra, [[]], [1], verbose: true),
        ];
        foreach ($calls as $call) {
            self::assertStringContainsString('extra, g_zebra', self::printed($call)[1][0]);
        }
        self::assertCount(2, self::printed(static fn () => $of('survival')->bartMachineHazardRatio($extra, $extra, verbose: true))[1]);
        self::assertSame(['', []], self::printed(static fn () => $of('hurdle')->predictHurdle($extra, seed: 1)));
    }

    public function testRefusalsAndStopping(): void
    {
        $r = new Reference('regression');
        $c = new Reference('classification');
        $fit = static fn (CvOptions $cv, mixed ...$more): CvFit => Bart::bartMachineCV($r->data, $r->response, $r->options, $cv, ...$more);
        self::refused('search_budget', static fn () => $fit(new CvOptions(searchBudget: 3)));
        self::refused('num_folds', static fn () => $fit(new CvOptions(kFolds: 1)));
        self::refused('k_cvs', static fn () => $fit(new CvOptions(kCvs: [])));
        self::refused('regression only', static fn () => Bart::bartMachineCV($c->data, $c->response, $c->options, new CvOptions(nuQCvs: [[3, 0.9]])));
        self::refused('one fold per row', static fn () => $fit(new CvOptions(foldsVec: [0, 1])));
        self::refused('pairs', static fn () => new CvOptions(nuQCvs: [[3]]));
        self::refused('lossFunction must be', static fn () => new CvOptions(lossFunction: 'RMSE'));
        self::refused('search must be', static fn () => new CvOptions(search: 'all'));
        self::refused('lossFunction must be', static fn () => Bart::kFoldCv($r->data, $r->response, $r->options, ['k' => [2]], lossFunction: 'RMSE'));
        self::refused('for ordinal responses', static fn () => $fit(new CvOptions(lossFunction: 'rps')));
        $all = new ExtendedOptions(heteroskedastic: true);
        self::refused('not both', static fn () => $fit(new CvOptions(heteroskedasticCvs: [false, true]), extendedOptions: $all));
        self::refused('none of them twice', static fn () => $fit(new CvOptions(heteroskedasticCvs: [true, true])));
        self::refused('linear_covariates', static fn () => $fit(new CvOptions(), extendedOptions: new ExtendedOptions(linearCovariates: ['x1'])));
        foreach (['rmse', 'log_density'] as $loss) {
            self::refused('for regression', static fn () => Bart::bartMachineCV($c->data, $c->response, $c->options, new CvOptions(lossFunction: $loss)));
            self::refused('for regression', static fn () => Bart::kFoldCv($c->data, $c->response, $c->options, ['k' => [2]], lossFunction: $loss));
        }
        self::refused('for regression', static fn () => Bart::bartMachineCV($c->data, $c->response, $c->options, new CvOptions(heteroskedasticCvs: [false, true])));
        self::refused('for regression', static fn () => Bart::bartMachineCV($c->data, $c->response, $c->options, extendedOptions: $all));
        self::refused('for regression', static fn () => Bart::kFoldCv($c->data, $c->response, $c->options, ['k' => [2]], extendedOptions: $all));
        self::refused('num_folds', static fn () => Bart::varSelectionByPermuteCv($r->data, $r->response, $r->options, 1));
        $small = new CvOptions(...self::grid(true));
        $shares = [];
        $progress = static function (float $share) use (&$shares): bool {
            $shares[] = $share;
            return $share < 0.3;
        };
        self::refused('interrupted', static fn () => $fit($small, 1, $progress), InterruptedException::class);
        self::assertNotEmpty($shares);
        self::assertLessThan(1, end($shares));
        self::refused('interrupted', static fn () => Bart::varSelectionByPermuteCv($r->data, $r->response, $r->options, progress: static fn () => false),
            InterruptedException::class);
        [$y, $options, $data] = self::multiclass();
        self::refused('interrupted', static fn () => Bart::bartMachineMulticlassCV($data, $y, $options, progress: static fn () => false), InterruptedException::class);
        // an error handler that throws does not lose the engine's table or results
        set_error_handler(static fn (int $level, string $message): bool => throw new \ErrorException($message), E_USER_WARNING);
        try {
            self::refused('no variable can be selected', static fn () => Bart::varSelectionByPermute($r->data, $r->response, $r->options, 1, 10, 5, 0.05, 1,
                verbose: true), \ErrorException::class);
        } finally {
            restore_error_handler();
        }
        // the folds that a cross-validation drew, given
        $drawn = $fit($small, 2);
        $given = $fit(new CvOptions(...[...self::grid(true), 'foldsVec' => $drawn->folds]), 2);
        self::assertSame($drawn->folds, $given->folds);
        self::assertSame($drawn->cvStats['oos_error'], $given->cvStats['oos_error']);
        $closed = $r->fit(1);
        $closed->close();
        self::refused('closed', static fn () => $closed->splitProbabilities(), ClosedModelException::class);
    }
}
