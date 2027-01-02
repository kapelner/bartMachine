<?php

// The crash corpus in PHP: runs the cases and writes what the package makes of them (../README.md has the format, ../python/run.py is the template).
//
//     php -d ffi.enable=1 run.php CORPUS_DIR RESULTS_FILE [FIRST_CASE]

declare(strict_types=1);

use Kapelner\BartMachine\{AssumptionChecks, Bart, BcfModel, BcfOptions, CountType, CvOptions, DataTable, ExtendedOptions, Matrix, ModelCheck, MulticlassOptions, Options, PermutationTest, Response, ResponseTransform, VarianceEstimate, WrapperOptions};

require __DIR__ . '/../../../../php/vendor/autoload.php';

[, $corpus, $resultsFile] = $argv;
$first = (int) ($argv[3] ?? 0);
$out = fopen($resultsFile, 'a');
set_error_handler(static fn (int $level, string $text) => $level === E_USER_WARNING ? true : throw new ErrorException($text, 0, $level)); // PHP's own warnings are errors

function say(mixed ...$fields): void // not buffered: a crash loses nothing
{
    fwrite($GLOBALS['out'], implode("\t", array_map(static fn (mixed $f): string => strtr((string) $f, "\t\n\r", '   '), $fields)) . "\n");
}

function read(string $path): array
{
    return array_map(static fn (string $line): array => explode("\t", $line), explode("\n", rtrim(file_get_contents($path), "\n")));
}

function number(string $text): float // NaN is a missing value
{
    return match ($text) { 'NaN' => NAN, 'Inf' => INF, '-Inf' => -INF, default => (float) $text };
}

function written(float $v): string
{
    return is_nan($v) ? 'NaN' : (is_infinite($v) ? ($v > 0 ? 'Inf' : '-Inf') : sprintf('%.17g', $v));
}

/** The columns, [kind, name, values] each, from the line after the head, until a line that is none */
function readTable(array $lines, int &$at): array
{
    $columns = [];
    for (; in_array($lines[$at][0], ['number', 'factor'], true); $at++) {
        $f = $lines[$at];
        $k = (int) $f[2];
        $columns[] = [$f[0], $f[1], $f[0] === 'number' ? array_map(number(...), array_slice($f, 2))
            : array_map(static fn (string $c): ?string => $c === '-1' ? null : $f[3 + (int) $c], array_slice($f, 3 + $k))];
    }
    return $columns;
}

function table(array $columns): DataTable
{
    $builder = DataTable::builder();
    foreach ($columns as [$kind, $name, $values]) {
        $kind === 'number' ? $builder->numbers($name, $values) : $builder->factor($name, $values);
    }
    return $builder->build();
}

function cases(string $corpus): Generator
{
    $lines = read("$corpus/cases.txt");
    for ($at = 0; $at < count($lines); $at++) {
        $c = (object) (array_combine(['id', 'dataset', 'model', 'function'], array_slice($lines[$at++], 1, 4)) + ['arguments' => [], 'classes' => []]);
        while ($lines[$at][0] !== 'end') {
            $values = $lines[$at++];
            $kind = array_shift($values);
            if ($kind === 'training' || $kind === 'odd') {
                $c->$kind = readTable($lines, $at);
                continue;
            }
            if ($kind === 'rows') {
                $c->rows = array_map(intval(...), $values);
                continue;
            }
            $name = array_shift($values);
            if ($kind === 'events' || $kind === 'groups') {
                $lists = array_map(static fn (array $line): array => array_slice($line, 1), array_slice($lines, $at, (int) $values[0]));
                $at += count($lists);
                $c->arguments[$name] = $kind === 'groups' ? $lists
                    : array_map(static fn (array $times): array => array_map(number(...), array_values(array_filter($times, static fn (string $v): bool => $v !== ''))), $lists);
            } elseif ($kind === 'classes') {
                $k = (int) $values[0];
                $c->classes[$name] = array_slice($values, 1, $k);
                $c->arguments[$name] = array_map(static fn (string $code): string => $values[1 + (int) $code], array_slice($values, 1 + $k));
            } else {
                $convert = ['real' => number(...), 'integer' => intval(...), 'flag' => static fn (string $v): bool => $v === '1', 'text' => strval(...)][rtrim($kind, 's')];
                $c->arguments[$name] = str_ends_with($kind, 's') || count($values) > 1 ? array_map($convert, $values) : $convert($values[0]);
            }
        }
        yield $c;
    }
}

/** An object of options with those of the arguments that its constructor takes, which are then taken away */
function options(string $class, array &$a): object
{
    $names = array_column((new ReflectionMethod($class, '__construct'))->getParameters(), 'name');
    $mine = array_intersect_key($a, array_flip($names));
    $a = array_diff_key($a, $mine);
    return new $class(...$mine);
}

function refuseUnknown(array $a): void
{
    if ($a !== []) {
        throw new Error('there is no option ' . implode(', ', array_keys($a)));
    }
}

/** The arguments of a case by this package's names, and those of them that are options */
function arguments(object $c): array
{
    $a = [];
    foreach ($c->arguments as $name => $value) {
        $a[lcfirst(str_replace('_', '', ucwords($name, '_')))] = $value;
    }
    if (isset($a['sSqY'])) {
        $a['varianceEstimate'] = ['mse' => VarianceEstimate::Ols, 'mse_df' => VarianceEstimate::OlsDf, 'var' => VarianceEstimate::Variance][$a['sSqY']];
    }
    if (isset($a['responseTransform'])) {
        $a['responseTransform'] = ['none' => ResponseTransform::None, 'log' => ResponseTransform::Log][$a['responseTransform']];
    }
    if (isset($a['nuCvs'])) {
        $a['nuQCvs'] = array_map(null, $a['nuCvs'], $a['qCvs']);
        $a['kFolds'] = 2;
    }
    if (isset($a['linearCovariates'])) {
        $a['linearCovariates'] = (array) $a['linearCovariates'];
    }
    return [$a, array_diff_key($a, array_flip(['sSqY', 'nuCvs', 'qCvs', 'y', 'treatment', 'time', 'event', 'eventTimes', 'endTime']))];
}

/** Of bart_machine; R predicts the probability of the first level */
function response(object $c): Response
{
    return isset($c->classes['y']) ? Response::classes($c->arguments['y'], $c->classes['y'][0]) : Response::numeric($c->arguments['y']);
}

function fit(object $c, DataTable $x, int $threads): object
{
    [$a, $given] = arguments($c);
    $y = $a['y'] ?? null;
    $f = $c->function;
    if ($f === 'bart_machine_bcf') {
        $b = options(BcfOptions::class, $given);
        $known = $given;
        options(Options::class, $known); // those of it are taken away
        refuseUnknown($known);
        return Bart::bartMachineBcf($x, $a['treatment'], $y, BcfModel::defaultOptions()->with(...$given), $b, $threads);
    }
    if (is_bool($a['propensity'] ?? null)) {
        $given['propensity'] = $a['propensity'] ? WrapperOptions::PROPENSITY_ESTIMATED : WrapperOptions::PROPENSITY_NONE;
    }
    $o = options(Options::class, $given);
    $more = match ($f) { 'bart_machine' => null, 'bart_machine_cv' => CvOptions::class, 'bart_machine_multiclass' => MulticlassOptions::class,
        'bart_machine_extended', 'bart_machine_ordinal' => ExtendedOptions::class, default => WrapperOptions::class };
    $w = $more === null ? null : options($more, $given);
    $e = $f === 'bart_machine_cv' && $given !== [] ? options(ExtendedOptions::class, $given) : null;
    refuseUnknown($given);
    return match ($f) {
        'bart_machine' => Bart::bartMachine($x, response($c), $o, $threads),
        'bart_machine_cv' => Bart::bartMachineCV($x, $y, $o, $w, $threads, extendedOptions: $e)->model,
        'bart_machine_multiclass' => Bart::bartMachineMulticlass($x, $y, $o, $w, $threads),
        'bart_machine_extended' => Bart::bartMachineExtended($x, $y, $o, $w, $threads),
        'bart_machine_ordinal' => Bart::bartMachineOrdinal($x, $y, $c->classes['y'], $o, $w, $threads),
        'bart_machine_count' => Bart::bartMachineCount($x, $y, $o, $w, $threads),
        'bart_machine_hurdle' => Bart::bartMachineHurdle($x, $y, $o, $w, $threads),
        'bart_machine_survival' => Bart::bartMachineSurvival($x, $a['time'], $a['event'], $o, $w, $threads),
        'bart_machine_competing_risks' => Bart::bartMachineCompetingRisks($x, $a['time'], $a['event'], $o, $w, $threads),
        'bart_machine_recurrent' => Bart::bartMachineRecurrent($x, $a['eventTimes'], $a['endTime'], $o, $w, $threads),
        'bart_machine_causal' => Bart::bartMachineCausal($x, $a['treatment'], $y, $o, $w, $threads),
    };
}

const WANTED = [
    'bart_machine_extended' => ['mean', 'lower', 'upper', 'prediction_lower', 'prediction_upper'], 'bart_machine_ordinal' => ['class_probs'],
    'bart_machine_count' => ['mean', 'lower', 'upper', 'pi_lower', 'pi_upper', 'prob_zero'], 'bart_machine_hurdle' => ['mean', 'lower', 'upper', 'pi_lower', 'pi_upper'],
    'bart_machine_survival' => ['survival_mean', 'survival_lower', 'survival_upper'], 'bart_machine_competing_risks' => ['survival_mean', 'incidence_mean'],
    'bart_machine_recurrent' => ['expected_mean'], 'bart_machine_causal' => ['cate_mean', 'mu_0', 'mu_1'], 'bart_machine_bcf' => ['cate_mean', 'cate_lower', 'cate_upper'],
];

/** @return array<string, list<float>> */
function predictions(object $c, object $m, DataTable $x): array
{
    $f = $c->function;
    if ($f === 'bart_machine' || $f === 'bart_machine_cv') {
        $ci = $m->calcCredibleIntervals($x);
        $r = ['mean' => $m->predict($x), 'lower' => $ci->lower, 'upper' => $ci->upper];
        if (!$m->isClassification) {
            $pi = $m->calcPredictionIntervals($x);
            $r += ['prediction_lower' => $pi->lower, 'prediction_upper' => $pi->upper];
        }
        return $r;
    }
    if ($f === 'bart_machine_multiclass') {
        return ['mean' => array_merge(...$m->predict($x)->toArray())];
    }
    $of = static fn (string $name): array => array_map(static fn (int $i): mixed => $c->arguments[$name][$i], $c->rows);
    $r = match ($f) {
        'bart_machine_extended', 'bart_machine_ordinal' => $m->predict($x),
        'bart_machine_count' => $m->predictCount($x, 1.0),
        'bart_machine_hurdle' => $m->predictHurdle($x),
        'bart_machine_survival', 'bart_machine_competing_risks' => $m->predictSurvival($x),
        'bart_machine_recurrent' => $m->predictRecurrent($x, $of('event_times'), $of('end_time')),
        'bart_machine_causal' => $m->predictCausal($x),
        'bart_machine_bcf' => $m->bcfEffects($x),
    };
    $picked = [];
    foreach (WANTED[$f] as $name) {
        if (isset($r[$name])) {
            // matrices row by row; those of survival are times x rows (x events), whose columns are what is asked for
            $byRow = $r[$name] instanceof Matrix && !in_array($f, ['bart_machine_survival', 'bart_machine_competing_risks'], true);
            $picked[$name] = $byRow ? array_merge(...$r[$name]->toArray()) : $r->values($name);
        }
    }
    return $picked;
}

/** A matrix, or its rows, column by column */
function byColumn(Matrix|array $v): array
{
    return $v instanceof Matrix ? array_merge(...array_map($v->column(...), range(0, $v->columns - 1))) : array_merge(...array_map(static fn (int $j): array => array_column($v, $j), array_keys($v[0])));
}

/** The columns of these names that the table of a check has, and its other results that it has */
function columns(ModelCheck $t, array $names, string ...$more): array
{
    $r = [];
    foreach (array_intersect($names, array_keys($t->table[0])) as $name) {
        $r[$name] = array_map(static fn (array $row): float => (float) ($row[$name] ?? NAN), $t->table);
    }
    foreach ($more as $result => $member) {
        if (isset($t->$member)) {
            $r[$result] = $t->$member instanceof Matrix ? byColumn($t->$member) : (array) $t->$member;
        }
    }
    return $r;
}

/** The results of an analysis function, on one thread as R's: refits of a classification have a chain per thread */
function analysis(object $c, object $m, DataTable $x, string $name, array $values): array
{
    $given = arguments($c)[1];
    $o = options(Options::class, $given);
    $y = response($c);
    $tests = static fn (AssumptionChecks $t): array => ['statistic' => array_column($t->tests, 'statistic'), 'p_value' => array_column($t->tests, 'pValue')];
    $permuted = static fn (PermutationTest $t): array => ['fit' => [$t->fit], 'permuted_fits' => $t->permutedFits, 'p_value' => [$t->pValue]];
    switch ($name) {
        case 'get_var_counts_over_chain':
            return ['splits' => byColumn($m->getVarCountsOverChain(CountType::Splits)), 'trees' => byColumn($m->getVarCountsOverChain(CountType::Trees))];
        case 'get_var_props_over_chain':
            return ['splits' => array_values($m->getVarPropsOverChain(CountType::Splits)), 'trees' => array_values($m->getVarPropsOverChain(CountType::Trees))];
        case 'get_sigsqs':
            return ['sigsqs' => $m->getSigsqs()];
        case 'bart_machine_convergence_diagnostics':
            $d = $m->bartMachineConvergenceDiagnostics($x, numRows: 5, numThreads: 1)->values;
            $names = ['rhat', 'ess_bulk', 'ess_tail', 'geweke_z_max', 'max_rhat'];
            return array_combine($names, array_map($d->values(...), $names));
        case 'check_assumption_homoskedasticity':
            $t = $m->checkAssumptionHomoskedasticity($x, numPermutations: 3, numTrees: 5, seed: 1, plot: false, numThreads: 1);
            return $tests($t) + ['residuals' => $t->residuals];
        case 'check_assumption_independence':
            return $tests($m->checkAssumptionIndependence(order: range($x->rows, 1), numPermutations: 9, bartPermutations: 3, numTrees: 5, seed: 1, numThreads: 1));
        case 'check_assumption_error_normality':
            return $tests($m->checkAssumptionErrorNormality(plot: false));
        case 'check_calibration':
            return columns($m->checkCalibration($x, kFolds: 2, numBins: 5, seed: 1, plot: false, numThreads: 1), ['statistic', 'p_value'], folds: 'folds', pit: 'pit', p_hat: 'pHat');
        case 'log_predictive_density':
            return columns($m->logPredictiveDensity($x, kFolds: 2, seed: 1, numThreads: 1), ['log_density', 'se', 'mean'], pointwise: 'pointwise');
        case 'check_posterior_predictive':
            return columns($m->checkPosteriorPredictive($x, statistics: ['mean', 'variance', 'min', 'max'], numDraws: 20, seed: 1, plot: false, numThreads: 1),
                ['observed', 'mean', 'lower', 'upper', 'p_value'], replicated: 'replicated');
        case 'check_systematic_error_regions':
            return columns($m->checkSystematicErrorRegions($x, numSignFlips: 9, kFolds: 2, seed: 1, plot: false, numThreads: 1),
                ['n', 'mean_error', 'lower', 'upper', 'statistic', 'p_value', 'share_of_mse'], errors: 'errors');
        case 'check_extrapolation':
            return columns($m->checkExtrapolation($x, table($c->odd), plot: false, numThreads: 1), ['dissimilarity', 'flagged'], threshold: 'threshold');
        case 'cov_importance_test':
            return $permuted(Bart::covImportanceTest($x, $y, $o, [$values[0]], 3, 1));
        case 'linearity_test':
            return $permuted(Bart::linearityTest($x, $c->arguments['y'], $o, 3, numThreads: 1));
        case 'k_fold_cv':
            $r = Bart::kFoldCv($x, $y, $o, [], 2, 1);
            return ['predictions' => byColumn($r->predictions), 'folds' => $r->folds]
                + array_filter(['rmse' => $r->rmse, 'L1_err' => $r->l1Err, 'brier_score' => $r->brierScore, 'log_loss' => $r->logLoss], is_array(...));
        case 'investigate_var_importance':
            return ['mean' => Bart::investigateVarImportance($x, $y, $o, 2, 5, numThreads: 1)->mean()];
        case 'interaction_investigator':
            return ['mean' => byColumn(Bart::interactionInvestigator($x, $y, $o, 2, 5, 1)->mean)];
        case 'var_selection_by_permute':
            return ['inclusion' => Bart::varSelectionByPermute($x, $y, $o, 2, 3, 5, numThreads: 1)->inclusion];
        case 'rmse_by_num_trees':
            return ['rmses' => byColumn(Bart::rmseByNumTrees($x, $y, $o, [2, 5], 1, numThreads: 1))];
        case 'pd_plot':
            return ['averages' => byColumn($m->pdPlot($x, $values[0], array_map(number(...), array_slice($values, 1)), plot: false, numThreads: 1)->averages)];
        case 'get_projection_weights':
            return ['weights' => byColumn($m->getProjectionWeights($x, newData: table($c->training), numThreads: 1))];
        case 'tidy.bartMachine':
            return ['inclusion_proportion' => array_column($m->tidy(), 'inclusionProportion'), 'count' => array_column($m->tidy(), 'count')];
        case 'glance.bartMachine':
            $g = $m->glance();
            return array_map(static fn (int|float|null $v): array => [$v ?? NAN], ['nobs' => $g->nobs, 'num_predictors' => $g->numPredictors, 'num_trees' => $g->numTrees,
                'num_samples' => $g->numSamples, 'num_chains' => $g->numChains, 'rhat' => $g->rhat, 'sigma' => $g->sigma, 'rmse' => $g->rmse, 'r.squared' => $g->rSquared,
                'quantile' => $g->quantile, 'check_loss' => $g->checkLoss, 'pseudo.r1' => $g->pseudoR1, 'misclassification_error' => $g->misclassificationError]);
        case 'bartMachineArr':
            return ['mean' => Bart::predictBartMachineArr(Bart::bartMachineArr($x, $y, $o, 2, 1), table($c->training), 1)];
    }
    throw new Error("the runner does not know the analysis $name");
}

function attempt(string $what, callable $action): mixed
{
    try {
        return $action() ?? true;
    } catch (Throwable $e) { // the package's own errors; a crash ends the process
        $internal = $e instanceof Error || $e instanceof ErrorException || $e instanceof OutOfBoundsException || $e instanceof OutOfRangeException;
        say($what, $internal ? 'error' : 'refused', $internal ? get_class($e) . ': ' . $e->getMessage() : $e->getMessage());
        return null;
    }
}

function saved(object $m, string $what): object
{
    $path = tempnam(sys_get_temp_dir(), 'corpus');
    try {
        $m->bartMachineSave($path);
        say($what, 'sha256', hash_file('sha256', $path));
        return Bart::bartMachineLoad($path);
    } finally {
        unlink($path);
    }
}

function write(string $what, array $results): void
{
    foreach ($results as $name => $values) {
        say($what, $name, ...array_map(static fn (int|float $v): string => written((float) $v), $values));
    }
}

$tables = $analyses = [];
foreach (read("$corpus/analyses.txt") as $f) {
    $analyses[$f[0]][] = array_slice($f, 1);
}
foreach (cases($corpus) as $c) {
    if ((int) $c->id < $first) {
        continue;
    }
    say('case', $c->id, $c->dataset, $c->model);
    if (!isset($tables[$c->dataset])) {
        $at = 1;
        $tables[$c->dataset] = readTable(read("$corpus/data/{$c->dataset}.txt"), $at);
    }
    $columns = $tables[$c->dataset];
    $m = attempt('fit', static fn () => fit($c, table($columns), 2)); // of a cross-validation, its model
    if ($m !== null) {
        say('fit', 'ok');
        foreach (['training', 'odd'] as $what) {
            attempt($what, static fn () => write($what, predictions($c, $m, table($c->$what))));
        }
        if (!isset($c->arguments['factor_orders'])) { // no language can write a model with them
            $loaded = attempt('saved', static fn () => saved($m, 'saved'));
            if ($loaded !== null) {
                attempt('loaded', static fn () => write('loaded', predictions($c, $loaded, table($c->training))));
            }
            $again = attempt('threads', static fn () => fit($c, table($columns), 1));
            if ($again !== null) {
                attempt('threads', static fn () => saved($again, 'threads'));
            }
        }
        foreach ($analyses[$c->id] ?? [] as $f) {
            attempt("fn:$f[0]", static fn () => write("fn:$f[0]", analysis($c, $m, table($columns), $f[0], array_slice($f, 1))));
        }
        if (count($columns) > 1 && attempt('lacking', static fn () => predictions($c, $m, table(array_slice($c->training, 1)))) !== null) {
            say('lacking', 'ok');
        }
        if (attempt('text', static fn () => $m->summary()) !== null) {
            say('text', 'ok');
        }
    }
    say('end');
}
say('finished');
