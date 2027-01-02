<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BcfOptions;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\ExtendedOptions;
use Kapelner\BartMachine\Figure;
use Kapelner\BartMachine\InterruptedException;
use Kapelner\BartMachine\ModelCheck;
use Kapelner\BartMachine\MulticlassOptions;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\Response;
use Kapelner\BartMachine\ResponseTransform;
use Kapelner\BartMachine\VarianceEstimate;
use Kapelner\BartMachine\WrapperOptions;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\Attributes\Depends;
use PHPUnit\Framework\TestCase;

/**
 * The checks of fitted models against bindings/reference/diagnostics (make_diagnostics_reference.R): every number and text equal, for every kind of model of the reference but that
 * with soft splits, which no language has. As cpp_tests/test_model_checks.py checks them through the C interface.
 */
final class ModelChecksTest extends TestCase
{
    private const LEVELS = ['low', 'mid', 'high'];
    private const N = 80;
    private const CALL = ['seed' => 3, 'numThreads' => 2];
    /** The levels of the coverage in the reference files */
    private const SOME = [9, 24, 49, 74, 89, 94, 98];
    /** @var array<string, list<float>> */
    private static array $want = [];
    /** @var array<string, list<string>> */
    private static array $texts = [];
    /** @var array<string, true> */
    private static array $compared = [];
    /** @var array<string, list<mixed>> */
    private static array $of;
    private static DataTable $x;
    private static DataTable $gaps;
    /** @var array<string, object> */
    private static array $made = [];

    private static function folder(string $name): string
    {
        return dirname(__DIR__, 2) . "/bindings/reference/$name";
    }

    public static function setUpBeforeClass(): void
    {
        foreach (['calibration', 'causal', 'density', 'extrapolation', 'predictive', 'regions', 'survival'] as $part) {
            foreach (['', 'more_'] as $before) {
                foreach (NodesTest::numbersOf(self::folder("diagnostics/$before$part.txt")) as $name => $values) {
                    self::$want["$part/$name"] = $values;
                }
            }
        }
        foreach (['texts' => '', 'more_texts' => '', 'printed' => 'print/'] as $file => $before) {
            foreach (StudiesTest::textsOf(self::folder("diagnostics/$file.txt")) as $name => $lines) {
                self::$texts[$before . $name] = $lines;
            }
        }
        $lines = array_map(static fn (string $l): array => explode(',', $l), file(self::folder('wrappers/data.csv'), FILE_IGNORE_NEW_LINES));
        foreach (array_shift($lines) as $j => $name) {
            self::$of[$name] = $name === 'g' ? array_column($lines, $j) : array_map(floatval(...), array_column($lines, $j));
        }
        foreach (['x1' => [2, 73, 10], 'g' => [4, 65, 20]] as $name => [$from, $to, $by]) {
            self::$of["missing_$name"] = self::$of[$name];
            for ($i = $from; $i < $to; $i += $by) {
                self::$of["missing_$name"][$i] = null;
            }
        }
        self::$of['counts'] = array_map(static fn (float $v): float => round(3 * $v), self::$of['y_hurdle']); // no value is half
        self::$of['level'] = array_map(static fn (float $v): int => $v <= 0.8 ? 0 : ($v <= 1.6 ? 1 : 2), self::$of['y']);
        self::$of['label'] = array_map(static fn (int $l): string => self::LEVELS[$l], self::$of['level']);
        self::$of['event'] = array_map(intval(...), self::$of['event']);
        self::$of['upper'] = array_map(static fn (float $t, int $e): float => $e === 1 ? $t : INF, self::$of['time'], self::$of['event']);
        self::$of['folds'] = array_merge(...array_fill(0, 20, [7, 2, 9, 2]));
        self::$x = self::rows('x1', 'g', self::N);
        self::$gaps = self::rows('missing_x1', 'missing_g', self::N);
    }

    public static function tearDownAfterClass(): void
    {
        self::$made = [];
    }

    private static function rows(string $x1, string $g, int $count): DataTable
    {
        $first = static fn (string $name): array => array_slice(self::$of[$name], 0, $count);
        return DataTable::fromColumns(['x1' => $first($x1), 'x2' => $first('x2'), 'g' => $first($g)]);
    }

    private static function table(string $kind): DataTable
    {
        return $kind === 'incomplete' ? self::$gaps : self::$x;
    }

    private static function model(string $kind): object
    {
        return self::$made[$kind] ??= self::fit($kind);
    }

    private static function fit(string $kind): object
    {
        ['y' => $y, 'time' => $time, 'event' => $event, 'counts' => $counts, 'level' => $level, 'label' => $label] = self::$of;
        $o = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 1, seed: 11);
        $extended = static fn (Response|array $response, ExtendedOptions $e, mixed ...$changes): object =>
            Bart::bartMachineExtended(self::$x, $response, $changes === [] ? $o : $o->with(...$changes), $e, 2);
        // classes in the order low, mid, high: their numbers, as labels are sorted
        $classes = static fn (mixed ...$m): object => Bart::bartMachineMulticlass(self::$x, Response::classes($level), $o, new MulticlassOptions(...$m), 2);
        $given = array_map(static fn (float $v): float => 0.3 + 0.4 * $v, self::$of['x1']);
        $causal = static fn (array $response, mixed ...$w): object => Bart::bartMachineCausal(self::$x, self::$of['treatment'], $response, $o, new WrapperOptions(...$w), 2);
        return match ($kind) {
            'regression' => Bart::bartMachine(self::$x, $y, $o, 2),
            'heteroskedastic' => $extended($y, new ExtendedOptions(heteroskedastic: true, numVarianceTrees: 5)),
            'nonparametric' => $extended($y, new ExtendedOptions(), nonparametricErrors: true),
            'log' => $extended($time, new ExtendedOptions(), responseTransform: ResponseTransform::Log),
            'mixed' => $extended($y, new ExtendedOptions(linearCovariates: ['x2'], randomIntercepts: 'g')),
            'censored' => $extended($time, new ExtendedOptions(yUpper: self::$of['upper'])),
            'poisson' => Bart::bartMachineCount(self::$x, $counts, $o, null, 2),
            'negative_binomial' => Bart::bartMachineCount(self::$x, $counts, $o,
                new WrapperOptions(family: 'negative_binomial', exposure: array_map(static fn (float $v): float => 1 + $v, self::$of['x1'])), 2),
            'hurdle' => Bart::bartMachineHurdle(self::$x, self::$of['y_hurdle'], $o, null, 2),
            'class' => Bart::bartMachine(self::$x, Response::classes($event), $o, 2),
            'ordinal' => Bart::bartMachineOrdinal(self::$x, $label, self::LEVELS, $o, null, 2),
            'multiclass' => $classes(multiclassMethod: 'probit_independent'),
            'class_parts' => $extended(Response::classes($event), new ExtendedOptions(linearCovariates: ['x2'], randomIntercepts: 'g')),
            'ordinal_parts' => Bart::bartMachineOrdinal(self::$x, $label, self::LEVELS, $o, new ExtendedOptions(linearCovariates: ['x2']), 2),
            'log_parts' => $extended($time, new ExtendedOptions(linearCovariates: ['x2'], heteroskedastic: true, numVarianceTrees: 5), responseTransform: ResponseTransform::Log),
            'incomplete' => Bart::bartMachine(self::$gaps, $y, $o->with(useMissingData: true, missingIndicators: true), 2),
            'sequential' => $classes(multiclassMethod: 'sequential'),
            'probit' => $classes(multiclassMethod: 'probit', numMc: 50),
            'logit' => $classes(multiclassMethod: 'logit'),
            'quantile' => $extended($y, new ExtendedOptions(), quantile: 0.3, k: 5.0),
            'settings' => Bart::bartMachine(self::$x, $y, $o->with(numTrees: 5, numChains: 2, varianceEstimate: VarianceEstimate::Variance), 2),
            // log() of another platform can differ from that of the reference by a last bit
            'aft' => $extended(self::$want['survival/aft.response'], new ExtendedOptions(censored: array_map(static fn (int $e): bool => $e === 0, $event))),
            'discrete' => Bart::bartMachineSurvival(self::$x, $time, $event, $o, null, 2),
            'grid' => Bart::bartMachineSurvival(self::$x, $time, $event, $o, new WrapperOptions(numTimePoints: 8), 2),
            'causal' => $causal($y),
            'causal_binary' => $causal($event, binary: true),
            'causal_scores' => $causal($y, propensityScores: $given),
            'causal_none' => $causal($y, propensity: WrapperOptions::PROPENSITY_NONE, confLevel: 0.9),
            'bcf' => Bart::bartMachineBcf(self::$x, self::$of['treatment'], $y, $o, new BcfOptions(numEffectTrees: 5), 2),
        };
    }

    private static function loaded(string $kind): object
    {
        return Bart::fromBytes(self::model($kind)->toBytes());
    }

    /** @return array<string, mixed> */
    private static function newArguments(string $kind): array
    {
        $response = match ($kind) {
            'log', 'censored', 'log_parts' => 'time',
            'poisson', 'negative_binomial' => 'counts',
            'hurdle' => 'y_hurdle',
            'class', 'class_parts' => 'event',
            'ordinal' => 'label',
            'multiclass' => 'level',
            default => 'y',
        };
        $out = ['newData' => self::table($kind), 'newY' => array_reverse(self::$of[$response])];
        if (in_array($kind, ['poisson', 'negative_binomial'], true)) {
            $out['newExposure'] = array_map(static fn (float $v): float => 1 + $v, self::$of['x2']);
        }
        return $kind === 'censored' ? $out + ['newYUpper' => array_reverse(self::$of['upper'])] : $out;
    }

    private static function equal(string $name, array $values): void
    {
        self::$compared[$name] = true;
        NodesTest::same(self::$want, $name, array_map(floatval(...), $values));
    }

    private static function equalText(string $name, array $lines): void
    {
        self::$compared[$name] = true;
        self::assertSame(self::$texts[$name], $lines, $name);
    }

    private static function printed(string $name, ModelCheck $check, int $digits = 0): void
    {
        if (isset(self::$texts["print/$name"])) {
            self::equalText("print/$name", explode("\n", substr($check->text($digits), 0, -1)));
        }
    }

    /** @param array<int|string, string> $columns the name in the reference (or a number: the same), and the column */
    private static function equalColumns(string $name, array $table, array $columns): void
    {
        foreach ($columns as $to => $column) {
            self::equal("$name." . (is_int($to) ? $column : $to), array_column($table, $column));
        }
    }

    /** @return list<float> column by column */
    private static function numbers(\Kapelner\BartMachine\Matrix $m): array
    {
        return array_merge(...array_map($m->column(...), range(0, $m->columns - 1)));
    }

    private static function sameCalibration(string $kind, ModelCheck $check): void
    {
        $name = "calibration/$kind";
        self::equalColumns($name, $check->table, ['statistic', 'df', 'p_value']);
        self::assertSame([(float) self::N], array_values(array_unique(array_column($check->table, 'n'))));
        self::assertSame(isset(self::$want["$name.folds"]), isset($check->folds));
        if (isset($check->folds)) {
            self::equal("$name.folds", $check->folds);
        }
        if (isset($check->pit)) {
            self::assertSame(['location', 'spread', 'skewness', 'omnibus', 'coverage'], array_column($check->table, 'test'));
            self::equal("$name.pit", $check->pit);
            self::equalColumns($name, $check->histogram, ['density']);
            $bins = count($check->histogram);
            foreach ($check->histogram as $b => $bin) {
                self::assertSame([(float) ($b / $bins), (float) (($b + 1) / $bins)], [$bin['from'], $bin['to']]);
            }
            foreach (['lower', 'upper'] as $end) {
                $ends = array_column($check->histogram, $end);
                self::assertSame(array_fill(0, $bins, $ends[0]), $ends);
                self::equal("$name.density_$end", [$ends[0]]);
            }
            foreach (['from', 'to', 'n', 'coverage', 'lower', 'upper'] as $column) {
                self::equal("$name.group_$column", array_column($check->coverageByPrediction, $column));
            }
            $some = array_map(static fn (int $i): array => $check->coverage[$i], self::SOME);
            self::equalColumns($name, $some, ['coverage', 'coverage_lower' => 'lower', 'coverage_upper' => 'upper']);
            self::assertSame(array_map(static fn (int $i): float => $i / 100, range(1, 99)), array_column($check->coverage, 'level'));
            return;
        }
        self::assertCount(str_starts_with($kind, 'class') ? 2 : 3, $check->levels);
        self::equal("$name.bin_level", array_map(static fn (string $level): int => array_search($level, $check->levels, true), array_column($check->bins, 'level')));
        self::equalColumns($name, $check->bins, ['predicted', 'observed', 'lower', 'upper', 'bin_n' => 'n']);
        self::assertSame(array_values(array_unique(array_column($check->table, 'level'))), array_map(strval(...), array_keys($check->calibrationError)));
        self::equal("$name.calibration_error", $check->calibrationError);
        self::equal("$name.p_hat", self::numbers($check->pHat));
    }

    private static function sameDensity(string $kind, ModelCheck $check): void
    {
        self::assertCount(1, $check->table);
        self::assertSame((float) self::N, $check->table[0]['n']);
        self::equalColumns("density/$kind", $check->table, ['log_density', 'se', 'mean']);
        self::equal("density/$kind.pointwise", $check->pointwise);
    }

    /** @return list<array{string}> */
    public static function densities(): array
    {
        $names = [];
        foreach (['', 'more_'] as $before) {
            foreach (array_keys(NodesTest::numbersOf(self::folder("diagnostics/{$before}density.txt"))) as $name) {
                if (str_ends_with($name, '.pointwise') && $name !== 'soft.pointwise') {
                    $names[] = [substr($name, 0, -strlen('.pointwise'))];
                }
            }
        }
        return $names;
    }

    #[DataProvider('densities')]
    public function testCalibrationAndLogDensityAreRs(string $kind): void
    {
        if ($kind === 'settings') {
            self::sameDensity($kind, self::model($kind)->logPredictiveDensity(self::$x, ...self::CALL, kFolds: INF));
            return;
        }
        $new = str_ends_with($kind, '_new');
        $base = $new ? substr($kind, 0, -4) : $kind;
        $training = $new ? null : self::table($base);
        $given = self::CALL + ($new ? self::newArguments($base) : ['kFolds' => 3]);
        $check = self::model($base)->checkCalibration($training, ...$given, numBins: 5);
        self::sameCalibration($kind, $check);
        if ($kind === 'multiclass') {
            $words = static fn (array $lines): array => array_map(static fn (string $line): array =>
                preg_split('/ +/', trim(strtr($line, ['low' => '0', 'mid' => '1', 'high' => '2']))), $lines);
            self::$compared['print/calibration.multiclass'] = true;
            self::assertSame($words(self::$texts['print/calibration.multiclass']), $words(explode("\n", rtrim((string) $check))));
        } else {
            self::printed("calibration.$kind", $check);
        }
        $density = self::model($base)->logPredictiveDensity($training, ...$given);
        self::sameDensity($kind, $density);
        self::printed("density.$kind", $density);
    }

    public function testGivenFolds(): void
    {
        self::sameCalibration('given_folds', self::model('regression')->checkCalibration(self::$x, ...self::CALL, foldsVec: self::$of['folds'], numBins: 5));
        self::sameCalibration('given_groups', self::model('regression')->checkCalibration(self::$x, ...[...self::CALL, 'kFolds' => 3], numBins: 5, numGroups: 3, coverageLevel: 0.8));
    }

    private static function samePredictive(string $name, ModelCheck $check): void
    {
        self::equalColumns("predictive/$name", $check->table, ['observed', 'mean', 'lower', 'upper', 'p_value']);
        self::equal("predictive/$name.replicated", self::numbers($check->replicated));
    }

    public function testPosteriorPredictiveIsRs(): void
    {
        $statistics = ['mean', 'variance', 'skewness', 'min', 'max', 'share_zeros'];
        foreach (['regression', 'heteroskedastic', 'nonparametric', 'log', 'mixed', 'poisson', 'negative_binomial', 'hurdle'] as $kind) {
            foreach (['in_sample' => '', 'out_of_fold' => '_folds'] as $predictions => $after) {
                $check = self::model($kind)->checkPosteriorPredictive(self::$x, $statistics, $predictions, 3, ...self::CALL, numDraws: 40);
                self::samePredictive($kind . $after, $check);
                self::assertSame($statistics, array_column($check->table, 'statistic'));
                self::assertSame(array_fill(0, 6, 40.0), array_column($check->table, 'num_draws'));
            }
        }
        foreach (['log_parts' => 'log_parts', 'poisson_default' => 'poisson'] as $name => $kind) {
            $check = self::model($kind)->checkPosteriorPredictive(self::$x, ...self::CALL);
            self::samePredictive($name, $check);
            self::equalText("predictive.$name", array_column($check->table, 'statistic'));
            self::printed("predictive.$name", $check);
        }
    }

    public function testTheUsersStatistics(): void
    {
        $model = self::model('poisson');
        $few = self::CALL + ['numDraws' => 40, 'confLevel' => 0.8];
        $run = static fn (array $statistics): ModelCheck => $model->checkPosteriorPredictive(self::$x, $statistics, ...$few);
        $above = static fn (array $y): float => count(array_filter($y, static fn (float $v): bool => $v > 2)) / count($y);
        $squares = static fn (array $y): float => array_sum(array_map(static fn (float $v): float => $v * $v, $y));
        $check = $run(['above' => $above, 'max', $squares, 'max' => 'min', 'max']);
        self::samePredictive('functions', $check);
        self::equalText('predictive.functions', array_column($check->table, 'statistic'));
        self::printed('predictive.functions', $check);
        StudiesTest::refused('The statistic "two" must return one number for a vector of responses.', static fn () => $run(['two' => static fn (array $y): array => [1, 2]]));
        StudiesTest::refused('not defined for the data or for a simulated set: none.', static fn () => $run(['none' => static fn (array $y): float => NAN]));
        StudiesTest::refused('statistics must have names of statistics (mean, variance, skewness, min, max, share_zeros)', static fn () => $run(['median']));
        StudiesTest::refused('statistics must have names of statistics and functions', static fn () => $run([3]));
        StudiesTest::refused('mine', static fn () => $run([static fn (array $y) => throw new \RuntimeException('mine')]), \RuntimeException::class);
    }

    public function testSurvivalIsRs(): void
    {
        $new = ['newData' => self::$x, 'newTime' => array_reverse(self::$of['time']), 'newEvent' => array_reverse(self::$of['event'])];
        $calls = [
            'discrete' => ['discrete', ['kFolds' => 3]], 'grid' => ['grid', ['kFolds' => 3, 'times' => [0.5, 1, 2]]], 'aft' => ['aft', ['kFolds' => 3]],
            'new' => ['discrete', $new + ['numGroups' => 2]], 'aft_new' => ['aft', $new], 'time' => ['censored', ['kFolds' => 3, 'logScale' => false]],
            'time_new' => ['censored', $new + ['logScale' => false, 'times' => [0.5, 1.0], 'numGroups' => 1]],
            'settings' => ['discrete', ['confLevel' => 0.8, 'numGroups' => 5, 'foldsVec' => self::$of['folds']]],
        ];
        self::$compared['survival/aft.response'] = true;
        foreach ($calls as $name => [$kind, $given]) {
            $check = self::model($kind)->checkSurvivalPredictions(isset($given['newData']) ? null : self::$x, ...self::CALL, ...$given);
            self::equalColumns("survival/$name", $check->summary, ['estimate', 'lower', 'upper']);
            self::equalColumns("survival/$name", $check->riskGroups, ['n', 'observed', 'expected', 'statistic', 'p_value']);
            self::equalColumns("survival/$name", $check->brier, ['time', 'brier', 'brier_km', 'scaled_brier']);
            self::equalColumns("survival/$name", $check->curves, ['predicted', 'km' => 'observed', 'km_lower' => 'lower', 'km_upper' => 'upper', 'at_risk']);
            if ($name === 'grid') {
                self::equal('survival/grid.survival', self::numbers($check->survival));
            }
            self::printed("survival.$name", $check);
            self::printed("survival.$name.digits5", $check, 5);
            self::assertStringStartsWith($check->title, (string) $check);
        }
        $model = self::model('discrete');
        StudiesTest::refused('Give new_data, new_time and new_event together.', static fn () => $model->checkSurvivalPredictions(self::$x, newTime: self::$of['time']));
        $none = ['newEvent' => array_fill(0, self::N, false)] + $new;
        StudiesTest::refused('There are no events, so there is nothing to compare', static fn () => $model->checkSurvivalPredictions(null, ...$none));
        StudiesTest::refused('needs a model of bart_machine_survival()', static fn () => self::model('regression')->checkSurvivalPredictions(self::$x));
        StudiesTest::refused('check_calibration() does not support survival models: see check_survival_predictions().', static fn () => $model->checkCalibration(self::$x));
    }

    public function testCausalAssumptionsAreRs(): void
    {
        $given = array_map(static fn (float $v): float => 0.3 + 0.4 * $v, self::$of['x1']);
        $calls = [
            'folds' => ['causal', ['kFolds' => 3]], 'model' => ['causal', ['propensity' => 'model', 'estimand' => 'ATT']], 'given' => ['causal', ['propensity' => $given, 'estimand' => 'ATC']],
            'binary' => ['causal_binary', ['kFolds' => 3]], 'bcf' => ['bcf', ['kFolds' => 3]], 'scores' => ['causal_scores', ['kFolds' => 3]], 'none' => ['causal_none', ['kFolds' => 3]],
        ];
        foreach ($calls as $name => [$kind, $arguments]) {
            $check = self::model($kind)->checkCausalAssumptions(self::$x, ...self::CALL, ...$arguments);
            foreach (array_keys(self::$want) as $key) {
                if (str_starts_with($key, "causal/$name.")) {
                    [$member, $column] = [...explode('.', substr($key, strlen("causal/$name."))), null];
                    self::equal($key, $column === null ? $check->$member : array_column($check->$member, $column));
                }
            }
            self::printed("causal.$name", $check);
            self::printed("causal.$name.digits5", $check, 5);
        }
        $check = static fn (string $kind, mixed ...$o): \Closure => static fn () => self::model($kind)->checkCausalAssumptions(self::$x, ...$o);
        StudiesTest::refused('propensity = FALSE', $check('causal_none', propensity: 'model'));
        StudiesTest::refused('above 0 and below 1', $check('causal', propensity: array_fill(0, self::N, 0)));
        StudiesTest::refused('a score, not missing, for each of the 80 training rows', $check('causal', propensity: [0.5]));
        StudiesTest::refused("propensity must be 'model', not 'scores'", $check('causal', propensity: 'scores'));
        StudiesTest::refused("estimand must be 'ATE' or 'ATT' or 'ATC', not 'LATE'", $check('causal', estimand: 'LATE'));
        StudiesTest::refused('this object has the class "bartMachineCount"', $check('poisson'));
        StudiesTest::refused('this object has the class "bartMachineBCF"', static fn () => self::model('bcf')->checkCalibration(self::$x));
    }

    public function testErrorRegionsAreRs(): void
    {
        $elsewhere = DataTable::fromColumns(['time' => self::$of['time'], 'end_time' => self::$of['end_time']]);
        $calls = ['regression' => [], 'class' => [], 'poisson' => [], 'hurdle' => [], 'mixed' => [], 'incomplete' => [], 'elsewhere' => ['searchIn' => $elsewhere],
            'deep' => ['newData' => self::$x, 'newY' => array_reverse(self::$of['y']), 'maxDepth' => 3, 'minSize' => 5]];
        foreach (['negative_binomial', 'hurdle', 'class', 'censored'] as $kind) {
            $calls["{$kind}_new"] = array_diff_key(self::newArguments($kind), ['newYUpper' => 0]);
        }
        foreach ($calls as $name => $arguments) {
            $kind = in_array($name, ['deep', 'elsewhere'], true) ? 'regression' : str_replace('_new', '', $name);
            $check = self::model($kind)->checkSystematicErrorRegions(self::table($kind), ...self::CALL, ...$arguments, numSignFlips: 39, kFolds: 3);
            self::equalColumns("regions/$name", $check->table, ['n', 'mean_error', 'lower', 'upper', 'statistic', 'p_value', 'share_of_mse']);
            self::equal("regions/$name.errors", $check->errors);
            self::equal("regions/$name.region_of_record", $check->regionOfRecord);
            self::equalText("regions.$name", array_column($check->table, 'region'));
            self::printed("regions.$name", $check);
        }
    }

    public function testExtrapolationIsRs(): void
    {
        $far = DataTable::fromColumns(['x1' => [-1, 0.2, 0.5, 3, 0.7], 'x2' => [0.5, 0.5, 9, -9, 0.1], 'g' => array_slice(self::$of['g'], 0, 5)]);
        foreach (['regression', 'multiclass', 'mixed', 'heteroskedastic', 'class_parts', 'ordinal', 'quantile', 'incomplete'] as $kind) {
            $check = self::model($kind)->checkExtrapolation(self::table($kind), $kind === 'incomplete' ? self::rows('missing_x1', 'missing_g', 5) : $far, numThreads: 2);
            $name = "extrapolation/$kind";
            self::equalColumns($name, $check->table, ['dissimilarity']);
            self::equal("$name.flagged", array_map(static fn (?bool $f): float => $f === null ? NAN : (float) $f, array_column($check->table, 'flagged')));
            self::equal("$name.nearest", array_map(static fn (float $row): float => $row + 1, array_column($check->table, 'nearest'))); // from 0 here
            self::equal("$name.training", $check->training);
            self::equal("$name.threshold", [$check->threshold]);
            self::equal("$name.weights", $check->weights);
            self::equalText("extrapolation.$kind", array_column($check->table, 'outside'));
            self::printed("extrapolation.$kind", $check);
        }
    }

    #[Depends('testCalibrationAndLogDensityAreRs')]
    #[Depends('testGivenFolds')]
    #[Depends('testPosteriorPredictiveIsRs')]
    #[Depends('testTheUsersStatistics')]
    #[Depends('testSurvivalIsRs')]
    #[Depends('testCausalAssumptionsAreRs')]
    #[Depends('testErrorRegionsAreRs')]
    #[Depends('testExtrapolationIsRs')]
    public function testEveryNumberAndTextOfTheReferenceWasCompared(): void
    {
        $left = array_diff(array_keys(self::$want + self::$texts), array_keys(self::$compared));
        self::assertSame([], array_values(array_filter($left, static fn (string $name): bool => !str_contains($name, '/soft.'))));
    }

    public function testLoadedModels(): void
    {
        foreach (['regression', 'mixed', 'log', 'class', 'ordinal', 'multiclass', 'poisson', 'hurdle'] as $kind) {
            $loaded = self::loaded($kind);
            StudiesTest::refused(in_array($kind, ['poisson', 'hurdle'], true) ? 'needs the training data, which a model loaded from a file does not have: rebuild the model.'
                : 'check_calibration() needs the training data, which an imported model does not have (see bart_machine_import): rebuild the model.',
                static fn () => $loaded->checkCalibration(self::$x));
            // the model itself still predicts new data
            $check = $loaded->checkCalibration(null, ...self::CALL, ...self::newArguments($kind), numBins: 5);
            self::equal("calibration/{$kind}_new.statistic", array_column($check->table, 'statistic'));
            if (in_array($kind, ['class', 'hurdle'], true)) {
                $regions = $loaded->checkSystematicErrorRegions(null, ...self::CALL, ...self::newArguments($kind), numSignFlips: 39);
                self::equal("regions/{$kind}_new.statistic", array_column($regions->table, 'statistic'));
            }
        }
        $survival = self::loaded('discrete');
        $check = $survival->checkSurvivalPredictions(null, self::$x, array_reverse(self::$of['time']), array_reverse(self::$of['event']), ...self::CALL, numGroups: 2);
        self::equal('survival/new.estimate', array_column($check->summary, 'estimate'));
        $other = 'needs the training data, which a model loaded from a file does not have';
        StudiesTest::refused($other, static fn () => $survival->checkSurvivalPredictions(self::$x));
        StudiesTest::refused($other, static fn () => self::loaded('causal')->checkCausalAssumptions(self::$x));
        StudiesTest::refused($other, static fn () => self::loaded('poisson')->checkPosteriorPredictive(self::$x));
        StudiesTest::refused('check_extrapolation() needs the training data', static fn () => self::loaded('regression')->checkExtrapolation(self::$x, self::$x));
    }

    public function testWhatIsRefused(): void
    {
        $calibration = static fn (string $kind, mixed ...$o): \Closure => static fn () => self::model($kind)->checkCalibration(self::$x, ...$o);
        $x = self::$x;
        $y = array_reverse(self::$of['y']);
        StudiesTest::refused('give the table the model was fitted to', static fn () => self::model('regression')->checkCalibration(null));
        foreach ([
            'Give new_data and new_y together.' => ['newY' => $y],
            'new_y must have a value, not missing, for each row of new_data.' => ['newData' => $x, 'newY' => array_slice($y, 0, 5)],
            'new_y_upper is for models built with censored or y_upper' => ['newData' => $x, 'newY' => $y, 'newYUpper' => $y],
            'new_exposure is for count models.' => ['newData' => $x, 'newY' => $y, 'newExposure' => 1.0],
            'new_data has rows with missing values' => ['newData' => self::$gaps, 'newY' => $y],
            'k_folds must be at least 2 and at most the number of rows (Inf for leave-one-out).' => ['kFolds' => 81],
            'k_folds must be at least 2' => ['kFolds' => NAN],
            'folds_vec must have at least two folds.' => ['foldsVec' => array_fill(0, self::N, 4)],
            'folds_vec must have the fold of each of the 80 training rows' => ['foldsVec' => [1, 2]],
            'conf_level' => ['confLevel' => 1.0],
            'num_bins' => ['numBins' => 1],
        ] as $message => $given) {
            StudiesTest::refused($message, $calibration('regression', ...$given));
        }
        StudiesTest::refused('new_y must be positive: the model is one of log(y).', $calibration('log', newData: $x, newY: array_fill(0, self::N, 0)));
        StudiesTest::refused('new_y must have whole numbers: the model is of counts.', $calibration('poisson', newData: $x, newY: array_fill(0, self::N, 0.5)));
        StudiesTest::refused('new_y has levels the model was not trained on: 3.', $calibration('multiclass', newData: $x, newY: [3, ...array_slice(self::$of['level'], 1)]));
        StudiesTest::refused('new_y must have a value, not missing', $calibration('ordinal', newData: $x, newY: [null, ...array_slice(self::$of['label'], 1)]));
        StudiesTest::refused('check_calibration() does not support quantile models (this one was built with quantile = 0.3)', $calibration('quantile'));
        $predictive = static fn (string $kind, mixed ...$o): \Closure => static fn () => self::model($kind)->checkPosteriorPredictive(self::$x, ...$o);
        StudiesTest::refused('for the probabilities of a classification model see check_calibration().', $predictive('class'));
        StudiesTest::refused('check_posterior_predictive() does not support censored responses', $predictive('censored'));
        StudiesTest::refused("predictions must be 'in_sample' or 'out_of_fold', not 'all'", $predictive('regression', predictions: 'all'));
        $regions = static fn (string $kind, mixed ...$o): \Closure => static fn () => self::model($kind)->checkSystematicErrorRegions(self::$x, ...$o);
        StudiesTest::refused('binary classification models, not for ordinal ones, which have an error per level.', $regions('ordinal'));
        StudiesTest::refused('does not support censored responses, whose errors are not known', $regions('censored'));
        StudiesTest::refused('search_in must have a row for each of the 80 records; it has 5.', $regions('regression', searchIn: DataTable::fromColumns(['a' => [1, 1, 1, 1, 1]])));
        StudiesTest::refused('for models of bartMachine()', static fn () => self::model('poisson')->checkExtrapolation(self::$x, self::$x));
    }

    public function testStoppingAndThreads(): void
    {
        $stop = ['kFolds' => INF, 'progress' => static fn (float $share): bool => false];
        foreach (['regression', 'mixed', 'ordinal', 'multiclass', 'poisson', 'hurdle'] as $kind) {
            StudiesTest::refused('', static fn () => self::model($kind)->checkCalibration(self::$x, ...$stop), InterruptedException::class);
        }
        StudiesTest::refused('', static fn () => self::model('causal')->checkCausalAssumptions(self::$x, ...$stop), InterruptedException::class);
        StudiesTest::refused('time limit', static fn () => self::model('mixed')->checkCalibration(self::$x, kFolds: INF, timeLimit: 0.05), InterruptedException::class);
        $found = [];
        foreach ([1, 2] as $threads) {
            $check = self::model('mixed')->checkCalibration(self::$x, seed: 3, kFolds: 3, numThreads: $threads);
            $found[] = [(string) $check, $check->folds, $check->pit, $check->histogram, $check->coverage];
        }
        self::assertSame($found[0], $found[1]);
        $closed = self::loaded('regression');
        $closed->close();
        $this->expectException(ClosedModelException::class);
        $closed->checkCalibration(self::$x);
    }

    public function testTheFiguresAndTheResults(): void
    {
        $few = self::CALL + ['kFolds' => 3];
        $mixed = self::model('mixed');
        $calibration = $mixed->checkCalibration(self::$x, ...$few);
        $figures = [$calibration->figure, self::model('ordinal')->checkCalibration(self::$x, ...$few)->figure, self::model('poisson')->checkPosteriorPredictive(self::$x, ...self::CALL)->figure,
            $mixed->checkSystematicErrorRegions(self::$x, ...$few)->figure, $mixed->checkExtrapolation(self::$x, self::$x)->figure];
        $survival = self::model('discrete')->checkSurvivalPredictions(self::$x, ...$few);
        $causal = self::model('causal')->checkCausalAssumptions(self::$x, ...$few);
        self::assertNull($survival->figure);
        self::assertSame(['brier', 'riskGroups'], array_keys($survival->figures));
        self::assertSame(['overlap', 'balance', 'sensitivity'], array_keys($causal->figures));
        foreach ([...$figures, ...array_values($survival->figures), ...array_values($causal->figures)] as $figure) {
            self::assertInstanceOf(Figure::class, $figure);
            $panels = json_decode($figure->json(), true)['panels'];
            self::assertNotSame([], $panels);
            foreach ($panels as $panel) {
                self::assertNotSame([], $panel['layers']);
            }
            self::assertStringStartsWith("\x89PNG", $figure->png(400, 250 * count($panels)));
        }
        $without = $mixed->checkCalibration(self::$x, ...$few, plot: false);
        self::assertNull($without->figure);
        self::assertSame($calibration->figure->json(), $without->plot()->json());
        $density = $mixed->logPredictiveDensity(self::$x, ...$few);
        self::assertNull($density->figure);
        self::assertNull($density->plot());
        self::assertFalse(isset($density->bins));
        StudiesTest::refused('the check has no "bins"', static fn () => $density->bins, \OutOfBoundsException::class);
        StudiesTest::refused('read-only', static function () use ($density): void {
            $density->table = [];
        }, \LogicException::class);
    }
}
