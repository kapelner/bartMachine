<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\BartMachineBuild;
use Kapelner\BartMachine\BcfModel;
use Kapelner\BartMachine\BcfOptions;
use Kapelner\BartMachine\DataTable;
use Kapelner\BartMachine\Options;
use Kapelner\BartMachine\WrapperModel;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** Covariates that have the name of a column that the model adds, and the imputation of the covariates of a causal forest. */
final class AddedColumnsTest extends TestCase
{
    private const N = 80;

    /** @return list<mixed> a value per row */
    private static function rows(callable $of): array
    {
        return array_map($of, range(0, self::N - 1));
    }

    /** @return list<float> */
    private static function a(): array
    {
        return self::rows(static fn (int $i): float => (37 * $i % self::N) / self::N);
    }

    /** @return list<float> */
    private static function b(): array
    {
        return self::rows(static fn (int $i): float => (23 * $i % 79) / 79);
    }

    private static function fit(string $kind, DataTable $x, bool $wait = true, ?array $constraints = null, ?bool $impute = null): WrapperModel|BcfModel|BartMachineBuild
    {
        $settings = ['numTrees' => 5, 'numBurnIn' => 20, 'numSamples' => 30, 'numChains' => 2, 'seed' => 3];
        $options = new Options(...$settings, interactionConstraints: $constraints);
        $treatment = self::rows(static fn (int $i): int => $i % 3 === 0 ? 1 : 0);
        [$a, $b] = [self::a(), self::b()];
        $y = self::rows(static fn (int $i): float => 2 * $a[$i] + $b[$i] + 0.5 * $treatment[$i] + 0.1 * sin($i));
        $time = self::rows(static fn (int $i): int => 1 + 7 * $i % 5);
        return match ($kind) {
            'causal' => Bart::bartMachineCausal($x, $treatment, $y, $options, wait: $wait),
            'survival' => Bart::bartMachineSurvival($x, $time, self::rows(static fn (int $i): int => $i % 4 === 0 ? 0 : 1), $options, wait: $wait),
            'competing_risks' => Bart::bartMachineCompetingRisks($x, $time, self::rows(static fn (int $i): int => $i % 3), $options, wait: $wait),
            'recurrent' => Bart::bartMachineRecurrent($x, self::histories(), array_fill(0, self::N, 4), $options, wait: $wait),
            'bcf' => Bart::bartMachineBcf($x, $treatment, $y, BcfModel::defaultOptions()->with(...$settings), new BcfOptions(numEffectTrees: 3, impute: $impute), wait: $wait),
        };
    }

    private static function histories(): array
    {
        return self::rows(static fn (int $i): array => $i % 2 === 0 ? [1, 2 + self::b()[$i]] : []);
    }

    /** @return list<float> */
    private static function predicted(string $kind, WrapperModel|BcfModel $model, DataTable $x): array
    {
        return match ($kind) {
            'causal' => $model->predictCausal($x)->values('cate_mean'),
            'survival' => $model->predictSurvival($x)->values('survival_mean'),
            'competing_risks' => $model->predictSurvival($x)->values('incidence_mean'),
            'recurrent' => $model->predictRecurrent($x, self::histories(), array_fill(0, self::N, 4))->values('expected_mean'),
            'bcf' => $model->bcfEffects($x)->values('cate_mean'),
        };
    }

    /** @return array{mixed, list<string>} what the call returns, and its warnings */
    private static function warned(callable $call): array
    {
        $value = null;
        $warnings = StudiesTest::printed(static function () use ($call, &$value): void {
            $value = $call();
        })[1];
        return [$value, $warnings];
    }

    public static function kinds(): array
    {
        return [['causal', 'treatment'], ['survival', 'time'], ['competing_risks', 'time'], ['recurrent', 'num_previous'], ['bcf', 'propensity']];
    }

    #[DataProvider('kinds')]
    public function testACovariateWithTheNameOfAnAddedColumn(string $kind, string $added): void
    {
        $x = DataTable::fromColumns([$added => self::a(), 'b' => self::b()]);
        [$model, $warnings] = self::warned(static fn () => self::fit($kind, $x));
        self::assertSame(["The model adds a column \"$added\" of its own, so the covariate \"$added\" is called \"x_$added\" in the model (its trees and variable importances). "
            . "New data keep the name \"$added\"."], $warnings);
        self::assertSame([$added, 'b'], array_column($model->trainingColumns, 'name'));
        $other = DataTable::fromColumns(["x_$added" => self::a(), 'b' => self::b()]);
        [$unchanged, $none] = self::warned(static fn () => self::fit($kind, $other));
        self::assertSame([], $none);
        $want = self::predicted($kind, $unchanged, $other);
        self::assertSame($want, self::predicted($kind, $model, $x));
        [$loaded, $none] = self::warned(static fn () => Bart::fromBytes($model->toBytes()));
        self::assertSame([], $none);
        self::assertSame($want, self::predicted($kind, $loaded, $x));
        [$build, $none] = self::warned(static fn () => self::fit($kind, $x, false));
        self::assertSame([], $none);
        [$waited, $later] = self::warned(static fn () => $build->bartMachineWait());
        self::assertSame($warnings, $later);
        self::assertSame($want, self::predicted($kind, $waited, $x));
    }

    public function testInInteractionConstraintsTheNameIsTheCovariateAndTheNumberTheAddedColumn(): void
    {
        $x = DataTable::fromColumns(['time' => self::a(), 'b' => self::b()]);
        $other = DataTable::fromColumns(['x_time' => self::a(), 'b' => self::b()]);
        [$model] = self::warned(static fn () => self::fit('survival', $x, constraints: [['time'], ['b', 2]]));
        self::assertSame(self::predicted('survival', self::fit('survival', $other, constraints: [['x_time'], ['b', 'time']]), $other), self::predicted('survival', $model, $x));
        StudiesTest::refused('no column 3', static fn () => self::fit('survival', $x, constraints: [[3]]));
    }

    public function testACausalForestImputesItsCovariates(): void
    {
        $a = self::a();
        $g = array_map(static fn (float $v): string => $v < 0.4 ? 'low' : ($v < 0.7 ? 'mid' : 'top'), $a);
        $missing = static fn (array $values, int $every): array => self::rows(static fn (int $i): mixed => $i % $every === 0 ? null : $values[$i]);
        $x = DataTable::fromColumns(['a' => $missing($a, 9), 'b' => self::b(), 'g' => $missing($g, 11)]);
        $model = self::fit('bcf', $x);
        self::assertStringContainsString("\nmissing values imputed: 9 of a, 8 of g\n", $model->summary());
        $whole = DataTable::fromColumns(['a' => [0.1, 0.9], 'b' => [0.2, 0.3], 'g' => ['low', 'top']]);
        $some = DataTable::fromColumns(['a' => [null, 0.9], 'b' => [0.2, 0.3], 'g' => ['low', null]]);
        $one = DataTable::builder()->numbers('a', [0.9])->numbers('b', [0.3])->factor('g', [null])->build();
        foreach ([$whole, $some, $one] as $data) {
            self::assertCount($data->rows, array_filter(self::predicted('bcf', $model, $data), is_finite(...)));
        }
        self::assertSame(self::predicted('bcf', $model, $some)[1], self::predicted('bcf', $model, $one)[0]);
        StudiesTest::refused('"b" has missing values here and had none', static fn () => $model->bcfEffects(DataTable::fromColumns(['a' => [0.1], 'b' => [null], 'g' => ['low']])));
        self::assertNotEmpty($model->checkCausalAssumptions($x, plot: false, seed: 1)->balance);
        $loaded = Bart::fromBytes($model->toBytes());
        self::assertSame(self::predicted('bcf', $model, $whole), self::predicted('bcf', $loaded, $whole));
        StudiesTest::refused('no models to impute them', static fn () => $loaded->bcfEffects($some));
        StudiesTest::refused('missing', static fn () => self::fit('bcf', $x, impute: false));
        $plain = DataTable::fromColumns(['a' => $a, 'b' => self::b(), 'g' => $g]);
        self::assertSame(self::fit('bcf', $plain)->toBytes(), self::fit('bcf', $plain, impute: false)->toBytes());
    }
}
