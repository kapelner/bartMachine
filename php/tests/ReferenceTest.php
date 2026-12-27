<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\ModelKind;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** The same numbers, to the last bit, as every other language has: assertSame() compares floats with ===. */
final class ReferenceTest extends TestCase
{
    private function check(Reference $r, Model $model, int $numThreads): void
    {
        self::assertSame($r->column('predictions.csv', 'mean'), $model->predict($r->data, $numThreads));
        $credible = $model->calcCredibleIntervals($r->data, 0.95, $numThreads);
        self::assertSame($r->column('predictions.csv', 'credible_lower'), $credible->lower);
        self::assertSame($r->column('predictions.csv', 'credible_upper'), $credible->upper);
        self::assertSame($r->column('posterior_row1.csv', 'draw'), $model->bartMachineGetPosterior($r->data, $numThreads)->row(0));
        self::assertSame($r->response->isClassification(), $model->isClassification);
        if (!$model->isClassification) {
            $future = $model->calcPredictionIntervals($r->data, 0.95, 0, $numThreads);
            self::assertSame($r->column('predictions.csv', 'prediction_lower'), $future->lower);
            self::assertSame($r->column('predictions.csv', 'prediction_upper'), $future->upper);
            self::assertSame($r->column('sigsqs.csv', 'sigsq'), $model->getSigsqs());
        }
        $expected = $r->csv('split_counts.csv');
        self::assertSame(array_keys($expected), $model->featureNames);
        $counts = $model->getVarCountsOverChain();
        self::assertCount(100, $counts);
        foreach ($model->featureNames as $j => $feature) {
            self::assertSame(array_map(intval(...), $expected[$feature]), array_column($counts, $j));
        }
    }

    public static function fits(): array
    {
        return [['regression', 1], ['regression', 4], ['classification', 1], ['classification', 4]];
    }

    #[DataProvider('fits')]
    public function testAFitIsTheReference(string $name, int $numThreads): void
    {
        $r = new Reference($name);
        $model = $r->fit($numThreads);
        $this->check($r, $model, $numThreads);
        $expected = file_get_contents("{$r->directory}/model.bart");
        self::assertTrue($expected === $model->toBytes());
        $sums = file_get_contents(dirname($r->directory) . '/SHA256SUMS');
        self::assertStringContainsString(hash('sha256', $model->toBytes()) . "  $name/model.bart", $sums);
        $file = sys_get_temp_dir() . '/modèle-' . bin2hex(random_bytes(6)) . '.bart';
        try {
            $model->bartMachineSave($file);
            self::assertTrue($expected === file_get_contents($file));
            $version1 = file_get_contents("{$r->directory}/model_v1.bart");
            self::assertTrue($version1 === $model->toBytes(1));
            self::assertTrue(file_get_contents("{$r->directory}/" . ($model->isClassification ? 'model_v2.bart' : 'model.bart')) === $model->toBytes(2));
            self::assertTrue($expected === $model->toBytes(0));
            $model->bartMachineSave($file, 1);
            self::assertTrue($version1 === file_get_contents($file));
            try {
                $model->toBytes($model->isClassification ? 4 : 3);
                self::fail('a version that this model does not have');
            } catch (\InvalidArgumentException) {
            }
        } finally {
            @unlink($file);
        }
    }

    public static function names(): array
    {
        return [['regression'], ['classification']];
    }

    public static function masked(string $text): string
    {
        return (string) preg_replace('/built in [0-9.]+ (secs|mins)/', 'built in TIME', $text);
    }

    private static function checkSummary(Reference $r, string $file, string $actual): void
    {
        self::assertSame(self::masked((string) file_get_contents("{$r->directory}/$file")), self::masked($actual), $file);
    }

    #[DataProvider('names')]
    public function testTheSummaryIsRs(string $name): void
    {
        $r = new Reference($name);
        $labels = ['0', '1'];
        $model = $r->fit(1);
        self::assertSame($r->data->rows, $model->numRows());
        self::checkSummary($r, 'summary_fit.txt', $model->summary($labels));
        self::checkSummary($r, 'summary_fit.txt', $model->summary());
        if ($model->isClassification) {
            self::checkSummary($r, 'summary_fit_prob_rule_0.7.txt', $model->summary($labels, 0.7));
        }
        self::assertStringStartsWith('BartModel[', (string) $model);
        $model = Bart::bartMachineLoad("{$r->directory}/model.bart");
        self::assertSame(0, $model->numRows());
        self::checkSummary($r, 'summary_loaded.txt', $model->summary($labels));
        self::checkSummary($r, 'summary_loaded.txt', $model->summary());
    }

    #[DataProvider('names')]
    public function testTheFileOfTheReferenceGivesTheSame(string $name): void
    {
        $r = new Reference($name);
        $model = Bart::bartMachineLoad("{$r->directory}/model.bart");
        $this->check($r, $model, 1);
        $this->check($r, $model, 4);
        self::assertSame(['x1', 'x2', 'group'], array_map(static fn ($c) => $c->name, $model->trainingColumns));
        self::assertSame(['blue', 'green', 'red'], $model->trainingColumns[2]->levels);
        self::assertFalse($model->trainingColumns[0]->isFactor());
        self::assertTrue($model->trainingColumns[2]->isFactor());
    }

    #[DataProvider('names')]
    public function testTheFileOfVersion1GivesTheSame(string $name): void
    {
        $r = new Reference($name);
        $file = "{$r->directory}/model_v1.bart";
        self::assertSame($name, Bart::kindOf(file_get_contents($file))->label());
        $model = Bart::bartMachineLoad($file);
        self::assertInstanceOf(Model::class, $model);
        self::assertSame($name === 'regression' ? ModelKind::Regression : ModelKind::Classification, $model->kind());
        $this->check($r, $model, 1);
        $this->check($r, $model, 4);
        if ($model->isClassification) { // without names, as model_v2.bart; with those the user gives it is model.bart
            self::assertNull($model->classLabels);
            $without = file_get_contents("{$r->directory}/model_v2.bart");
            self::assertTrue($without === $model->toBytes());
            $model = Model::fromBytes($without, ['0', '1']);
            $this->check($r, $model, 1);
        }
        self::assertTrue(file_get_contents("{$r->directory}/model.bart") === $model->toBytes());
    }
}
