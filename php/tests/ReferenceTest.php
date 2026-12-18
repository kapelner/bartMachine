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
        $credible = $model->credibleIntervals($r->data, 0.95, $numThreads);
        self::assertSame($r->column('predictions.csv', 'credible_lower'), $credible->lower);
        self::assertSame($r->column('predictions.csv', 'credible_upper'), $credible->upper);
        self::assertSame($r->column('posterior_row1.csv', 'draw'), $model->posterior($r->data, $numThreads)->row(0));
        self::assertSame($r->response->isClassification(), $model->isClassification);
        if (!$model->isClassification) {
            $future = $model->predictionIntervals($r->data, 0.95, 0, $numThreads);
            self::assertSame($r->column('predictions.csv', 'prediction_lower'), $future->lower);
            self::assertSame($r->column('predictions.csv', 'prediction_upper'), $future->upper);
            self::assertSame($r->column('sigsqs.csv', 'sigsq'), $model->sigsqs());
        }
        $expected = $r->csv('split_counts.csv');
        self::assertSame(array_keys($expected), $model->featureNames);
        $counts = $model->splitCounts();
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
            $model->save($file);
            self::assertTrue($expected === file_get_contents($file));
            $version1 = file_get_contents("{$r->directory}/model_v1.bart");
            self::assertTrue($version1 === $model->toBytes(1));
            self::assertTrue($expected === $model->toBytes(2));
            $model->save($file, 1);
            self::assertTrue($version1 === file_get_contents($file));
            try {
                $model->toBytes(3);
                self::fail('version 3 of a plain model');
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

    #[DataProvider('names')]
    public function testTheFileOfTheReferenceGivesTheSame(string $name): void
    {
        $r = new Reference($name);
        $model = Model::load("{$r->directory}/model.bart");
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
        $model = Bart::load($file);
        self::assertInstanceOf(Model::class, $model);
        self::assertSame($name === 'regression' ? ModelKind::Regression : ModelKind::Classification, $model->kind());
        $this->check($r, $model, 1);
        $this->check($r, $model, 4);
        self::assertTrue(file_get_contents("{$r->directory}/model.bart") === $model->toBytes());
    }
}
