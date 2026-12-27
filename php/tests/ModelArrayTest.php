<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** The reference fit and two replicates are R's bartMachineArr(fit, R = 3): their average is array_predictions.csv, to the last bit. */
final class ModelArrayTest extends TestCase
{
    public static function cases(): array
    {
        return [['regression', 1], ['regression', 4], ['classification', 1], ['classification', 4]];
    }

    #[DataProvider('cases')]
    public function testTheArrayIsRs(string $name, int $numThreads): void
    {
        $r = new Reference($name);
        $expected = $r->column('array_predictions.csv', 'mean');
        $models = [$r->fit($numThreads), ...Bart::replicates($r->data, $r->response, $r->options, 2, $numThreads)];
        self::assertCount(3, $models);
        self::assertSame($expected, Bart::predictBartMachineArr($models, $r->data, $numThreads));
        $array = Bart::bartMachineArr($r->data, $r->response, $r->options, 3, $numThreads);
        self::assertSame($expected, Bart::predictBartMachineArr($array, $r->data, $numThreads));
        self::assertTrue($models[2]->toBytes() === $array[2]->toBytes());
        $this->expectException(\InvalidArgumentException::class);
        Bart::replicates($r->data, $r->response, $r->options, 0);
    }

    public function testTheSettingsOfReplicatesAreOptional(): void
    {
        $r = new Reference('regression');
        $models = Bart::replicates($r->data, $r->response, numModels: 1);
        self::assertCount(1, $models);
        self::assertSame((new \Kapelner\BartMachine\Options())->numTrees, $models[0]->numTrees);
    }
}
