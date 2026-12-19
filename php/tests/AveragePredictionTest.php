<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ClosedModelException;
use Kapelner\BartMachine\Model;
use Kapelner\BartMachine\Options;
use PHPUnit\Framework\TestCase;

/** The average of the predictions of several models, by the engine as R's predict() of a bartMachineArr. */
final class AveragePredictionTest extends TestCase
{
    public function testAverages(): void
    {
        $r = new Reference('regression');
        $options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 1, seed: 1);
        $m = Model::fit($r->data, $r->response, $options);
        $other = Model::fit($r->data, $r->response, $options->with(seed: 2));
        $classifier = (new Reference('classification'))->fit(1);
        self::assertSame($m->predict($r->data), Bart::averagePrediction([$m, $m], $r->data));
        $average = Bart::averagePrediction([$m, $other], $r->data, 4);
        self::assertSame($average, Bart::averagePrediction([$m, $other], $r->data, 1));
        self::assertNotSame($m->predict($r->data), $average);
        foreach ([[$m, $classifier], []] as $models) {
            try {
                Bart::averagePrediction($models, $r->data);
                self::fail('not refused');
            } catch (\InvalidArgumentException) {
                self::assertTrue(true);
            }
        }
        $other->close();
        $this->expectException(ClosedModelException::class);
        Bart::averagePrediction([$m, $other], $r->data);
    }
}
