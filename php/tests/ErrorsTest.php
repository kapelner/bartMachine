<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\Options;
use PHPUnit\Framework\TestCase;

/** The errors of predictions come from the engine, as R's summary() and k_fold_cv() compute them. */
final class ErrorsTest extends TestCase
{
    public function testRegressionErrors(): void
    {
        $e = Bart::regressionErrors([1, 2, 3, 6], [1.5, 2, 2, 6]);
        self::assertSame(1.5, $e->l1);
        self::assertSame(1.25, $e->l2);
        self::assertSame(sqrt(1.25 / 4), $e->rmse);
        self::assertSame(1 - 1.25 / 14, $e->pseudoRsq);
        $this->expectException(\InvalidArgumentException::class);
        Bart::regressionErrors([1, 2], [1]);
    }

    public function testClassificationErrors(): void
    {
        $y = [1, 1, 0, 0, 1];
        $p = [0.9, 0.4, 0.2, 0.7, 0.6];
        $e = Bart::classificationErrors($y, $p, 0.5);
        self::assertSame([[2, 1], [1, 1]], $e->counts);
        self::assertSame(2 / 5, $e->misclassified);
        self::assertEqualsWithDelta((0.01 + 0.36 + 0.04 + 0.49 + 0.16) / 5, $e->brier, 1e-15);
        self::assertSame(1, Bart::classificationErrors($y, $p, 0.65)->counts[0][0]);
    }

    public function testCrossValidationErrorsAreTheEngines(): void
    {
        $r = new Reference('regression');
        $options = new Options(numTrees: 10, numBurnIn: 50, numSamples: 100, numChains: 1, seed: 1);
        $cv = Bart::crossValidate($r->data, $r->response, $options, ['numTrees' => [10, 20]], 3, 1);
        foreach ([0, 1] as $g) {
            self::assertSame(Bart::regressionErrors($r->response->values, $cv->predictions->column($g))->rmse, $cv->errors[$g]);
        }
        $c = new Reference('classification');
        $ccv = Bart::crossValidate($c->data, $c->response, $c->options->with(numChains: 1), ['numTrees' => [10]], 3, 1);
        $e = Bart::classificationErrors($c->response->values, $ccv->predictions->column(0));
        self::assertSame([$e->brier, $e->logLoss], [$ccv->oosError[0], $ccv->logLoss[0]]);
    }
}
