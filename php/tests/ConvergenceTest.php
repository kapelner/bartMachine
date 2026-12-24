<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\ConvergenceDiagnostics;
use PHPUnit\Framework\Attributes\DataProvider;
use PHPUnit\Framework\TestCase;

/** R's bart_machine_convergence_diagnostics() and its print() of the reference models (make_convergence_reference.R), number for number. */
final class ConvergenceTest extends TestCase
{
    private static function check(Reference $r, string $name, ConvergenceDiagnostics $d): void
    {
        self::checkValues(NodesTest::numbersOf("{$r->directory}/convergence_{$name}_values.txt"), $name, $d);
        self::assertSame((string) file_get_contents("{$r->directory}/convergence_$name.txt"), $d->text, $name);
        self::assertSame($d->text, (string) $d);
    }

    /** @param array<string, list<float>> $values R's */
    public static function checkValues(array $values, string $name, ConvergenceDiagnostics $d): void
    {
        $names = $d->values->names();
        sort($names);
        $expected = array_keys($values);
        sort($expected);
        self::assertSame($expected, $names, $name);
        foreach (['row', 'rows', 'chains_f'] as $key) { // R's reference numbers these from 1, this package from 0 (NAN stays NAN)
            if (isset($values[$key])) {
                $values[$key] = array_map(static fn (float $v): float => $v - 1, $values[$key]);
            }
        }
        foreach ($values as $key => $numbers) {
            NodesTest::same($values, $key, $d->values->values($key));
        }
    }

    public static function names(): array
    {
        return [['regression'], ['classification']];
    }

    #[DataProvider('names')]
    public function testTheDiagnosticsAreRs(string $kind): void
    {
        $r = new Reference($kind);
        $model = $r->fit(1);
        self::check($r, 'fit', $model->bartMachineConvergenceDiagnostics($r->data, numThreads: 2));
        if ($kind === 'regression') {
            self::check($r, 'rows', $model->bartMachineConvergenceDiagnostics($r->data, rows: [4, 0, 59, 21, 36], rhatThreshold: 1.05, gewekeFrac1: 0.2,
                gewekeFrac2: 0.4, gewekeZThreshold: 1.0, maxRowsShown: 1));
            $three = Bart::bartMachine($r->data, $r->response, $r->options->with(numChains: 3, thin: 2, dispersedStarts: true), 2);
            self::check($r, 'uneven', $three->bartMachineConvergenceDiagnostics($r->data, numRows: 7));
        }
        self::check($r, 'loaded', Bart::bartMachineLoad("{$r->directory}/model.bart")->bartMachineConvergenceDiagnostics());
        $first = $model->bartMachineConvergenceDiagnostics($r->data, rows: [0, 59]);
        $at = array_search(3.0, $first->values->values('quantity'), true);
        self::assertSame(0.0, $first->values->values('row')[$at]); // rows count from 0: the first training row is row 0
        self::assertSame(59.0, $first->values->values('row')[$at + 1]);
        self::assertSame([0.0, 59.0], $first->values->values('rows'));
        self::assertSame(0.0, min($first->values->values('chains_f')));
        foreach ([[60], [-1]] as $rows) {
            try {
                $model->bartMachineConvergenceDiagnostics($r->data, rows: $rows);
                self::fail('row ' . $rows[0] . ' was accepted');
            } catch (\InvalidArgumentException) {
                self::addToAssertionCount(1);
            }
        }
    }
}
