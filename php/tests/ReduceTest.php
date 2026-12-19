<?php

declare(strict_types=1);

namespace Kapelner\BartMachine\Tests;

use Kapelner\BartMachine\Bart;
use Kapelner\BartMachine\Matrix;
use Kapelner\BartMachine\Native;
use Kapelner\BartMachine\VariableImportance;
use PHPUnit\Framework\TestCase;

/** The engine's reduction, through which every sum or mean that R also shows goes. */
final class ReduceTest extends TestCase
{
    public function testSumsAndMeans(): void
    {
        // 3 x 3, column by column: the second column is all NaN, the third has one NaN
        $bytes = pack('d*', 1.0, 2.0, 4.0, NAN, NAN, NAN, 0.1, NAN, 0.2);
        $columnMeans = Native::reduce($bytes, 3, 3, false, true, true);
        self::assertSame((1.0 + 2 + 4) / 3, $columnMeans[0]);
        self::assertNan($columnMeans[1]);
        self::assertSame((0.1 + 0.2) / 2, $columnMeans[2]);
        self::assertSame([1 + 0.1, 2.0, 4 + 0.2], Native::reduce($bytes, 3, 3, true, false, true));
        foreach (Native::reduce($bytes, 3, 3, true, false, false) as $v) {
            self::assertNan($v);
        }
        self::assertSame([7.0], Native::reduce(pack('d*', 1.0, 2.0, 4.0), 3, 1, false, false, false));
        self::assertSame(7.0 / 3, Bart::mean([1, 2, 4]));
        $matrix = new Matrix(3, 3, $bytes);
        self::assertSame(array_slice($columnMeans, 2), array_slice($matrix->columnMeans(true), 2));
        self::assertNan($matrix->columnMeans()[2]);
    }

    public function testTheAveragesAreTheReductions(): void
    {
        $values = pack('d*', 0.1, 0.2, 0.3, 0.9, 0.8, 0.7);
        $importance = new VariableImportance(['a', 'b'], new Matrix(3, 2, $values));
        self::assertSame(Native::reduce($values, 3, 2, false, true, false), $importance->mean());
        $draws = new Matrix(2, 3, pack('d*', 0.1, 0.2, 0.3, 0.4, 0.5, 0.6));
        self::assertSame(Native::reduce($draws->bytes(), 2, 3, true, true, false), $draws->rowMeans());
        $sigsqs = [0.1, 0.7, 0.2, 0.3];
        self::assertSame(Native::reduce(pack('d*', ...$sigsqs), 4, 1, false, true, false)[0], Bart::mean($sigsqs));
    }
}
