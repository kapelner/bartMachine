<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI\CData;

/** What Model::checkAssumptionHomoskedasticity(), Model::checkAssumptionIndependence() and Model::checkAssumptionErrorNormality() find. */
final class AssumptionChecks
{
    /**
     * @param list<AssumptionTest> $tests a test per row of R's data frame, in R's order
     * @param list<float> $residuals the residuals tested, one per training row
     * @param ?list<float> $fitted checkAssumptionHomoskedasticity(): the fitted values of these residuals; else null
     * @param ?Figure $figure R's plot: the normal QQ plot of the residuals of checkAssumptionErrorNormality(), the residuals against the fitted values (or the
     *     response) of checkAssumptionHomoskedasticity(); null with plot: false, and of checkAssumptionIndependence()
     */
    public function __construct(
        public readonly array $tests,
        public readonly array $residuals,
        public readonly ?array $fitted,
        public readonly ?Figure $figure = null,
    ) {
    }

    /** @internal the same with a figure */
    public function with(Figure $figure): self
    {
        return new self($this->tests, $this->residuals, $this->fitted, $figure);
    }

    /** The test of R's name, such as white. */
    public function test(string $name): AssumptionTest
    {
        foreach ($this->tests as $test) {
            if ($test->test === $name) {
                return $test;
            }
        }
        throw new \OutOfBoundsException("the test \"$name\" was not run");
    }

    /** @internal */
    public static function of(Results $r): self
    {
        $ffi = Library::ffi();
        [$statistic, $p, $n] = [$r->values('statistic'), $r->values('p_value'), $r->integers('n')];
        $df = isset($r['df']) ? $r->values('df') : null;
        $tests = [];
        foreach ($r->integers('test') as $i => $code) {
            $tests[] = new AssumptionTest((string) $ffi->bart_assumption_test_name($code), (string) $ffi->bart_assumption_test_structure($code), $statistic[$i],
                $df[$i] ?? NAN, $p[$i], $n[$i]);
        }
        return new self($tests, $r->values('residuals'), isset($r['fitted']) ? $r->values('fitted') : null);
    }

    /**
     * @param list<string> $tests
     * @return ?CData the engine's codes of the tests; null for all
     * @internal
     */
    public static function codes(array $tests): ?CData
    {
        if ($tests === []) {
            return null;
        }
        $names = [];
        while (($name = Library::ffi()->bart_assumption_test_name(count($names))) !== null) {
            $names[] = $name;
        }
        return Native::ints(array_map(static function (string $test) use ($names): int {
            $at = array_search($test, $names, true);
            return $at === false ? throw new \InvalidArgumentException("there is no test \"$test\"; the tests are " . implode(', ', $names)) : $at;
        }, array_values($tests)));
    }
}
