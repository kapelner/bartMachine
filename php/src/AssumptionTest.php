<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** One test of an assumption about the noise, a row of what R's check_assumption_*() functions return. */
final class AssumptionTest
{
    /**
     * @param string $test R's name: breusch_pagan, white, bart (constant variance); ljung_box, durbin_watson, bart_order, groups, bart_groups, morans_i,
     *     bart_coordinates (independence); shapiro_wilk, t_test_mean_zero (normality)
     * @param string $structure what a test of independence is along: order, groups or coordinates; empty for the others
     * @param float $statistic the test's statistic
     * @param float $df its degrees of freedom, NAN if it has none
     * @param float $pValue the p-value: a small one is evidence against the assumption
     * @param int $n the number of rows used
     */
    public function __construct(
        public readonly string $test,
        public readonly string $structure,
        public readonly float $statistic,
        public readonly float $df,
        public readonly float $pValue,
        public readonly int $n,
    ) {
    }
}
