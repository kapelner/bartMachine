<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** From what the rough estimate of the error variance is computed, on which its prior is based. */
enum VarianceEstimate: int
{
    /** The residuals of a linear regression */
    case Ols = 0;
    /** The variance of the response */
    case Variance = 1;
}
