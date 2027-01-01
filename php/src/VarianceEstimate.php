<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** From what the rough estimate of the error variance is computed, on which its prior is based. */
enum VarianceEstimate: int
{
    /** The mean squared residual of a linear regression or, if that leaves fewer than a fifth of the rows as degrees of freedom, the variance of the response */
    case Ols = 0;
    /** The variance of the response */
    case Variance = 1;
    /** The squared residuals of a linear regression divided by its degrees of freedom */
    case OlsDf = 2;
}
