<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * What an ExtendedModel has besides its trees, R's arguments linear_covariates, random_intercepts, censored, y_upper, heteroskedastic and ordinal_link of
 * bartMachine(): `new ExtendedOptions(linearCovariates: ['age'], randomIntercepts: 'clinic')`. The parts can be combined, but censoring and heteroskedastic
 * noise need a regression, and the cloglog link takes neither a linear part nor random intercepts. The engine checks them.
 */
final class ExtendedOptions
{
    private const LINKS = ['probit', 'cloglog'];

    /** The number of trees of the forest of the variance */
    public readonly int $numVarianceTrees;
    /** The prior standard deviation of log s^2(x), s(x) the standard deviation of the noise */
    public readonly float $variancePriorSd;
    /** "probit" or "cloglog": the link of an ordinal model */
    public readonly string $ordinalLink;
    /** The probability above which the confusion matrix of ExtendedModel::summary() predicts the positive class. Classification only. */
    public readonly float $probRuleClass;

    /**
     * @param list<string> $linearCovariates names of columns of numbers that enter linearly; the trees do not split on them
     * @param ?string $randomIntercepts the name of a factor whose levels are groups with random intercepts; the trees do not split on it
     * @param ?list<bool> $censored a flag per row: whether the response is right censored, only known to be at least the value given. Regression only
     * @param ?list<int|float> $yUpper the upper ends of responses known to lie in an interval, whose lower ends are the response: equal to it where it was
     *     observed exactly, INF where it is right censored. Regression only
     * @param bool $heteroskedastic whether the standard deviation of the noise depends on the predictors, by a forest of its own. Regression only
     * @param ?float $variancePriorSd how much that standard deviation, s(x), may vary a priori: the prior standard deviation of log s^2(x), from 0.01 to 10; null: 1.5.
     *     With a probability of about 95% s(x) is a priori within a factor of exp($variancePriorSd) of the prior estimate of sigma: 4.5 for 1.5, 2.1 for 0.75.
     *     Only for heteroskedastic models, or with CvOptions::$heteroskedasticCvs
     */
    public function __construct(
        public readonly array $linearCovariates = [],
        public readonly ?string $randomIntercepts = null,
        public readonly ?array $censored = null,
        public readonly ?array $yUpper = null,
        public readonly bool $heteroskedastic = false,
        ?int $numVarianceTrees = null,
        ?string $ordinalLink = null,
        ?float $probRuleClass = null,
        ?float $variancePriorSd = null,
    ) {
        if ($censored !== null && $yUpper !== null) {
            throw new \InvalidArgumentException('give censored or yUpper, not both');
        }
        $d = self::defaults();
        $this->numVarianceTrees = $numVarianceTrees ?? $d->num_variance_trees;
        $this->ordinalLink = $ordinalLink ?? self::LINKS[$d->ordinal_link];
        if (!in_array($this->ordinalLink, self::LINKS, true)) {
            throw new \InvalidArgumentException('ordinalLink must be "probit" or "cloglog"');
        }
        $this->probRuleClass = $probRuleClass ?? $d->prob_rule;
        $this->variancePriorSd = $variancePriorSd ?? $d->variance_prior_sd;
    }

    private static function defaults(): CData
    {
        $ffi = Library::ffi();
        $e = $ffi->new('bart_extended_options');
        $ffi->bart_extended_options_default(FFI::addr($e), FFI::sizeof($e));
        return $e;
    }

    /**
     * The struct for a call.
     *
     * @param ?list<float> $y the response, null if it is not one of a regression
     * @return array{CData, list<mixed>} the bart_extended_options, and the memory it points to, which must be kept as long as it is used
     * @internal
     */
    public function forCall(?array $y, int $rows): array
    {
        $ffi = Library::ffi();
        $e = self::defaults();
        $keep = [];
        if ($this->linearCovariates !== []) {
            $names = array_map(static fn (mixed $n): string => Native::text($n, 'a linear covariate'), array_values($this->linearCovariates));
            $keep[] = $texts = DataTable::texts($names);
            $e->linear_covariates = $ffi->cast('const char* const*', FFI::addr($texts[0]));
            $e->num_linear_covariates = count($names);
        }
        if ($this->randomIntercepts !== null) {
            $keep[] = $text = DataTable::texts([Native::text($this->randomIntercepts, 'randomIntercepts')]);
            $e->random_intercepts = $ffi->cast('const char*', FFI::addr($text[1][0])); // PHP would read an element of $text[0] as a string
        }
        $upper = $this->yUpper;
        if ($this->censored !== null) {
            if ($y === null) {
                throw new \InvalidArgumentException('censoring needs a regression');
            }
            if (count($this->censored) !== $rows) {
                throw new \InvalidArgumentException('censored has ' . count($this->censored) . " values, the data $rows rows");
            }
            $upper = array_map(static fn (float $v, bool $c): float => $c ? INF : $v, $y, array_values($this->censored));
        }
        if ($upper !== null) {
            if (count($upper) !== $rows) {
                throw new \InvalidArgumentException('yUpper has ' . count($upper) . " values, the data $rows rows");
            }
            $keep[] = $ends = Native::doubles(array_values($upper));
            $e->y_upper = $ffi->cast('const double*', FFI::addr($ends));
        }
        $e->heteroskedastic = (int) $this->heteroskedastic;
        $e->num_variance_trees = $this->numVarianceTrees;
        $e->ordinal_link = array_search($this->ordinalLink, self::LINKS, true);
        $e->prob_rule = $this->probRuleClass;
        $e->variance_prior_sd = $this->variancePriorSd;
        return [$e, $keep];
    }
}
