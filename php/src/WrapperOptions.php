<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The settings of a WrapperModel besides those of its fits (Options): `new WrapperOptions(numTimePoints: 10)`. What is not given (null) has the
 * engine's default, which the properties then show. The engine checks them when a model is built. Each setting is for some kinds only and is
 * ignored by the others.
 */
final class WrapperOptions
{
    /** How the propensity score of a causal model is used: none, estimated (the default) or given */
    public const PROPENSITY_NONE = 0;
    public const PROPENSITY_ESTIMATED = 1;
    public const PROPENSITY_GIVEN = 2;

    /** The probability of the intervals computed when the model is built (R's conf_level); predictions take their own */
    public readonly float $confLevel;
    /** @var ?list<float> prior weights of the columns that the model adds to the covariates, with Options::$covPriorVec for those of the data: causal
     * "treatment" and, with a propensity score, "propensity_score"; survival and competing risks "time"; recurrent events "time", "num_previous",
     * "time_since"; hurdle none. Interaction groups may name these columns too. */
    public readonly ?array $addedWeights;
    /** Causal effects: whether the response is 0/1 and the effects are differences of probabilities */
    public readonly bool $binary;
    /** Causal effects: one of the PROPENSITY_ constants; giving $propensityScores makes it PROPENSITY_GIVEN */
    public readonly int $propensity;
    /** @var ?list<float> causal effects: the propensity score of every row */
    public readonly ?array $propensityScores;
    /** Causal effects: the rule that flags units without overlap, "sd" or "chisq" (R's overlap_rule) */
    public readonly string $overlapRule;
    /** Causal effects: the cutoff of the rule; null for that of the rule */
    public readonly ?float $overlapCut;
    /** Causal effects: whether the flagged units are left out of the average effects */
    public readonly bool $excludeFlagged;
    /** Causal effects: for display, the level of a binary response that is coded 1 */
    public readonly ?string $eventLevel;
    /** Survival, competing risks and recurrent events: the number of points of the grid of times; 0 for every distinct time */
    public readonly int $numTimePoints;
    /** Hurdle: whether the positive part is modelled on the log scale */
    public readonly bool $logTransform;
    /** Counts: their distribution, "poisson" or, for counts that vary more (the variance is mean + mean^2 / kappa), "negative_binomial" */
    public readonly string $family;
    /** @var ?list<float> counts: a positive number per row, the time or the population that its count is of, which multiplies its mean; null: 1 each */
    public readonly ?array $exposure;
    /** Counts: the prior standard deviation of the logarithm of the rate; null: from the counts and k */
    public readonly ?float $priorSd;
    /** @var array{float, float} negative binomial counts: a and b, kappa / (1 + kappa) ~ Beta(a, b) */
    public readonly array $dispersionPrior;
    /** Causal effects: the sparse prior for the covariates, in both models, but not for the treatment and the propensity score, which have the fixed share 1 / (number of covariates + 2) of the splits each.
     * For observational studies with a numeric response and many covariates of which few are expected to matter; it cannot be combined with sparse: false or $addedWeights. */
    public readonly bool $sparseCovariatesOnly;

    /**
     * @param ?list<float> $addedWeights
     * @param ?list<float> $propensityScores
     * @param ?list<float> $exposure
     * @param ?array{float, float} $dispersionPrior
     */
    public function __construct(
        ?float $confLevel = null,
        ?array $addedWeights = null,
        ?bool $binary = null,
        ?int $propensity = null,
        ?array $propensityScores = null,
        ?string $overlapRule = null,
        ?float $overlapCut = null,
        ?bool $excludeFlagged = null,
        ?string $eventLevel = null,
        ?int $numTimePoints = null,
        ?bool $logTransform = null,
        ?string $family = null,
        ?array $exposure = null,
        ?float $priorSd = null,
        ?array $dispersionPrior = null,
        ?bool $sparseCovariatesOnly = null,
    ) {
        $d = self::defaults();
        $this->confLevel = $confLevel ?? $d->conf_level;
        $this->addedWeights = $addedWeights === null ? null : array_values($addedWeights);
        $this->binary = $binary ?? $d->binary !== 0;
        $this->propensity = $propensity ?? ($propensityScores !== null ? self::PROPENSITY_GIVEN : $d->propensity);
        $this->propensityScores = $propensityScores === null ? null : array_values($propensityScores);
        if ($overlapRule !== null && $overlapRule !== 'sd' && $overlapRule !== 'chisq') {
            throw new \InvalidArgumentException('overlapRule must be "sd" or "chisq"');
        }
        $this->overlapRule = $overlapRule ?? ($d->overlap_chisq !== 0 ? 'chisq' : 'sd');
        $this->overlapCut = $overlapCut ?? (is_nan($d->overlap_cut) ? null : $d->overlap_cut);
        $this->excludeFlagged = $excludeFlagged ?? $d->exclude_flagged !== 0;
        $this->eventLevel = $eventLevel === null ? null : Native::text($eventLevel, 'eventLevel');
        $this->numTimePoints = $numTimePoints ?? $d->num_time_points;
        $this->logTransform = $logTransform ?? $d->log_transform !== 0;
        if ($family !== null && $family !== 'poisson' && $family !== 'negative_binomial') {
            throw new \InvalidArgumentException('family must be "poisson" or "negative_binomial"');
        }
        $this->family = $family ?? ($d->negative_binomial !== 0 ? 'negative_binomial' : 'poisson');
        $this->exposure = $exposure === null ? null : array_values($exposure);
        $this->priorSd = $priorSd ?? (is_nan($d->prior_sd) ? null : $d->prior_sd);
        if ($dispersionPrior !== null && count($dispersionPrior) !== 2) {
            throw new \InvalidArgumentException('dispersionPrior must be two positive numbers');
        }
        $this->dispersionPrior = $dispersionPrior === null ? [$d->dispersion_prior[0], $d->dispersion_prior[1]] : array_map(floatval(...), array_values($dispersionPrior));
        $this->sparseCovariatesOnly = $sparseCovariatesOnly ?? $d->sparse_covariates_only !== 0;
    }

    /**
     * A copy with some settings changed: `$options->with(numTimePoints: 20)`.
     *
     * @param mixed ...$changes by the names of the constructor's arguments; null keeps the value
     */
    public function with(mixed ...$changes): self
    {
        $all = get_object_vars($this);
        foreach ($changes as $name => $value) {
            if (!is_string($name) || !array_key_exists($name, $all)) {
                throw new \InvalidArgumentException("there is no option \"$name\"");
            }
            $all[$name] = $value ?? $all[$name];
        }
        return new self(...$all);
    }

    private static function defaults(): CData
    {
        $ffi = Library::ffi();
        $w = $ffi->new('bart_wrapper_options');
        $ffi->bart_wrapper_options_default(FFI::addr($w), FFI::sizeof($w));
        return $w;
    }

    /**
     * The struct for a call.
     *
     * @return array{CData, list<CData>} the bart_wrapper_options, and the memory it points to, which must be kept as long as it is used
     * @internal
     */
    public function forCall(): array
    {
        $ffi = Library::ffi();
        $w = self::defaults();
        $keep = [];
        $w->conf_level = $this->confLevel;
        if ($this->addedWeights !== null) {
            $keep[] = $weights = Native::doubles($this->addedWeights);
            $w->added_weights = $ffi->cast('const double*', FFI::addr($weights));
            $w->num_added_weights = count($this->addedWeights);
        }
        $w->binary = (int) $this->binary;
        $w->propensity = $this->propensity;
        if ($this->propensityScores !== null) {
            $keep[] = $scores = Native::doubles($this->propensityScores);
            $w->propensity_scores = $ffi->cast('const double*', FFI::addr($scores));
        }
        $w->overlap_chisq = $this->overlapRule === 'chisq' ? 1 : 0;
        $w->overlap_cut = $this->overlapCut ?? NAN;
        $w->exclude_flagged = (int) $this->excludeFlagged;
        if ($this->eventLevel !== null) {
            $keep[] = $text = $ffi->new('char[' . (strlen($this->eventLevel) + 1) . ']');
            FFI::memcpy($text, $this->eventLevel . "\0", strlen($this->eventLevel) + 1);
            $w->event_level = $ffi->cast('const char*', FFI::addr($text));
        }
        $w->num_time_points = $this->numTimePoints;
        $w->log_transform = (int) $this->logTransform;
        $w->negative_binomial = (int) ($this->family === 'negative_binomial');
        if ($this->exposure !== null) {
            $keep[] = $exposure = Native::doubles($this->exposure);
            $w->exposure = $ffi->cast('const double*', FFI::addr($exposure));
        }
        $w->prior_sd = $this->priorSd ?? NAN;
        [$w->dispersion_prior[0], $w->dispersion_prior[1]] = $this->dispersionPrior;
        $w->sparse_covariates_only = (int) $this->sparseCovariatesOnly;
        return [$w, $keep];
    }
}
