<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The list that R's summary() returns, whose text summary() of the model gives. */
final class SummaryValues
{
    /**
     * @param string $version the version of the engine
     * @param string $predType regression, classification, ordinal or multiclass
     * @param ?string $rhatOf what rhat is of: f(x), the largest split R-hat at 50 training rows (NAN for a loaded model); null for ordinal and multiclass models, which have none
     * @param list<string> $classes multiclass: the classes; else empty
     * @param ?string $multiclassMethod multiclass: the method by R's name; else null
     * @param Results $values the numbers by R's names: n, p, num_trees, num_burn_in, num_samples, num_chains, thin, time_to_build (seconds),
     *     use_missing_data, rhat, sampling_error (that of the mean prediction, as a share of the variance of the response;
     *     NAN with one chain, a censored response or a loaded model), k (if it was sampled: mean and 95% interval); regression: sig_sq_est, sigsq_mean
     *     (of a heteroskedastic model NAN, and then noise_sd_min, noise_sd_median, noise_sd_max: the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows),
     *     L1_err, L2_err, rmse, PseudoRsq, normality_p_val, zero_mean_p_val (of a quantile instead of these from L1_err on quantile, prior_k, check_loss, PseudoR1, share_below); classification: confusion_matrix, misclassification_error; with newData and newY the held-out errors. NAN is R's NA. What the model does not know, as a
     *     loaded one its fit to the training data, is not there.
     */
    public function __construct(
        public readonly string $version,
        public readonly string $predType,
        public readonly ?string $rhatOf,
        public readonly array $classes,
        public readonly ?string $multiclassMethod,
        public readonly Results $values,
    ) {
    }

    /** @internal */
    public static function of(string $predType, Results $values): self
    {
        return new self(Bart::engineVersion(), $predType, in_array($predType, ['regression', 'classification'], true) ? 'f(x)' : null, [], null, $values);
    }

    /** @internal R's glance() is made of these */
    public function glance(): Glance
    {
        $number = function (string $name): ?float {
            $value = isset($this->values[$name]) ? $this->values->scalar($name) : NAN;
            return is_nan($value) ? null : $value;
        };
        $n = $number('n');
        $sigsq = $this->predType === 'regression' && !isset($this->values['quantile']) ? $number('sigsq_mean') : null;
        return new Glance($this->predType, $n === null ? null : (int) $n, (int) $number('p'), (int) $number('num_trees'), (int) $number('num_samples'),
            (int) $number('num_chains'), $number('rhat'), $sigsq === null ? null : sqrt($sigsq), $number('rmse'), $number('PseudoRsq'),
            $number('quantile'), $number('check_loss'), $number('PseudoR1'),
            $number('noise_sd_min'), $number('noise_sd_median'), $number('noise_sd_max'), $number('misclassification_error'));
    }
}
