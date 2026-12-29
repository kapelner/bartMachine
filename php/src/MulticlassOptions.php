<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

use FFI;
use FFI\CData;

/**
 * The settings of a MulticlassModel besides those of its fits (Options): `new MulticlassOptions(multiclassMethod: 'sequential')`. What is not given (null)
 * has the engine's default, which the properties then show. The engine checks them when a model is built.
 */
final class MulticlassOptions
{
    private const METHODS = ['sequential', 'probit_independent', 'probit', 'logit'];

    /** "probit_independent" (the multinomial probit with independent utilities, R's default), "sequential" (K - 1 binary probit models),
     * "probit" (correlated utilities) or "logit" (multinomial logistic regression, Murray 2021, without sampleK: true, numWarmStart and dispersedStarts) */
    public readonly string $multiclassMethod;
    /** @var ?list<string> sequential: the classes in the order of the binary models (all of them, or all but the last); null: sorted */
    public readonly ?array $classOrder;
    /** Probit: the class whose utility is 0; null: the last */
    public readonly ?string $referenceClass;
    /** Probit: the prior variance of the covariance's parameters */
    public readonly float $gammaVariance;
    /** Probit: the degrees of freedom of the prior of the covariance; null for the engine's */
    public readonly ?float $phiDf;
    /** Probit: the scale of the prior of the covariance; null for the engine's */
    public readonly ?float $phiScale;
    /** Probit: the normal vectors of the simulated probabilities of predictions */
    public readonly int $numMc;

    /** @param ?list<string> $classOrder */
    public function __construct(
        ?string $multiclassMethod = null,
        ?array $classOrder = null,
        ?string $referenceClass = null,
        ?float $gammaVariance = null,
        ?float $phiDf = null,
        ?float $phiScale = null,
        ?int $numMc = null,
    ) {
        $d = self::defaults();
        if ($multiclassMethod !== null && !in_array($multiclassMethod, self::METHODS, true)) {
            throw new \InvalidArgumentException('multiclassMethod must be "sequential", "probit_independent", "probit" or "logit"');
        }
        $this->multiclassMethod = $multiclassMethod ?? self::METHODS[$d->method];
        $this->classOrder = $classOrder === null ? null : array_values(array_map(strval(...), $classOrder));
        $this->referenceClass = $referenceClass;
        $this->gammaVariance = $gammaVariance ?? $d->gamma_variance;
        $this->phiDf = $phiDf ?? (is_nan($d->phi_df) ? null : $d->phi_df);
        $this->phiScale = $phiScale ?? (is_nan($d->phi_scale) ? null : $d->phi_scale);
        $this->numMc = $numMc ?? $d->num_mc;
    }

    private static function defaults(): CData
    {
        $ffi = Library::ffi();
        $m = $ffi->new('bart_multiclass_options');
        $ffi->bart_multiclass_options_default(FFI::addr($m), FFI::sizeof($m));
        return $m;
    }

    /**
     * The struct for a call with these classes.
     *
     * @param list<string> $classes the labels, in the order of their codes
     * @return array{CData, list<CData>} the bart_multiclass_options, and the memory it points to
     * @internal
     */
    public function forCall(array $classes): array
    {
        $ffi = Library::ffi();
        $m = self::defaults();
        $keep = [];
        $code = static function (string $label) use ($classes): int {
            $at = array_search($label, $classes, true);
            return $at === false ? throw new \InvalidArgumentException("\"$label\" is not a class of the response") : $at;
        };
        $m->method = array_search($this->multiclassMethod, self::METHODS, true);
        if ($this->classOrder !== null) {
            $keep[] = $order = Native::ints(array_map($code, $this->classOrder));
            $m->class_order = $ffi->cast('const int32_t*', FFI::addr($order));
            $m->num_class_order = count($this->classOrder);
        }
        if ($this->referenceClass !== null) {
            $m->reference_class = $code($this->referenceClass);
        }
        $m->gamma_variance = $this->gammaVariance;
        $m->phi_df = $this->phiDf ?? NAN;
        $m->phi_scale = $this->phiScale ?? NAN;
        $m->num_mc = $this->numMc;
        return [$m, $keep];
    }
}
