<?php

declare(strict_types=1);

namespace Kapelner\BartMachine;

/** The kinds of model that a model file can hold, with the engine's codes. */
enum ModelKind: int
{
    /** Model, for a numeric response */
    case Regression = 1;
    /** Model, for two classes */
    case Classification = 2;
    /** WrapperModel: causal effects of a binary treatment (R's bart_machine_causal()) */
    case Causal = 10;
    /** WrapperModel: survival (R's bart_machine_survival()) */
    case Survival = 11;
    /** WrapperModel: competing risks (R's bart_machine_competing_risks()) */
    case CompetingRisks = 12;
    /** WrapperModel: recurrent events (R's bart_machine_recurrent()) */
    case Recurrent = 13;
    /** WrapperModel: a hurdle model of a response with many zeros (R's bart_machine_hurdle()) */
    case Hurdle = 14;
    /** WrapperModel: Poisson or negative binomial regression of counts (R's bart_machine_count()) */
    case Count = 15;
    /** MulticlassModel: K - 1 sequential binary probit models */
    case MulticlassSequential = 20;
    /** MulticlassModel: the multinomial probit with independent utilities (R's default) */
    case MulticlassProbitIndependent = 21;
    /** MulticlassModel: the multinomial probit with correlated utilities */
    case MulticlassProbit = 22;
    /** MulticlassModel: multinomial logistic regression (Murray 2021) */
    case MulticlassLogit = 23;
    /** ExtendedModel with covariates that enter linearly */
    case LinearPart = 30;
    /** ExtendedModel with random intercepts of groups */
    case RandomIntercepts = 31;
    /** ExtendedModel of an ordinal response */
    case Ordinal = 32;
    /** ExtendedModel whose noise depends on the predictors */
    case Heteroskedastic = 33;
    /** BcfModel: a Bayesian causal forest (R's bart_machine_bcf()) */
    case Bcf = 34;
    /** ExtendedModel of censored responses */
    case Censored = 35;
    /** ExtendedModel of the logarithm of the response (ResponseTransform::Log), with any of the parts but censoring, or none */
    case LogResponse = 36;
    /** ExtendedModel of a quantile of the response (Options::$quantile), with a linear part, random intercepts, both or none */
    case Quantile = 37;
    /** ExtendedModel with nonparametric errors (Options::$nonparametricErrors), with covariates that enter linearly or without */
    case NonparametricErrors = 38;

    /** The engine's name of the kind, which is R's, such as "competing_risks". */
    public function label(): string
    {
        return self::name($this->value);
    }

    /** @internal */
    public static function name(int $code): string
    {
        return (string) Library::ffi()->bart_kind_name($code);
    }

    /** @internal */
    public static function of(int $code): self
    {
        return self::tryFrom($code)
            ?? throw new \InvalidArgumentException("the model is of kind $code (" . self::name($code) . '), which this version of the package does not know');
    }
}
