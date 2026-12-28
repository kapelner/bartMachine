package io.github.kapelner.bartmachine;

import java.lang.foreign.MemorySegment;

/** The kinds of model that a file of a model can hold, named as in R. */
public enum ModelKind {
    /** {@link BartModel} for a numeric response */
    REGRESSION(1),
    /** {@link BartModel} for two classes */
    CLASSIFICATION(2),
    /** {@link WrapperModel}: causal effects of a binary treatment (R's {@code bart_machine_causal()}) */
    CAUSAL(10),
    /** {@link WrapperModel}: survival (R's {@code bart_machine_survival()}) */
    SURVIVAL(11),
    /** {@link WrapperModel}: competing risks (R's {@code bart_machine_competing_risks()}) */
    COMPETING_RISKS(12),
    /** {@link WrapperModel}: recurrent events (R's {@code bart_machine_recurrent()}) */
    RECURRENT(13),
    /** {@link WrapperModel}: a hurdle model of a response with many zeros (R's {@code bart_machine_hurdle()}) */
    HURDLE(14),
    /** {@link WrapperModel}: Poisson or negative binomial regression of counts (R's {@code bart_machine_count()}) */
    COUNT(15),
    /** {@link MulticlassModel}: K - 1 sequential binary probit models */
    MULTICLASS_SEQUENTIAL(20),
    /** {@link MulticlassModel}: the multinomial probit with independent utilities (R's default) */
    MULTICLASS_PROBIT_INDEPENDENT(21),
    /** {@link MulticlassModel}: the multinomial probit with correlated utilities */
    MULTICLASS_PROBIT(22),
    /** {@link MulticlassModel}: multinomial logistic regression (Murray 2021) */
    MULTICLASS_LOGIT(23),
    /** {@link ExtendedModel} with covariates that enter linearly */
    LINEAR_PART(30),
    /** {@link ExtendedModel} with random intercepts of groups */
    RANDOM_INTERCEPTS(31),
    /** {@link ExtendedModel} of an ordinal response */
    ORDINAL(32),
    /** {@link ExtendedModel} whose noise depends on the predictors */
    HETEROSKEDASTIC(33),
    /** {@link BcfModel}: a Bayesian causal forest (R's {@code bart_machine_bcf()}) */
    BCF(34),
    /** {@link ExtendedModel} of censored responses */
    CENSORED(35),
    /** {@link ExtendedModel} of the logarithm of the response ({@link BartOptions.ResponseTransform#LOG}), with any of the parts but censoring, or none */
    LOG_RESPONSE(36),
    /** {@link ExtendedModel} of a quantile of the response ({@link BartOptions#quantile()}), with a linear part, random intercepts, both or none */
    QUANTILE(37),
    /** {@link ExtendedModel} with nonparametric errors ({@link BartOptions.Builder#nonparametricErrors}), with covariates that enter linearly or without */
    NONPARAMETRIC_ERRORS(38);

    private final int code;

    ModelKind(int code) {
        this.code = code;
    }

    /**
     * The engine's code of the kind, as in the file.
     *
     * @return such as 10 for causal effects
     */
    public int code() {
        return code;
    }

    /**
     * The engine's name of the kind, which is R's.
     *
     * @return such as {@code competing_risks}
     */
    public String label() {
        return label(code);
    }

    static String label(int code) {
        return Native.get(() -> Native.string((MemorySegment) Native.KIND_NAME.invokeExact(code)));
    }

    static ModelKind of(int code) {
        for (ModelKind kind : values()) {
            if (kind.code == code) {
                return kind;
            }
        }
        throw new IllegalArgumentException("the model is of kind " + code + " (" + label(code) + "), which this version of the package does not know");
    }
}
