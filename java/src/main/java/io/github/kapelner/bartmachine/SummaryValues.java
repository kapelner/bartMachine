package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The list that R's {@code summary()} returns, whose text {@code summary()} of the model gives.
 *
 * @param version the version of the engine
 * @param predType {@code regression}, {@code classification}, {@code ordinal} or {@code multiclass}
 * @param rhatOf what {@code rhat} is of: {@code f(x)}, the largest split R-hat at 50 training rows (NaN for a loaded model); null for ordinal and multiclass models, which have none
 * @param classes multiclass: the classes; else empty
 * @param multiclassMethod multiclass: the method by R's name; else null
 * @param values the numbers by R's names: {@code n}, {@code p}, {@code num_trees}, {@code num_burn_in}, {@code num_samples}, {@code num_chains},
 *     {@code thin}, {@code time_to_build} (seconds), {@code use_missing_data}, {@code rhat}, {@code sampling_error} (that of the mean prediction, as a share of the variance of the response;
 *     NaN with one chain, a censored response or a loaded model), {@code k} (if it was sampled: mean and 95% interval);
 *     regression: {@code sig_sq_est}, {@code sigsq_mean}
 *     (of a heteroskedastic model NaN, and then {@code noise_sd_min}, {@code noise_sd_median}, {@code noise_sd_max}:
 *     the smallest, median and largest posterior mean of s(x), the standard deviation of the noise, over the training rows),
 *     {@code L1_err}, {@code L2_err}, {@code rmse}, {@code PseudoRsq}, {@code normality_p_val},
 *     {@code zero_mean_p_val} (of a quantile instead of these from {@code L1_err} on {@code quantile}, {@code prior_k}, {@code check_loss}, {@code PseudoR1},
 *     {@code share_below}); classification: {@code confusion_matrix}, {@code misclassification_error}; with {@link HeldOutData} the held-out errors.
 *     NaN is R's NA. What the model does not know,
 *     as a loaded one its fit to the training data, is not there ({@link Results#has}).
 */
public record SummaryValues(String version, String predType, String rhatOf, List<String> classes, String multiclassMethod, Results values) {
    static SummaryValues of(String predType, Results values) {
        String rhatOf = predType.equals("regression") || predType.equals("classification") ? "f(x)" : null;
        return new SummaryValues(Bart.engineVersion(), predType, rhatOf, List.of(), null, values);
    }

    /** These numbers and the held-out errors, which are the last. */
    SummaryValues with(Results errors) {
        return new SummaryValues(version, predType, rhatOf, classes, multiclassMethod, values.with(errors));
    }

    /** One number, or NaN if it is not there. */
    private double number(String name) {
        return values.has(name) ? values.scalar(name) : Double.NaN;
    }

    Glance glance() {
        return new Glance(predType, number("n"), (int) number("p"), (int) number("num_trees"), (int) number("num_samples"), (int) number("num_chains"),
                number("rhat"), Math.sqrt(predType.equals("regression") && !values.has("quantile") ? number("sigsq_mean") : Double.NaN), number("rmse"), number("PseudoRsq"),
                number("quantile"), number("check_loss"), number("PseudoR1"), number("noise_sd_min"), number("noise_sd_median"), number("noise_sd_max"),
                number("misclassification_error"));
    }
}
