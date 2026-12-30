package io.github.kapelner.bartmachine;

/**
 * The result of {@link Bart#bartMachineClassesCV}, R's {@code bartMachineCV()}: the model of all rows with the best setting, and what the cross-validation found.
 * {@link Bart#bartMachineCV} chooses a heteroskedastic model only if the {@link CvOptions} have some to try: then {@code model} is null and {@code extended} has it.
 *
 * @param <M> the kind of model
 * @param model the model, one like any other; null if {@code extended} has it
 * @param cvStats the settings tried, the chosen one first and the others in the order of their errors (R's {@code cv_stats}), an array per column:
 *     {@code k}, {@code nu}, {@code q}, {@code num_trees}, {@code oos_error}, {@code percent_diff} (from the lowest error; for {@link CvOptions.Loss#LOG_DENSITY} that of the exponentials), {@code alpha},
 *     {@code num_cuts} (NaN: the values of the data) and {@code share} (of the length of the chains that the error is from; only settings with 1 are
 *     chosen), and with two values of {@code sampleKCvs}, {@code sparseCvs} or {@code heteroskedasticCvs} also {@code sample_k}, {@code sparse} or
 *     {@code heteroskedastic} (1 or 0). Of a {@link MulticlassModel}: {@code k}, {@code num_trees}, {@code alpha}, {@code brier_score}, {@code log_loss},
 *     {@code misclassification_error}, {@code oos_error}, {@code percent_diff}
 * @param folds the fold of every row, from 0
 * @param cvTrials what a search tried, in its order (R's {@code cv_trials}): {@code k}, {@code nu}, {@code q}, {@code alpha}, {@code num_trees},
 *     {@code share}, {@code oos_error}, {@code round} (the first is 1) and {@code num_cuts}; null for a grid
 * @param extended the chosen model of {@link Bart#bartMachineCV} if it is heteroskedastic or one of log(y), else null
 */
public record CvFit<M extends SavedModel>(M model, Results cvStats, int[] folds, Results cvTrials, ExtendedModel extended) implements AutoCloseable {
    private static final String TRIAL = "trial_";

    static <M extends SavedModel> CvFit<M> of(M model, Results all) {
        return of(model, null, all);
    }

    static <M extends SavedModel> CvFit<M> of(M model, ExtendedModel extended, Results all) {
        Results trials = all.renamed(name -> name.startsWith(TRIAL) ? name.substring(TRIAL.length()) : null);
        return new CvFit<>(model, all.renamed(name -> name.startsWith(TRIAL) || name.equals("folds") ? null : name),
                all.shifted(-1, "folds").integers("folds"), trials.names().isEmpty() ? null : trials, extended);
    }

    /** The same with the extended model as the model. */
    CvFit<ExtendedModel> ofExtended() {
        return new CvFit<>(extended, cvStats, folds, cvTrials, null);
    }

    /** Closes the model. */
    @Override
    public void close() {
        if (model != null) {
            model.close();
        }
        if (extended != null) {
            extended.close();
        }
    }
}
