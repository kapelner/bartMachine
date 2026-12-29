package io.github.kapelner.bartmachine;

/**
 * The result of {@link Bart#bartMachineClassesCV}, R's {@code bartMachineCV()}: the model of all rows with the best setting, and what the cross-validation found.
 *
 * @param <M> the kind of model
 * @param model the model, one like any other
 * @param cvStats the settings tried, the chosen one first and the others in the order of their errors (R's {@code cv_stats}), an array per column:
 *     {@code k}, {@code nu}, {@code q}, {@code num_trees}, {@code oos_error}, {@code percent_diff} (from the lowest error), {@code alpha},
 *     {@code num_cuts} (NaN: the values of the data) and {@code share} (of the length of the chains that the error is from; only settings with 1 are
 *     chosen), and with two values of {@code sampleKCvs} or {@code sparseCvs} also {@code sample_k} or {@code sparse} (1 or 0). Of a {@link MulticlassModel}: {@code k}, {@code num_trees}, {@code alpha}, {@code brier_score}, {@code log_loss},
 *     {@code misclassification_error}, {@code oos_error}, {@code percent_diff}
 * @param folds the fold of every row, from 0
 * @param cvTrials what a search tried, in its order (R's {@code cv_trials}): {@code k}, {@code nu}, {@code q}, {@code alpha}, {@code num_trees},
 *     {@code share}, {@code oos_error}, {@code round} (the first is 1) and {@code num_cuts}; null for a grid
 */
public record CvFit<M extends SavedModel>(M model, Results cvStats, int[] folds, Results cvTrials) implements AutoCloseable {
    private static final String TRIAL = "trial_";

    static <M extends SavedModel> CvFit<M> of(M model, Results all) {
        Results trials = all.renamed(name -> name.startsWith(TRIAL) ? name.substring(TRIAL.length()) : null);
        return new CvFit<>(model, all.renamed(name -> name.startsWith(TRIAL) || name.equals("folds") ? null : name),
                all.shifted(-1, "folds").integers("folds"), trials.names().isEmpty() ? null : trials);
    }

    /** Closes the model. */
    @Override
    public void close() {
        model.close();
    }
}
