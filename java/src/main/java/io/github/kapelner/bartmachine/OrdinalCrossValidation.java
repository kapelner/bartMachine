package io.github.kapelner.bartmachine;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * The result of {@link Bart#kFoldCv(DataTable, String[], List, BartOptions, ExtendedOptions, Grid, int, CvOptions.Loss, RunOptions)}: the out-of-fold probabilities of the
 * levels of an ordinal response and the errors of R's {@code k_fold_cv()} at every point of the grid.
 *
 * @param probabilities by point, the out-of-fold probability of every level (columns, from the lowest) for every row of the data (R's {@code phat})
 * @param predicted the most probable level, from 0, for every row of the data (rows) at every point (columns)
 * @param folds the fold of every row, from 0
 * @param confusionMatrix a confusion matrix per point, with the shares of errors in its last row and column
 * @param misclassificationError the shares of rows whose level is predicted wrongly, rounded to 3 decimals as in R
 * @param rankedProbabilityScore the ranked probability scores: the sums over the cutpoints of the Brier scores of P(y &lt;= level)
 * @param brierScore the multiclass Brier scores
 * @param logLoss the mean negative log likelihoods
 * @param oosError the error that decides at every point, which the {@link CvOptions.Loss} names
 * @param best the point with the smallest {@code oosError}, from 0; -1 if none is defined
 */
public record OrdinalCrossValidation(List<Matrix> probabilities, Matrix predicted, int[] folds, List<ConfusionMatrix> confusionMatrix, double[] misclassificationError,
        double[] rankedProbabilityScore, double[] brierScore, double[] logLoss, double[] oosError, int best) {
    static OrdinalCrossValidation of(Results r, List<String> labels) {
        Matrix all = r.matrix("phat");
        double[] phat = all.toArray();
        double[] confusion = r.get("confusion_matrix");
        int points = r.get("oos_error").length;
        int cells = all.rows() * labels.size();
        int side = labels.size() + 1;
        List<Matrix> probabilities = new ArrayList<>();
        List<ConfusionMatrix> matrices = new ArrayList<>();
        for (int g = 0; g < points; g++) {
            probabilities.add(new Matrix(all.rows(), labels.size(), Arrays.copyOfRange(phat, cells * g, cells * (g + 1))));
            matrices.add(new ConfusionMatrix(List.copyOf(labels), new Matrix(side, side, Arrays.copyOfRange(confusion, side * side * g, side * side * (g + 1)))));
        }
        double best = r.scalar("best");
        return new OrdinalCrossValidation(List.copyOf(probabilities), r.matrix("y_hat"), r.shifted(-1, "folds").integers("folds"), List.copyOf(matrices),
                r.get("misclassification_error"), r.get("ranked_probability_score"), r.get("brier_score"), r.get("log_loss"), r.get("oos_error"),
                Double.isNaN(best) ? -1 : (int) best);
    }
}
