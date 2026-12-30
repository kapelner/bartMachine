package io.github.kapelner.bartmachine;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * The result of {@link Bart#kFoldCv}: the out-of-fold predictions and the errors of R's {@code k_fold_cv()} at every point of the grid, computed
 * by the engine. The errors of regression are null for classification, and those of classification for regression.
 *
 * @param predictions the out-of-fold prediction for every row of the data (rows) at every point of the grid (columns); for classification, probabilities
 * @param folds the fold of every row, from 0
 * @param l1Err regression: the sums of the absolute errors (R's {@code L1_err})
 * @param l2Err regression: the sums of the squared errors ({@code L2_err})
 * @param rmse regression: the root mean squared errors
 * @param pseudoRsq regression: the pseudo R^2 ({@code PseudoRsq})
 * @param quantileErrors regression of a quantile ({@link BartOptions#quantile()}), for which the four above are null: the errors at every point; else null
 * @param confusionMatrix classification: a confusion matrix per point
 * @param misclassificationError classification: the shares of rows whose class is predicted wrongly, rounded to 3 decimals as in R
 * @param brierScore classification: the Brier scores
 * @param logLoss classification: the mean negative log likelihoods
 * @param oosError the error that decides at every point: the RMSE, the check loss of a quantile or what the {@link CvOptions.Loss} names (for classification the Brier score by
 *     default; for {@link CvOptions.Loss#LOG_DENSITY} minus {@code logDensity})
 * @param best the point with the smallest {@code oosError}, from 0; see {@link Grid#at}. -1 if none is defined
 * @param logDensity with {@link CvOptions.Loss#LOG_DENSITY}: the mean log predictive densities of the responses, on the scale of y (larger is better); else null
 * @param pointwiseLogDensity with that loss: the log predictive density of every response (rows) at every point of the grid (columns); else null
 */
public record CrossValidation(Matrix predictions, int[] folds, double[] l1Err, double[] l2Err, double[] rmse, double[] pseudoRsq,
        List<QuantileErrors> quantileErrors, List<ConfusionMatrix> confusionMatrix, double[] misclassificationError, double[] brierScore, double[] logLoss, double[] oosError, int best,
        double[] logDensity, Matrix pointwiseLogDensity) {
    static CrossValidation of(Results r, Response response) {
        List<ConfusionMatrix> matrices = null;
        if (response.isClassification()) {
            matrices = new ArrayList<>();
            double[] all = r.get("confusion_matrix");
            for (int at = 0; at < all.length; at += 9) {
                matrices.add(new ConfusionMatrix(List.of(response.classLabels().positive(), response.classLabels().negative()),
                        new Matrix(3, 3, Arrays.copyOfRange(all, at, at + 9))));
            }
            matrices = List.copyOf(matrices);
        }
        List<QuantileErrors> quantileErrors = null;
        double[] loss = r.getOrNull("check_loss");
        if (loss != null) {
            quantileErrors = new ArrayList<>();
            for (int g = 0; g < loss.length; g++) {
                quantileErrors.add(new QuantileErrors(loss[g], r.get("PseudoR1")[g], r.get("share_below")[g]));
            }
            quantileErrors = List.copyOf(quantileErrors);
        }
        double best = r.scalar("best");
        return new CrossValidation(r.matrix("y_hat"), r.shifted(-1, "folds").integers("folds"), r.getOrNull("L1_err"), r.getOrNull("L2_err"),
                r.getOrNull("rmse"), r.getOrNull("PseudoRsq"), quantileErrors, matrices, r.getOrNull("misclassification_error"), r.getOrNull("brier_score"),
                r.getOrNull("log_loss"), r.get("oos_error"), Double.isNaN(best) ? -1 : (int) best, r.getOrNull("log_density"),
                r.has("pointwise_log_density") ? r.matrix("pointwise_log_density") : null);
    }

    /**
     * The error that decides at every point: {@link #oosError}.
     *
     * @return an error per point of the grid
     */
    public double[] errors() {
        return oosError;
    }
}
