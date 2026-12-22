package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The result of {@link Bart#investigateVarImportance}: how much models of the same data use each feature.
 *
 * @param featureNames the features, in the order of the model
 * @param inclusion the share of every feature (columns) in every model (rows)
 */
public record VariableImportance(List<String> featureNames, Matrix inclusion) {
    /**
     * The average share of every feature over the models.
     *
     * @return a share per feature
     */
    public double[] mean() {
        return inclusion.columnMeans();
    }

    /**
     * The standard deviation of the share of every feature over the models.
     *
     * @return a standard deviation per feature; NaN with one model
     */
    public double[] sd() {
        double[] mean = mean();
        double[] sd = new double[mean.length];
        for (int j = 0; j < sd.length; j++) {
            double sum = 0;
            for (double v : inclusion.column(j)) {
                sum += (v - mean[j]) * (v - mean[j]);
            }
            sd[j] = inclusion.rows() < 2 ? Double.NaN : Math.sqrt(sum / (inclusion.rows() - 1));
        }
        return sd;
    }
}
