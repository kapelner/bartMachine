package io.github.kapelner.bartmachine;

/**
 * The result of {@link Bart#crossValidate}.
 *
 * @param predictions the out-of-fold prediction for every row of the data (rows) at every point of the grid (columns)
 * @param errors the error of these predictions at every point: the root mean squared error or, for classification, the share of rows on the wrong side of
 *     the probability 1/2
 * @param best the point with the smallest error, from 0; see {@link Grid#at}
 */
public record CrossValidation(Matrix predictions, double[] errors, int best) {
    static CrossValidation of(Matrix predictions, Response response) {
        double[] y = response.values();
        double[] errors = new double[predictions.columns()];
        int best = 0;
        for (int g = 0; g < errors.length; g++) {
            double sum = 0;
            for (int i = 0; i < y.length; i++) {
                double p = predictions.get(i, g);
                sum += response.isClassification() ? ((p > 0.5) == (y[i] == 1) ? 0 : 1) : (p - y[i]) * (p - y[i]);
            }
            errors[g] = response.isClassification() ? sum / y.length : Math.sqrt(sum / y.length);
            best = errors[g] < errors[best] ? g : best;
        }
        return new CrossValidation(predictions, errors, best);
    }
}
