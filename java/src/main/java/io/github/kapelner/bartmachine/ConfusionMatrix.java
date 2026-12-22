package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * R's {@code confusion_matrix} of out-of-fold predictions of two classes.
 *
 * @param classes the class whose probability is predicted, then the other: the names of the first two rows (the actual classes) and of the first two
 *     columns (the predicted ones)
 * @param values 3 x 3: the counts and, in the last column and the last row, the shares of errors, rounded to 3 decimals as in R
 */
public record ConfusionMatrix(List<String> classes, Matrix values) {}
