package io.github.kapelner.bartmachine;

/**
 * The predictions of new data by a multiclass model and their errors.
 *
 * @param yHat the most probable classes
 * @param pHat the probabilities, a column per class
 * @param errors the errors, as {@link MulticlassModel#errors} gives them
 */
public record MulticlassTestPredictions(String[] yHat, Matrix pHat, Results errors) {}
