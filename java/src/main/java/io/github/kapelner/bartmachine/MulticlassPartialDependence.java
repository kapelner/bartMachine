package io.github.kapelner.bartmachine;

import java.util.Map;

/**
 * What {@link MulticlassModel#pdPlot} finds.
 *
 * @param values the values of the feature
 * @param averages by class, the average probabilities: a row per value and a column per posterior draw
 * @param figure a panel per class; null without {@code plot}. Close it, or leave it to the garbage collector.
 */
public record MulticlassPartialDependence(double[] values, Map<String, Matrix> averages, Figure figure) {}
