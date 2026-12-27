package io.github.kapelner.bartmachine;

/**
 * What {@link BartModel#pdPlot} finds.
 *
 * @param values the values of the feature
 * @param averages a row per value and a column per posterior draw, on the probit scale for classification; {@link Matrix#rowMeans()} is the usual curve
 * @param figure the curve with its credible band; null without {@code plot}. Close it, or leave it to the garbage collector.
 */
public record PartialDependence(double[] values, Matrix averages, Figure figure) {}
