package io.github.kapelner.bartmachine;

import java.util.Map;

/**
 * What {@link ExtendedModel#pdPlot} finds of an ordinal model.
 *
 * @param values the values of the feature
 * @param averages by level, from the lowest, the average probabilities: a row per value and a column per posterior draw
 * @param latent the average latent mean, whose larger values mean higher levels: a row per value and a column per posterior draw
 * @param figure the probabilities, a panel per level; null without {@code plot}. Close it, or leave it to the garbage collector.
 */
public record OrdinalPartialDependence(double[] values, Map<String, Matrix> averages, Matrix latent, Figure figure) {}
