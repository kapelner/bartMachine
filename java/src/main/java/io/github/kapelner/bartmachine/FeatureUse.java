package io.github.kapelner.bartmachine;

/**
 * How much the trees of a model use a feature, a row of {@link BartModel#tidy(CountType)}.
 *
 * @param term the feature
 * @param inclusionProportion its share of the splits, or of the trees that split on a feature
 * @param count the splits, or the trees, over all draws
 */
public record FeatureUse(String term, double inclusionProportion, long count) {}
