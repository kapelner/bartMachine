package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The result of {@link Bart#interactionInvestigator}: how often two features interact, that is, how often a tree splits on one below a split on the other.
 *
 * @param featureNames the features, in the order of the model
 * @param mean the average count over the models, for features i &lt;= j at (i, j); NaN below the diagonal
 * @param sd its standard deviation over the models, in the same places
 * @param numReplicates the number of models
 */
public record Interactions(List<String> featureNames, Matrix mean, Matrix sd, int numReplicates) {}
