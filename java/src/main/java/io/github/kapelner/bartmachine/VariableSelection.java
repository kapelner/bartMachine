package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The result of {@link Bart#varSelectionByPermute}: features chosen by the three rules of Bleich et al. (2014). A feature is chosen by a rule if its
 * inclusion exceeds the rule's cutoff; the cutoffs are infinite if nothing can be chosen.
 *
 * @param featureNames the features of a model of these data, in its order
 * @param inclusion the average share of the splits on each feature
 * @param local the features chosen by the local rule, usually the most lenient
 * @param globalSe the features chosen by the global SE rule
 * @param globalMax the features chosen by the global max rule, usually the strictest
 * @param localCutoffs the cutoff of the local rule for each feature
 * @param globalSeCutoffs the cutoff of the global SE rule for each feature
 * @param globalMaxCutoff the cutoff of the global max rule, the same for all features
 */
public record VariableSelection(List<String> featureNames, double[] inclusion, List<String> local, List<String> globalSe, List<String> globalMax,
        double[] localCutoffs, double[] globalSeCutoffs, double globalMaxCutoff) {}
