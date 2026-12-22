package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * The result of {@link MulticlassModel#investigateVarImportance}: how much the forests of a multiclass model use each feature.
 *
 * @param featureNames the features, in the order of the model
 * @param forests the class of every forest; of a sequential model followed by {@code " vs later"}
 * @param byForest the share of every feature (columns) in every forest (rows)
 * @param mean the average share of every feature over the forests, by which R sorts the features
 */
public record MulticlassImportance(List<String> featureNames, List<String> forests, Matrix byForest, double[] mean) {}
