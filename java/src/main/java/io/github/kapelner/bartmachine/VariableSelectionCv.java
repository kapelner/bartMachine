package io.github.kapelner.bartmachine;

import java.util.List;
import java.util.Map;

/**
 * The result of {@link Bart#varSelectionByPermuteCv}, R's {@code var_selection_by_permute_cv()}.
 *
 * @param bestMethod the rule whose features predict best out of fold
 * @param importantVars the features that this rule selects from all rows, in the order of their names (R's {@code important_vars_cv}); may be empty
 * @param errorByMethod the error of every fold (rows) by rule (columns, in the order of {@link SelectionRule}): the sum of the squared errors or, for
 *     classification, the number of rows whose class is predicted wrongly; for an ordinal response the sum of the ranked probability scores
 * @param folds the fold of every row, from 0
 * @param featureNames the features of a model of these data, in its order
 * @param inclusion the average share of the splits on each feature, of all rows
 * @param chosen the features that each rule selects from all rows, in the order of {@code featureNames}
 */
public record VariableSelectionCv(SelectionRule bestMethod, List<String> importantVars, Matrix errorByMethod, int[] folds, List<String> featureNames,
        double[] inclusion, Map<SelectionRule, List<String>> chosen) {}
