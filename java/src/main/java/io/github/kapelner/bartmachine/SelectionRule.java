package io.github.kapelner.bartmachine;

/** The rules of {@link Bart#varSelectionByPermute} (Bleich et al. 2014). */
public enum SelectionRule {
    /** The local rule: a cutoff per feature (R's {@code important_vars_local_names}). */
    LOCAL,
    /** The global max rule: one cutoff for all features. */
    GLOBAL_MAX,
    /** The global SE rule. */
    GLOBAL_SE
}
