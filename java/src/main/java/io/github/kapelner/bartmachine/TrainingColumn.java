package io.github.kapelner.bartmachine;

import java.util.List;

/**
 * A column of the data that a model was built with, which new data need too.
 *
 * @param name its name
 * @param levels the levels of a factor; empty for a column of numbers
 */
public record TrainingColumn(String name, List<String> levels) {
    /**
     * Whether the column is a factor.
     *
     * @return false for a column of numbers
     */
    public boolean isFactor() {
        return !levels.isEmpty();
    }
}
