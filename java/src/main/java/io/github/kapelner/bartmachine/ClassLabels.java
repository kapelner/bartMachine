package io.github.kapelner.bartmachine;

import java.util.Objects;

/**
 * The two classes of a classification model.
 *
 * @param negative the other class
 * @param positive the class whose probability is predicted
 */
public record ClassLabels(String negative, String positive) {
    /** Checks that there are two. */
    public ClassLabels {
        if (Objects.requireNonNull(negative).equals(Objects.requireNonNull(positive))) {
            throw new IllegalArgumentException("the two classes must differ");
        }
    }
}
