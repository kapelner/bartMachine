package io.github.kapelner.bartmachine;

/**
 * How the posterior draws of a row become the one number that is predicted (R's argument {@code summarize_posterior_via}), for regression. Of a model of log(y) the draws are those of
 * E(y | x), on the scale of y. For most models the three are close; for a model of log(y) whose noise depends on the predictors use the median, as a few extreme draws can make the
 * mean far too large.
 */
public enum SummarizePosteriorVia {
    /** Their mean (the default). */
    MEAN,
    /** Their median: the middle draw, or the mean of the two in the middle. */
    MEDIAN,
    /** Their mode: the peak of a kernel density of the draws, which takes some milliseconds per row. */
    MODE
}
