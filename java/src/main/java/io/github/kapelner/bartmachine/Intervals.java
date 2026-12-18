package io.github.kapelner.bartmachine;

/**
 * The ends of an interval per row of the data.
 *
 * @param lower the lower ends
 * @param upper the upper ends
 */
public record Intervals(double[] lower, double[] upper) {}
