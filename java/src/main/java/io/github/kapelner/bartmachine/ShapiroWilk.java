package io.github.kapelner.bartmachine;

/**
 * The Shapiro-Wilk test of normality, as R's {@code shapiro.test()}.
 *
 * @param w the statistic
 * @param pValue small if the numbers are not from a normal distribution
 */
public record ShapiroWilk(double w, double pValue) {}
