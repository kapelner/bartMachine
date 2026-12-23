package io.github.kapelner.bartmachine;

/**
 * One test of an assumption about the noise, a row of what R's {@code check_assumption_*()} functions return.
 *
 * @param test R's name: {@code breusch_pagan}, {@code white}, {@code bart} (constant variance); {@code ljung_box}, {@code durbin_watson},
 *     {@code bart_order}, {@code groups}, {@code bart_groups}, {@code morans_i}, {@code bart_coordinates} (independence); {@code shapiro_wilk},
 *     {@code t_test_mean_zero} (normality)
 * @param structure what a test of independence is along: {@code order}, {@code groups} or {@code coordinates}; empty for the others
 * @param statistic the test's statistic
 * @param df its degrees of freedom, NaN if it has none
 * @param pValue the p-value: a small one is evidence against the assumption
 * @param n the number of rows used
 */
public record AssumptionTest(String test, String structure, double statistic, double df, double pValue, int n) {}
