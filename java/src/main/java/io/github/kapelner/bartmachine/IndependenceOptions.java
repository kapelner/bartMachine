package io.github.kapelner.bartmachine;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;

/**
 * The settings of {@link BartModel#checkAssumptionIndependence}, R's arguments of {@code check_assumption_independence()}: at least one structure along which
 * the training rows could be dependent, and the settings of the tests. Start from {@link #defaults()}.
 */
public final class IndependenceOptions {
    final double[] order;
    final int[] groups;
    final Matrix coordinates;
    final List<String> tests;
    final int maxLag;
    final int kNeighbors;
    final int numPermutations;
    final int bartPermutations;
    final int numTrees;
    final Integer seed;

    private IndependenceOptions(double[] order, int[] groups, Matrix coordinates, List<String> tests, int maxLag, int kNeighbors, int numPermutations,
            int bartPermutations, int numTrees, Integer seed) {
        this.order = order;
        this.groups = groups;
        this.coordinates = coordinates;
        this.tests = tests;
        this.maxLag = maxLag;
        this.kNeighbors = kNeighbors;
        this.numPermutations = numPermutations;
        this.bartPermutations = bartPermutations;
        this.numTrees = numTrees;
        this.seed = seed;
    }

    /**
     * R's defaults, without a structure yet.
     *
     * @return the defaults
     */
    public static IndependenceOptions defaults() {
        return new IndependenceOptions(null, null, null, List.of(), 0, 8, 199, 39, 20, null);
    }

    /**
     * The order of the rows, for the tests {@code ljung_box}, {@code durbin_watson} and {@code bart_order}.
     *
     * @param order a number per training row, such as a time; ties keep the order of the rows
     * @return the settings
     */
    public IndependenceOptions withOrder(double... order) {
        return new IndependenceOptions(order.clone(), groups, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The groups of the rows, for the tests {@code groups} and {@code bart_groups}.
     *
     * @param groups the name of the group of every training row; the groups are sorted by the bytes of their names
     * @return the settings
     */
    public IndependenceOptions withGroups(List<String> groups) {
        List<String> sorted = groups.stream().distinct().sorted((a, b) ->
                Arrays.compareUnsigned(a.getBytes(StandardCharsets.UTF_8), b.getBytes(StandardCharsets.UTF_8))).toList();
        return withCodes(groups.stream().mapToInt(sorted::indexOf).toArray());
    }

    /**
     * The groups of the rows by number, as {@link #withGroups(List)}.
     *
     * @param groups the number of the group of every training row; the groups are sorted by their numbers
     * @return the settings
     */
    public IndependenceOptions withGroups(int... groups) {
        int[] sorted = Arrays.stream(groups).distinct().sorted().toArray();
        return withCodes(Arrays.stream(groups).map(g -> Arrays.binarySearch(sorted, g)).toArray());
    }

    private IndependenceOptions withCodes(int[] codes) {
        return new IndependenceOptions(order, codes, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The places of the rows, for the tests {@code morans_i} and {@code bart_coordinates}.
     *
     * @param coordinates a row per training row and a column per dimension; scale them first if their units differ
     * @return the settings
     */
    public IndependenceOptions withCoordinates(Matrix coordinates) {
        return new IndependenceOptions(order, groups, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The tests to run; by default every one that the structures given allow.
     *
     * @param tests R's names of the tests
     * @return the settings
     */
    public IndependenceOptions withTests(String... tests) {
        return new IndependenceOptions(order, groups, coordinates, List.of(tests), maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The largest lag of the test {@code ljung_box}.
     *
     * @param maxLag the lag; 0 (the default) for the smaller of 10 and a fifth of the rows
     * @return the settings
     */
    public IndependenceOptions withMaxLag(int maxLag) {
        return new IndependenceOptions(order, groups, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The number of nearest neighbours of a row in the test {@code morans_i}.
     *
     * @param kNeighbors the number (8)
     * @return the settings
     */
    public IndependenceOptions withKNeighbors(int kNeighbors) {
        return new IndependenceOptions(order, groups, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The work of the permutation tests.
     *
     * @param numPermutations of {@code durbin_watson}, {@code groups} and {@code morans_i}, which are cheap (199)
     * @param bartPermutations the permuted fits of each BART test (39)
     * @param numTrees the trees of the BART models of the residuals (20)
     * @return the settings
     */
    public IndependenceOptions withPermutations(int numPermutations, int bartPermutations, int numTrees) {
        return new IndependenceOptions(order, groups, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }

    /**
     * The seed of the permutations and of the BART tests, without which every call has a fresh one.
     *
     * @param seed the seed
     * @return the settings
     */
    public IndependenceOptions withSeed(int seed) {
        return new IndependenceOptions(order, groups, coordinates, tests, maxLag, kNeighbors, numPermutations, bartPermutations, numTrees, seed);
    }
}
